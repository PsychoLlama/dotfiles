"""Text to speech, offline. Speaks its arguments, or stdin when given none.

Each sentence plays as soon as it is ready. `--output` writes a WAV file
instead.
"""

import argparse
import subprocess
import sys
import wave
from collections.abc import Callable, Iterator
from contextlib import contextmanager
from pathlib import Path

import numpy as np
import numpy.typing as npt
import sherpa_onnx

type Samples = npt.NDArray[np.float32]
type Sink = Callable[[Samples], None]

# Kokoro v1.0's voices, in the order the model numbers them.
VOICES = (
    *("af_alloy", "af_aoede", "af_bella", "af_heart", "af_jessica", "af_kore"),
    *("af_nicole", "af_nova", "af_river", "af_sarah", "af_sky"),
    *("am_adam", "am_echo", "am_eric", "am_fenrir", "am_liam", "am_michael"),
    *("am_onyx", "am_puck", "am_santa"),
    *("bf_alice", "bf_emma", "bf_isabella", "bf_lily"),
    *("bm_daniel", "bm_fable", "bm_george", "bm_lewis"),
    *("ef_dora", "em_alex", "ff_siwis"),
    *("hf_alpha", "hf_beta", "hm_omega", "hm_psi"),
    *("if_sara", "im_nicola"),
    *("jf_alpha", "jf_gongitsune", "jf_nezumi", "jf_tebukuro", "jm_kumo"),
    *("pf_dora", "pm_alex", "pm_santa"),
    *("zf_xiaobei", "zf_xiaoni", "zf_xiaoxiao", "zf_xiaoyi"),
    *("zm_yunjian", "zm_yunxi", "zm_yunxia", "zm_yunyang"),
    "em_santa",
)

# American and British. The others need a lexicon that is not loaded.
ENGLISH = [voice for voice in VOICES if voice[0] in "ab"]


def load(model: Path, voice: str) -> sherpa_onnx.OfflineTts:
    accent = "gb" if voice.startswith("b") else "us"

    kokoro = sherpa_onnx.OfflineTtsKokoroModelConfig(
        model=str(model / "model.onnx"),
        voices=str(model / "voices.bin"),
        tokens=str(model / "tokens.txt"),
        lexicon=str(model / f"lexicon-{accent}-en.txt"),
        data_dir=str(model / "espeak-ng-data"),
    )

    return sherpa_onnx.OfflineTts(
        sherpa_onnx.OfflineTtsConfig(
            model=sherpa_onnx.OfflineTtsModelConfig(kokoro=kokoro, num_threads=4)
        )
    )


def speak(
    tts: sherpa_onnx.OfflineTts, text: str, voice: str, speed: float, sink: Sink
) -> None:
    """Synthesizes the text a sentence at a time, handing each to the sink."""

    def heard(samples: Samples, progress: float) -> int:
        sink(samples)

        # Anything else stops the synthesis.
        return 1

    tts.generate(text, sid=VOICES.index(voice), speed=speed, callback=heard)


@contextmanager
def playing(rate: int) -> Iterator[Sink]:
    """Plays what it is given, and returns once all of it has been heard."""
    player = subprocess.Popen(
        [
            *("pw-play", "--rate", str(rate), "--channels", "1"),
            *("--format", "f32", "--raw", "-"),
        ],
        stdin=subprocess.PIPE,
    )

    assert player.stdin is not None
    stdin = player.stdin

    def play(samples: Samples) -> None:
        stdin.write(samples.tobytes())
        stdin.flush()

    try:
        yield play

        stdin.close()
        player.wait()
    finally:
        if player.poll() is None:
            player.terminate()
            player.wait()


@contextmanager
def writing(path: Path, rate: int) -> Iterator[Sink]:
    """Writes what it is given as 16-bit PCM."""
    with wave.open(str(path), "wb") as file:
        file.setnchannels(1)
        file.setsampwidth(2)
        file.setframerate(rate)

        def write(samples: Samples) -> None:
            pcm = (np.clip(samples, -1, 1) * 32767).astype(np.int16)
            file.writeframes(pcm.tobytes())

        yield write


def main() -> None:
    parser = argparse.ArgumentParser(prog="speak", description=__doc__)
    parser.add_argument("text", nargs="*", help="what to say")
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--voice", choices=ENGLISH, default="af_heart")
    parser.add_argument("--speed", type=float, default=1.0)
    parser.add_argument("--output", type=Path, help="a WAV file to write")
    args = parser.parse_args()

    text = " ".join(args.text) or sys.stdin.read()

    if not text.strip():
        raise SystemExit("Nothing to say.")

    tts = load(args.model, args.voice)
    rate = int(tts.sample_rate)

    try:
        with writing(args.output, rate) if args.output else playing(rate) as sink:
            speak(tts, text, args.voice, args.speed, sink)
    except KeyboardInterrupt:
        sys.exit(130)


if __name__ == "__main__":
    main()
