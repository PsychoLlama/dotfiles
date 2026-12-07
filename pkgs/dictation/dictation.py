"""Speech to text, offline. Records from the microphone unless given a file.

The transcript goes to stdout and everything else to stderr, so
`dictation | wl-copy` works.
"""

import argparse
import asyncio
import os
import sys
import termios
import tty
import wave
from collections.abc import Iterator
from contextlib import contextmanager
from pathlib import Path

import numpy as np
import numpy.typing as npt
import sherpa_onnx

type Samples = npt.NDArray[np.float32]

# What the recorder is asked for, and what the model was trained on.
RATE = 16000


def status(text: str) -> None:
    print(text, file=sys.stderr, flush=True)


def load(model: Path) -> sherpa_onnx.OfflineRecognizer:
    return sherpa_onnx.OfflineRecognizer.from_transducer(
        encoder=str(model / "encoder.int8.onnx"),
        decoder=str(model / "decoder.int8.onnx"),
        joiner=str(model / "joiner.int8.onnx"),
        tokens=str(model / "tokens.txt"),
        model_type="nemo_transducer",
        num_threads=4,
    )


def transcribe(
    recognizer: sherpa_onnx.OfflineRecognizer, rate: int, samples: Samples
) -> str:
    stream = recognizer.create_stream()
    stream.accept_waveform(rate, samples)
    recognizer.decode_stream(stream)

    return str(stream.result.text).strip()


def samples_from(pcm: bytes) -> Samples:
    """Signed 16-bit PCM, scaled to [-1, 1)."""
    return (np.frombuffer(pcm, dtype=np.int16) / 32768).astype(np.float32)


def read_wav(path: Path) -> tuple[int, Samples]:
    with wave.open(str(path)) as file:
        if file.getsampwidth() != 2:
            raise SystemExit(f"{path}: expected 16-bit PCM")

        samples = samples_from(file.readframes(file.getnframes()))
        mono = samples.reshape(-1, file.getnchannels()).mean(axis=1)

        return file.getframerate(), mono


@contextmanager
def keys() -> Iterator[asyncio.Queue[bytes]]:
    """Each key as it is pressed, unechoed. Ctrl+C is a key like any other."""
    stdin = sys.stdin.fileno()
    saved = termios.tcgetattr(stdin)
    pressed: asyncio.Queue[bytes] = asyncio.Queue()
    loop = asyncio.get_running_loop()

    tty.setcbreak(stdin)
    raw = termios.tcgetattr(stdin)
    raw[3] &= ~termios.ISIG
    termios.tcsetattr(stdin, termios.TCSANOW, raw)
    loop.add_reader(stdin, lambda: pressed.put_nowait(os.read(stdin, 32)))

    try:
        yield pressed
    finally:
        loop.remove_reader(stdin)
        termios.tcsetattr(stdin, termios.TCSADRAIN, saved)


async def confirmed() -> bool:
    """Waits for Enter. False when Esc or Ctrl+C cancels instead."""
    with keys() as pressed:
        while True:
            match await pressed.get():
                case b"\r" | b"\n":
                    return True
                case b"\x1b" | b"\x03":
                    return False


async def dictate(model: Path) -> str | None:
    """Records until Enter, then transcribes. None when cancelled."""
    # Loading takes seconds. It is done by the time anything has been said.
    recognizer = asyncio.create_task(asyncio.to_thread(load, model))

    recorder = await asyncio.create_subprocess_exec(
        *("pw-record", "--rate", str(RATE), "--channels", "1"),
        *("--format", "s16", "--raw", "-"),
        stdout=asyncio.subprocess.PIPE,
    )

    assert recorder.stdout is not None
    recording = asyncio.create_task(recorder.stdout.read())

    try:
        status("\033[1;32m● Recording\033[0m  enter: done  esc: cancel")

        if not await confirmed():
            return None

        # What was said last is still on its way through PipeWire.
        await asyncio.sleep(0.2)
    finally:
        if recorder.returncode is None:
            recorder.terminate()

        await recorder.wait()

    status("\033[33mTranscribing…\033[0m")

    return transcribe(await recognizer, RATE, samples_from(await recording))


def main() -> None:
    parser = argparse.ArgumentParser(prog="dictation", description=__doc__)
    parser.add_argument("file", type=Path, nargs="?", help="a WAV file")
    parser.add_argument("--model", type=Path, required=True)
    args = parser.parse_args()

    if args.file:
        text = transcribe(load(args.model), *read_wav(args.file))
    elif not sys.stdin.isatty():
        raise SystemExit("Recording needs a terminal.")
    else:
        dictated = asyncio.run(dictate(args.model))

        # The model may still be loading, which nothing can interrupt.
        if dictated is None:
            os._exit(130)

        text = dictated

    if text:
        print(text)
    else:
        status("\033[31mNo speech detected\033[0m")


if __name__ == "__main__":
    main()
