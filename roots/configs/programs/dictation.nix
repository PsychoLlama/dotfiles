{
  user,
  platform,
  define,
  ...
}:

let
  inherit (user) home-manager;
in

{
  unit = define.component {
    provides = [
      (home-manager.module (
        {
          config,
          lib,
          pkgs,
          ...
        }:

        let
          # tiny.en, base.en, small.en, medium.en, or large.
          model = "base.en";
          recordCommand = ''pw-record "$audio_file"'';

          dictation = pkgs.writeShellApplication {
            name = "dictation";
            runtimeInputs = [
              pkgs.curl
              pkgs.whisper-cpp
              pkgs.pipewire
            ];

            text = ''
              MODEL_URL="https://huggingface.co/ggerganov/whisper.cpp/resolve/main"
              MODEL="''${DICTATION_MODEL:-${model}}"
              MODEL_DIR="''${XDG_DATA_HOME:-$HOME/.local/share}/whisper"
              MODEL_PATH="$MODEL_DIR/ggml-$MODEL.bin"

              # Download model if needed
              if [[ ! -f "$MODEL_PATH" ]]; then
                mkdir -p "$MODEL_DIR"
                echo -e "\033[36mDownloading whisper model ($MODEL)...\033[0m" >&2
                curl -L "$MODEL_URL/ggml-$MODEL.bin" -o "$MODEL_PATH"
              fi

              # Record audio to temp file
              audio_file="$(mktemp).wav"
              echo -e "\033[1;32m● Recording...\033[0m Press Enter to stop" >&2

              ${recordCommand} &
              pid=$!
              read -r
              kill -TERM "$pid"
              sleep 0.2

              # Transcribe
              echo -e "\033[33m⏳ Transcribing...\033[0m" >&2
              result="$(whisper-cli -m "$MODEL_PATH" --no-prints --no-timestamps "$audio_file" 2>/dev/null)"
              result="''${result#"''${result%%[![:space:]]*}"}"  # trim leading whitespace

              rm -f "$audio_file"

              if [[ -z "$result" ]]; then
                echo -e "\033[31mNo speech detected\033[0m" >&2
              else
                echo -e "\033[32m✓\033[0m" >&2
                printf '%s' "$result"
              fi
            '';
          };
        in

        {
          home.packages = [ dictation ];
        }
      ))
    ];
  };
}
