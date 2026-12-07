# Desktop notification when Claude finishes or needs an answer, unless its
# tmux pane is the one being looked at. Clicking it focuses the pane.
{ platform, define, ... }:

let
  inherit (platform.programs) claude;

  command =
    {
      config,
      osConfig,
      lib,
      pkgs,
      ...
    }:

    lib.getExe (
      pkgs.writeShellApplication {
        name = "claude-notify";
        runtimeInputs = [
          config.programs.jq.package
          config.programs.tmux.package
          config.services.dunst.package
          osConfig.programs.sway.package
          pkgs.coreutils
          pkgs.procps
        ];
        text = ''
          input=$(cat)
          pane=''${TMUX_PANE:-}

          # Looked at: the active pane of the current window, in a session
          # whose terminal has focus.
          watched() {
            [ "$(tmux display-message -p -t "$pane" '#{&&:#{pane_active},#{window_active}}')" = 1 ] || return 1
            session=$(tmux display-message -p -t "$pane" '#{session_id}')
            [[ $(tmux list-clients -t "$session" -F '#{client_flags}') == *focused* ]]
          }

          # Bring the most recently used client to the pane, then raise the
          # window that client runs in.
          focus() {
            read -r _ pid client < <(
              tmux list-clients -F '#{client_activity} #{client_pid} #{client_name}' | sort -rn
            ) || return 0

            tmux switch-client -c "$client" -t "$pane"

            while [ "$pid" -gt 1 ]; do
              swaymsg "[pid=$pid] focus" && break
              pid=$(ps -o ppid= -p "$pid")
            done
          }

          if [ -n "$pane" ] && watched; then
            exit 0
          fi

          # Dunst renders the body as Pango markup.
          field() {
            jq -r "($1 // \"\") | .[0:300] | gsub(\"&\"; \"&amp;\") | gsub(\"<\"; \"&lt;\")" <<<"$input"
          }

          summary="Claude Code"

          if [ -n "$pane" ]; then
            summary=$(tmux display-message -p -t "$pane" '#{session_name}')
          fi

          case "$(jq -r .hook_event_name <<<"$input")" in
            Stop)
              body=$(field .last_assistant_message)
              icon=dialog-information
              ;;
            *)
              body=$(field .message)
              icon=dialog-question
              ;;
          esac

          args=(--icon="$icon" "$summary" "$body")

          if [ -z "$pane" ]; then
            exec dunstify "''${args[@]}"
          fi

          # Waits for the click, so it outlives the hook. A newer
          # notification from the same pane replaces this one.
          (
            action=$(
              dunstify --action=default,Focus \
                --hints="string:x-dunst-stack-tag:claude-$pane" "''${args[@]}"
            )

            if [ "$action" = default ]; then
              focus
            fi
          ) </dev/null >/dev/null 2>&1 &
        '';
      }
    );
in

{
  unit = define.component {
    provides = [
      (claude.hook (args: {
        event = "Stop";
        command = command args;
      }))

      (claude.hook (args: {
        event = "Notification";
        matcher = "permission_prompt|elicitation_dialog";
        command = command args;
      }))
    ];
  };
}
