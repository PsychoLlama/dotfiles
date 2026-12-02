{
  user,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) programs;
  inherit (user) home-manager;
  inherit (platform.programs) nushell;
in

{
  unit = define.group {
    includes = [
      (programs.enable "tmux")
      self.main
    ];
  };

  main = define.component {
    provides = [
      (nushell.abbreviation { t = "tmux"; })

      (home-manager.module (
        { config, pkgs, ... }:

        let
          tmux = config.programs.tmux.package;
        in

        {
          programs.tmux = {
            customPaneNavigationAndResize = true;
            escapeTime = 0;
            historyLimit = 100000;
            keyMode = "vi";
            shell = "${config.programs.nushell.package}/bin/nu";
            extraConfig = ''
              ${builtins.readFile ./tmux.conf}

              bind-key v display-popup -E ${pkgs.writers.writeBash "tmux-dictation" ''
                target_pane="$TMUX_PANE"
                text="$(dictation)"

                if [[ -n "$text" ]]; then
                  ${tmux}/bin/tmux send-keys -t "$target_pane" -- "$text"
                fi
              ''}
            '';
          };
        }
      ))

      # The default session variable attempts POSIX interpolation, which
      # obviously doesn't work in Nushell.
      (nushell.env "$env.TMUX_TMPDIR = $env.XDG_RUNTIME_DIR")
    ];
  };
}
