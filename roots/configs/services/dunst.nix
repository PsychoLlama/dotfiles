{
  user,
  platform,
  root,
  self,
  define,
  ...
}:

let
  dunst = self;
  inherit (user) home-manager;
in

{
  main = define.component {
    uses = {
      inherit (root.system.sound-theme) player;
      inherit (platform.pkgs) unstable;
    };

    provides =
      { player, unstable }:
      [
        (home-manager.module (
          { lib, pkgs, ... }:

          let
            play-sound = lib.getExe player;

            notificationSound = pkgs.writeShellApplication {
              name = "dunst-notification-sound";
              text = ''
                case "''${DUNST_URGENCY:-normal}" in
                  critical) sound="dialog-error" ;;
                  *) sound="message-new-instant" ;;
                esac
                ${play-sound} "$sound" &
              '';
            };
          in
          {
            services.dunst = {
              enable = true;
              package = unstable.dunst;

              iconTheme = {
                name = "AdwaitaLegacy";
                package = unstable.adwaita-icon-theme-legacy;
                size = "32x32";
              };

              settings = {
                global = {
                  script = "${notificationSound}/bin/dunst-notification-sound";
                  follow = "keyboard";
                  font = "FiraCode Nerd Font 12";
                  frame_color = "#3f3f3f";
                  frame_width = 2;
                  idle_threshold = 120;
                  markup = "full";
                  sort = true;

                  max_icon_size = 32;
                  min_icon_size = 0;

                  origin = "top-right";
                  width = 400;

                  mouse_left_click = "do_action, close_current";
                  mouse_middle_click = "close_all";
                  mouse_right_click = "close_current";
                };

                urgency_low = {
                  background = "#1e1e1e";
                  foreground = "#6f6f6f";
                  timeout = 20;
                };

                urgency_normal = {
                  background = "#1e1e1e";
                  foreground = "#bfc5ce";
                  timeout = 20;
                };

                urgency_critical = {
                  background = "#be5046";
                  foreground = "#ffffff";
                  frame_color = "#e06c75";
                  timeout = 0;
                };
              };
            };
          }
        ))
      ];
  };

  unit = define.group {
    includes = [
      dunst.main
      root.system.sound-theme.unit
    ];
  };
}
