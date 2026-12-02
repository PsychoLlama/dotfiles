{
  user,
  platform,
  self,
  define,
  ...
}:

let
  firefox = self;
  inherit (platform) programs;
  inherit (user) home-manager;
in

{
  unit = define.group {
    includes = [
      (programs.enable "firefox")
      firefox.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module (
        { config, ... }:

        {
          programs.firefox = {
            # Use the post-26.05 XDG profile location. The existing profile directory
            # was migrated from `~/.mozilla/firefox` to match.
            configPath = "${config.xdg.configHome}/mozilla/firefox";

            profiles.default = {
              isDefault = true;
              name = "default";
            };
          };
        }
      ))
    ];
  };
}
