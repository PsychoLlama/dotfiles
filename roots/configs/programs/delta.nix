{ platform, define, ... }:

let
  inherit (platform) home-manager programs;
in

{
  unit = define.component {
    provides = [
      (programs.lib.enable "delta")

      (home-manager.module ({
        programs.delta = {
          enableGitIntegration = true;

          options = {
            dark = true;
            syntax-theme = "OneHalfDark";
          };
        };
      }))
    ];
  };
}
