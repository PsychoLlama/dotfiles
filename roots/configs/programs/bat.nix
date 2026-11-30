{ platform, define, ... }:

let
  inherit (platform) home-manager programs;
in

{
  unit = define.unit {
    provides = [
      (programs.lib.enable "bat")

      (home-manager.module {
        home.shellAliases.cat = "bat";

        programs.bat.config = {
          theme = "TwoDark";
          style = "changes";
        };
      })
    ];
  };
}
