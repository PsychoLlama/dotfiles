{ platform, define, ... }:

let
  inherit (platform) home-manager;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (home-manager.module (
        {
          config,
          lib,
          ...
        }:

        {
          programs.chromium = {
            enable = lib.mkDefault true;
            package = lib.mkDefault unstable.chromium;
          };
        }
      ))
    ];
  };
}
