{ platform, define, ... }:

let
  inherit (platform) home-manager;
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

        {
          programs.chromium = {
            enable = lib.mkDefault true;
            package = lib.mkDefault pkgs.unstable.chromium;
          };
        }
      ))
    ];
  };
}
