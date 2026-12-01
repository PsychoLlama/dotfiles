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
          programs.gh = {
            enable = lib.mkDefault true;
            package = pkgs.unstable.gh;

            settings = {
              git_protocol = "ssh";
            };
          };
        }
      ))
    ];
  };
}
