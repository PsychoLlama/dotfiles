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
          services.ssh-agent = {
            enable = true;
            package = pkgs.unstable.openssh;
          };
        }
      ))
    ];
  };
}
