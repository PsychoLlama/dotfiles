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
          services.ssh-agent = {
            enable = true;
            package = unstable.openssh;
          };
        }
      ))
    ];
  };
}
