{ platform, define, ... }:

let
  inherit (platform) nixos;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (nixos.module ({
        programs.wireshark = {
          enable = true;
          package = unstable.wireshark;
        };
      }))
    ];
  };
}
