{ platform, define, ... }:

let
  inherit (platform) nixos;
in

{
  unit = define.component {
    provides = [
      (nixos.module (
        { pkgs, ... }:

        {
          programs.wireshark = {
            enable = true;
            package = pkgs.unstable.wireshark;
          };
        }
      ))
    ];
  };
}
