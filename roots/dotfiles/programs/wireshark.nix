{ root, define, ... }:

let
  inherit (root.platform) nixos;
in

{
  unit = define.unit {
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
