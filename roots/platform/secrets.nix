# Encrypted files, decrypted on the machine with agenix. A unit declares one
# through `age.secrets` in its own module.
{
  root,
  inputs,
  define,
  ...
}:

let
  inherit (inputs) agenix;
  inherit (root) home-manager nixos;
in

{
  unit = define.unit {
    provides = [
      (nixos.module { imports = [ agenix.nixosModules.default ]; })
      (home-manager.module { imports = [ agenix.homeManagerModules.default ]; })
    ];
  };
}
