# Encrypted files, decrypted on the machine with agenix. A component declares one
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
  unit = define.component {
    provides = [
      (nixos.module { imports = [ agenix.nixosModules.default ]; })
      (home-manager.module { imports = [ agenix.homeManagerModules.default ]; })
    ];
  };
}
