# Encrypted files, decrypted on the machine with agenix. A component declares one
# through `age.secrets` in its own module.
{
  host,
  user,
  root,
  inputs,
  define,
  ...
}:

let
  inherit (inputs) agenix;
  inherit (host) nixos;
  inherit (user) home-manager;
in

{
  unit = define.component {
    provides = [
      (nixos.module { imports = [ agenix.nixosModules.default ]; })
      (home-manager.module { imports = [ agenix.homeManagerModules.default ]; })
    ];
  };
}
