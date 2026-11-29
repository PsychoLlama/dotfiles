# What everything else stands on.
{
  root,
  inputs,
  self,
  define,
  ...
}:

let
  inherit (inputs) agenix;
  inherit (root.platform) home-manager nixos;
in

{
  main = define.unit {
    provides = [
      (nixos.module { imports = [ agenix.nixosModules.default ]; })
      (home-manager.module { imports = [ agenix.homeManagerModules.default ]; })
    ];
  };

  unit = define.group {
    includes = [
      self.main
      root.system.nix-daemon.unit
    ];
  };
}
