inputs:

/**
  The roots, each a directory here loaded with `rhizome.lib.load`. Later
  ones build on earlier ones, and all of them on the roots rhizome ships.
*/
let
  inherit (inputs.nixpkgs) lib;
  inherit (inputs) rhizome;
in

rec {
  # What a machine can be given, free of opinions.
  platform = rhizome.lib.load { name = "dotfiles/platform"; } ./platform {
    inherit inputs lib;
    inherit (rhizome.roots)
      flake
      host
      nixpkgs
      user
      ;
  };

  # My opinions, composed over the platform.
  configs = rhizome.lib.load { name = "dotfiles/configs"; } ./configs {
    inherit inputs lib platform;
    inherit (rhizome.roots)
      flake
      host
      nixpkgs
      user
      ;
  };

  # One tree per machine.
  hosts = rhizome.lib.load { name = "dotfiles/hosts"; } ./hosts {
    inherit
      inputs
      lib
      platform
      configs
      ;
    inherit (rhizome.roots)
      flake
      host
      nixpkgs
      user
      ;
  };

  # What the flake returns, read from the rest.
  flake = rhizome.lib.load { name = "dotfiles/flake"; } ./flake {
    inherit
      inputs
      lib
      platform
      configs
      hosts
      ;
    inherit (rhizome.roots)
      flake
      host
      nixpkgs
      user
      ;
    rhizome = rhizome.lib;
  };
}
