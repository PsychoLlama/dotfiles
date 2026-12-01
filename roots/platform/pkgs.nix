# The package sets, by release channel.
{
  nixpkgs,
  flake,
  self,
  define,
  ...
}:

{
  stable = define.derived {
    scope = nixpkgs.scope;
    uses = { inherit (nixpkgs) pkgs; };
    value = { pkgs }: pkgs;
  };

  unstable = define.derived {
    scope = nixpkgs.scope;

    uses = {
      inherit (flake) inputs;
      inherit (nixpkgs) pkgs overlays;
    };

    value =
      {
        inputs,
        pkgs,
        overlays,
      }:
      import inputs.nixpkgs-unstable {
        inherit (pkgs.stdenv.hostPlatform) system;
        inherit (pkgs) config;
        inherit overlays;
      };
  };

  # Built from `pkgs/`, against the unstable set.
  custom = define.derived {
    scope = nixpkgs.scope;
    uses = { inherit (self) unstable; };
    value = { unstable }: import ../../pkgs unstable;
  };

  # The unstable `vimPlugins`, with my own added.
  vim-plugins = define.derived {
    scope = nixpkgs.scope;

    uses = {
      inherit (flake) inputs;
      inherit (self) unstable;
    };

    value = { inputs, unstable }: import ../../pkgs/vim-plugins.nix inputs unstable;
  };
}
