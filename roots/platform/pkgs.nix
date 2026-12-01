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
      inherit (nixpkgs) options;
    };

    value = { inputs, options }: import inputs.nixpkgs-unstable options;
  };

  # What `pkgs/` builds, against the unstable set.
  custom = define.derived {
    scope = nixpkgs.scope;
    uses = { inherit (self) unstable; };
    value = { unstable }: import ../../pkgs { pkgs = unstable; };
  };

  # The unstable `vimPlugins`, with my own added.
  vim-plugins = define.derived {
    scope = nixpkgs.scope;

    uses = {
      inherit (flake) inputs;
      inherit (self) unstable;
    };

    value =
      { inputs, unstable }:
      import ../../pkgs/vim-plugins.nix {
        inherit inputs;
        pkgs = unstable;
      };
  };
}
