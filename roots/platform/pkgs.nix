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

    uses = {
      inherit (flake) inputs;
      pkgs = self.unstable;
    };

    value = import ../../pkgs;
  };

  # The unstable `vimPlugins`, with my own added.
  vim-plugins = define.derived {
    scope = nixpkgs.scope;

    uses = {
      inherit (flake) inputs;
      pkgs = self.unstable;
    };

    value = import ../../pkgs/vim-plugins.nix;
  };
}
