# The package sets, by release channel.
{
  nixpkgs,
  flake,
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
}
