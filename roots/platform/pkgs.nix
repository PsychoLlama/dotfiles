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
      inherit (nixpkgs) pkgs;
    };

    value =
      {
        inputs,
        pkgs,
      }:
      import inputs.nixpkgs-unstable {
        inherit (pkgs.stdenv.hostPlatform) system;
        inherit (pkgs) config;
      };
  };
}
