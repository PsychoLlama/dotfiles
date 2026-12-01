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
}
