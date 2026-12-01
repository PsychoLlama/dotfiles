{
  nixpkgs,
  flake,
  define,
  ...
}:

{
  unit = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (flake) inputs;
    };

    provides =
      { pkgs, inputs }:
      [
        (flake.per-system.dev-shell {
          default = pkgs.mkShell {
            packages = [
              inputs.agenix.packages.${pkgs.stdenv.hostPlatform.system}.default
              pkgs.unstable.just
              pkgs.unstable.lua-language-server
              pkgs.unstable.luajitPackages.luacheck
              pkgs.unstable.luajitPackages.vusted
              pkgs.nh
              pkgs.unstable.nix-update
              pkgs.unstable.nixfmt
              pkgs.unstable.prettier
              pkgs.unstable.stylua
              pkgs.unstable.treefmt
            ];

            RHIZOME_SKILL = inputs.rhizome.skills.default;
          };
        })
      ];
  };
}
