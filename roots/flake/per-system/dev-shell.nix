{
  nixpkgs,
  flake,
  platform,
  define,
  ...
}:

{
  unit = define.component {
    uses = {
      inherit (platform.pkgs) unstable;
      inherit (nixpkgs) pkgs;
      inherit (flake) inputs;
    };

    provides =
      {
        pkgs,
        inputs,
        unstable,
      }:
      [
        (flake.per-system.dev-shell {
          default = pkgs.mkShell {
            packages = [
              inputs.agenix.packages.${pkgs.stdenv.hostPlatform.system}.default
              unstable.just
              unstable.lua-language-server
              unstable.luajitPackages.luacheck
              unstable.luajitPackages.vusted
              pkgs.nh
              unstable.nix-update
              unstable.nixfmt
              unstable.prettier
              unstable.stylua
              unstable.treefmt
            ];

            RHIZOME_SKILL = inputs.rhizome.skills.default;
          };
        })
      ];
  };
}
