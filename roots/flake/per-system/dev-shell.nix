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
      inherit (platform.pkgs) custom unstable;
      inherit (nixpkgs) pkgs;
      inherit (flake) inputs;
    };

    provides =
      {
        pkgs,
        inputs,
        custom,
        unstable,
      }:
      [
        (flake.export.dev-shells {
          default = pkgs.mkShell {
            packages = [
              custom.agenix
              unstable.just
              unstable.lua-language-server
              unstable.luajitPackages.luacheck
              unstable.luajitPackages.vusted
              pkgs.nh
              unstable.nix-update
              unstable.nixfmt
              unstable.prettier
              unstable.ruff
              unstable.stylua
              unstable.treefmt
            ];

            RHIZOME_SKILL = inputs.rhizome.skills.default;
          };
        })
      ];
  };
}
