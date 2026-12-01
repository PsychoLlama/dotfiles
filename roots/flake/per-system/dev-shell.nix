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
        (flake.per-system.dev-shell {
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
              unstable.stylua
              unstable.treefmt
            ];

            RHIZOME_SKILL = inputs.rhizome.skills.default;
          };
        })
      ];
  };
}
