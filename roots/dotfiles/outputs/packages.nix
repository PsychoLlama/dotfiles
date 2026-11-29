{
  nixpkgs,
  flake,
  define,
  ...
}:

{
  unit = define.unit {
    uses.pkgs = nixpkgs.set;

    provides =
      { pkgs }:
      [
        (flake.per-system.package {
          inherit (pkgs.custom) chrome-devtools-mcp claude-code-bin codex-bin;
        })
      ];
  };
}
