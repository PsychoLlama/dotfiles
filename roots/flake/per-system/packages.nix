{
  nixpkgs,
  flake,
  define,
  ...
}:

{
  unit = define.component {
    uses = { inherit (nixpkgs) pkgs; };

    provides =
      { pkgs }:
      [
        (flake.per-system.package {
          inherit (pkgs.custom) chrome-devtools-mcp claude-code-bin codex-bin;
        })
      ];
  };
}
