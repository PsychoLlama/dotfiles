{
  platform,
  flake,
  define,
  ...
}:

{
  unit = define.component {
    uses = { inherit (platform.pkgs) custom; };

    provides =
      { custom }:
      [
        (flake.per-system.package {
          inherit (custom) chrome-devtools-mcp claude-code-bin codex-bin;
        })
      ];
  };
}
