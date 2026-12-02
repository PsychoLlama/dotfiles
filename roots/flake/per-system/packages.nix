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
        (flake.export.packages {
          inherit (custom) chrome-devtools-mcp claude-code-bin codex-bin;
        })
      ];
  };
}
