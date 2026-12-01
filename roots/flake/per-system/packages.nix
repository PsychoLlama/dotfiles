{
  platform,
  configs,
  flake,
  define,
  ...
}:

{
  unit = define.component {
    uses = {
      claude-code-bin = platform.programs.claude.package;
      codex-bin = platform.programs.codex.package;
      chrome-devtools-mcp = configs.programs.claude.plugins.chrome-devtools.package;
    };

    provides =
      {
        claude-code-bin,
        codex-bin,
        chrome-devtools-mcp,
      }:
      [
        (flake.per-system.package {
          inherit chrome-devtools-mcp claude-code-bin codex-bin;
        })
      ];
  };
}
