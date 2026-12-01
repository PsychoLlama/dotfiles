# Everything I build myself, given a package set.
{ pkgs }:

{
  chrome-devtools-mcp = pkgs.callPackage ./chrome-devtools-mcp { };
  claude-code-bin = pkgs.callPackage ./claude-code { };
  codex-bin = pkgs.callPackage ./codex { };
  nvim-rs = pkgs.wrapNeovim (pkgs.callPackage ./nvim-rs { }) { };
}
