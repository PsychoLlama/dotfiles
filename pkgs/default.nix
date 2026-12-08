# Everything I build myself, given a package set.
{ pkgs, inputs }:

{
  # The CLI alone. The flake's `packages` evaluate a nixpkgs of their own.
  agenix = pkgs.callPackage "${inputs.agenix}/pkgs/agenix.nix" { };

  chrome-devtools-mcp = pkgs.callPackage ./chrome-devtools-mcp { };
  claude-code-bin = pkgs.callPackage ./claude-code { };
  codex-bin = pkgs.callPackage ./codex { };
  dictation = pkgs.callPackage ./dictation { };
  nvim-rs = pkgs.wrapNeovim (pkgs.callPackage ./nvim-rs { }) { };
  speak = pkgs.callPackage ./speak { };
}
