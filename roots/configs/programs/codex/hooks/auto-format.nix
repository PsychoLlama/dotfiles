# Runs treefmt over the files an `apply_patch` touched. The codex side of
# Claude Code's auto-format hook.
{
  lib,
  nixpkgs,
  platform,
  define,
  ...
}:

let
  inherit (platform.programs) codex;
in

{
  unit = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (platform.pkgs) unstable;
    };

    provides =
      { pkgs, unstable }:

      let
        nu = lib.getExe unstable.nushell;
      in

      [
        (codex.hook {
          event = "PostToolUse";

          # Codex surfaces `apply_patch` under Claude's tool names.
          matcher = "Edit|Write";

          # The changed paths are only in `tool_response`, apply_patch's
          # summary: one `A`, `M` or `D` line per file. `$in` is read inside
          # `main`: at the top level, reading it and then spawning a command
          # trips a nushell compiler bug.
          command = lib.getExe (
            pkgs.writeScriptBin "codex-auto-format-hook"
              # nu
              ''
                #!/usr/bin/env -S ${nu} --stdin --no-config-file

                def main [] {
                  let payload = ($in | from json)

                  if (which treefmt | is-not-empty) {
                    let files = (
                      $payload.tool_response?
                      | default ""
                      | lines
                      | each { str trim }
                      | where {|line| ($line | str starts-with "A ") or ($line | str starts-with "M ") }
                      | each {|line| $line | str substring 2.. | str trim | path expand }
                      | where {|file| $file | path exists }
                    )

                    # Swallow treefmt's output and any failure: PostToolUse treats non-empty
                    # stdout as (potential) hook JSON, and a formatter error must not block.
                    if ($files | is-not-empty) {
                      try { treefmt ...$files | ignore }
                    }
                  }
                }
              ''
          );
        })
      ];
  };
}
