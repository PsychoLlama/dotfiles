# What I tell every agent.
{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) agents;
  inherit (root.agents) skills;
in

{
  main = define.component {
    provides = [
      (agents.context ''
        # Environment

        - Nix is installed with `nix-command flakes` enabled.
        - Prefer the `nix` command (`nix build` over `nix-build`, `nix shell` over `nix-shell`, etc).
        - Prefer `fd` over `find`.
      '')

      (agents.context ''
        # Commit Messages

        - Imperative title, descriptive body (markdown).
        - Capture context not otherwise available (goal, failed approaches, decisions, etc).
      '')

      (agents.rule { authoring-agent-files = ./rules/authoring-agent-files.md; })
      (agents.rule { authoring-memory-files = ./rules/authoring-memory-files.md; })
    ];
  };

  unit = define.group {
    includes = [
      self.main
      skills.codex-review.unit
      skills.notify.unit
      skills.nushell-development.unit
      skills.pull-requests.unit
      skills.using-nix.unit
    ];
  };
}
