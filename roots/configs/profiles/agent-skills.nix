{ root, define, ... }:

{
  unit = define.group {
    includes = [
      root.agents.skills.codex-review.unit
      root.agents.skills.notify.unit
      root.agents.skills.nushell-development.unit
      root.agents.skills.pull-requests.unit
      root.agents.skills.using-nix.unit
    ];
  };
}
