# Codex, rendered from what units state for it and for every agent.
{
  types,
  root,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (root)
    agents
    home-manager
    nixos
    programs
    user
    ;
in

{
  # Part of `config.toml`. Attrsets merge and lists join.
  settings = define.collection {
    scope = user.scope;
    type = t.attrs;
    allow-unread = true;
  };

  unit = define.unit {
    uses = {
      inherit (agents) context;
      skills = agents.skill;
      settings = self.settings;
    };

    provides =
      {
        context,
        skills,
        settings,
      }:
      [
        (home-manager.module (
          { lib, pkgs, ... }:
          {
            home.file = lib.mapAttrs' (
              name: source: lib.nameValuePair ".agents/skills/${name}" { inherit source; }
            ) (agents.lib.skills pkgs "codex" skills);
          }
        ))

        # Codex insists on mutating the user's config, so that file is left
        # writable and untracked. What is stated lands in the system-level
        # config instead.
        (nixos.module (
          { pkgs, ... }:

          let
            toml = pkgs.formats.toml { };
          in

          {
            environment.systemPackages = [ pkgs.unstable.custom.codex-bin ];

            environment.etc."codex/config.toml".source = toml.generate "codex-config.toml" (
              programs.lib.merge (
                settings
                ++ [
                  # The nearest thing to `~/.claude/CLAUDE.md`. Codex reads a
                  # file too, but only from the user's home.
                  { developer_instructions = context; }
                ]
              )
            );
          }
        ))
      ];
  };
}
