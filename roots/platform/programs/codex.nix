# Codex, rendered from what components state for it and for every agent.
{
  host,
  user,
  types,
  root,
  self,
  define,
  ...
}:

let
  codex = self;
  t = types;
  inherit (root) agents programs;
  inherit (host) nixos;
  inherit (user) home-manager;
in

{
  # Part of `config.toml`. Attrsets merge and lists join.
  settings = define.collection {
    scope = user.scope;
    type = t.attrs;
    allow-unread = true;
  };

  # A command run when something happens in a session.
  hook = define.collection {
    scope = user.scope;
    type = agents.vars.hook;
    allow-unread = true;
  };

  unit = define.component {
    uses = {
      inherit (root.pkgs) custom;
      inherit (agents) context;
      skills = agents.rendered;
      settings = codex.settings;
      hooks = codex.hook;
    };

    provides =
      {
        context,
        skills,
        settings,
        hooks,
        custom,
      }:
      [
        (home-manager.module (
          { lib, ... }:
          {
            home.file = lib.mapAttrs' (
              name: source: lib.nameValuePair ".agents/skills/${name}" { inherit source; }
            ) (skills "codex");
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
            environment.systemPackages = [ custom.codex-bin ];

            environment.etc."codex/config.toml".source = toml.generate "codex-config.toml" (
              programs.lib.merge (
                settings
                ++ agents.lib.hook-settings hooks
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
