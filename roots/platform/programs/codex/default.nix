# Codex, rendered from what components state for it and for every agent.
{
  types,
  nixpkgs,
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

  package = define.derived {
    scope = nixpkgs.scope;
    uses = { inherit (root.pkgs) unstable; };
    value = { unstable }: unstable.callPackage ./_package { };
  };

  unit = define.component {
    uses = {
      inherit (self) package;
      inherit (agents) context;
      skills = agents.rendered;
      settings = self.settings;
    };

    provides =
      {
        context,
        skills,
        settings,
        package,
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
            environment.systemPackages = [ package ];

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
