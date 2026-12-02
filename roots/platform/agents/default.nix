# What every agent is told, whichever agent it is. Components state it here, and
# each tool reads it and renders it its own way.
{
  user,
  lib,
  types,
  nixpkgs,
  root,
  self,
  define,
  ...
}:

let
  agents = self;
  t = types;
  inherit (root) text;
in

{
  # A section of global memory: Claude Code's `CLAUDE.md`, codex's session
  # instructions, and so on. Markdown, or a file of it.
  context = define.collection {
    scope = user.scope;
    allow-unread = true;

    type = text.vars.type;

    combine = lib.concatMapStringsSep "\n" (
      entry: if text.lib.is-file entry.value then builtins.readFile entry.value else entry.value
    );
  };

  # Rule files by name. Markdown, in Claude Code's path-scoped rule format.
  # Tools without an equivalent may render a subset or ignore them.
  rule = define.collection {
    scope = user.scope;
    allow-unread = true;

    type = t.attrs-of t.path;
    combine = agents.lib.by-name;
  };

  # Slash-command files by name. Not every tool supports commands.
  command = define.collection {
    scope = user.scope;
    allow-unread = true;

    type = t.attrs-of t.path;
    combine = agents.lib.by-name;
  };

  # Something an agent can be taught to do.
  skill = define.collection {
    scope = user.scope;
    allow-unread = true;

    type = {
      # Written to frontmatter and used as its directory name.
      name = t.str;

      # When the agent should use this skill.
      description = t.str;

      # Markdown body without frontmatter. A minijinja template.
      body = t.path;

      # Agents for which this skill is provisioned.
      targets = t.default (t.list t.str) [
        "claude"
        "codex"
      ];

      # More YAML frontmatter fields.
      frontmatter = t.default t.attrs { };

      # Template variables by name, then by agent.
      vars = t.default (t.attrs-of t.attrs) { };

      # Files or directories linked alongside `SKILL.md`: shared paths, or
      # paths by agent.
      files = t.default t.attrs { };
    };
  };

  lib = {
    /**
      What was stated by name, as one attrset.

      # Type

      ```
      by-name :: [{ value :: Attrs }] -> Attrs
      ```
    */
    by-name = entries: lib.mergeAttrsList (map (entry: entry.value) entries);

    /**
      Hooks as the settings Claude Code and codex both read: one matcher
      group per hook, under its event.

      # Type

      ```
      hook-settings :: [Hook] -> [Attrs]
      ```
    */
    hook-settings = map (hook: {
      hooks.${hook.event} = [
        (
          lib.optionalAttrs (hook.matcher != null) { inherit (hook) matcher; }
          // {
            hooks = [
              {
                type = "command";
                command = "${hook.command}";
              }
            ];
          }
        )
      ];
    });
  };

  # A command an agent runs when something happens in a session.
  vars.hook = {
    # When it runs: `PreToolUse`, `SessionStart`, and so on.
    event = t.str;

    # Narrows the event, such as to tool names: `Write|Edit`.
    matcher = t.optional t.str;

    command = t.path;
  };

  /**
    The skills written for one agent, rendered, by name.

    # Type

    ```
    rendered :: String -> { [String] :: Package }
    ```
  */
  rendered = define.derived {
    scope = user.scope;

    uses = {
      inherit (nixpkgs) pkgs;
      skills = agents.skill;
    };

    value =
      { pkgs, skills }:
      agent:
      lib.listToAttrs (
        map (
          skill:
          lib.nameValuePair skill.name (
            pkgs.callPackage ./_render.nix {
              inherit agent;

              skill = {
                inherit (skill) name body files;
                frontmatter = {
                  inherit (skill) name description;
                }
                // skill.frontmatter;

                vars = {
                  SKILL_DIRECTORY = {
                    claude = "\${CLAUDE_SKILL_DIR}";
                    codex = "~/.agents/skills/${skill.name}";
                  };
                }
                // skill.vars;
              };
            }
          )
        ) (lib.filter (skill: lib.elem agent skill.targets) skills)
      );
  };
}
