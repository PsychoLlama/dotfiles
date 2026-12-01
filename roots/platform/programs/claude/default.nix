# Claude Code, rendered from what components state for it and for every agent.
#
# Replaces home-manager's `programs.claude-code`. We use almost none of it
# and fight the rest: its plugin support wraps the binary (which breaks
# Claude's CLI flag parsing outright), its `marketplaces` option overwrites
# `settings.extraKnownMarketplaces` wholesale, and its `skills` rejects
# derivations. What's left is a thin mapping onto `home.file`.
{
  lib,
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
    programs
    user
    ;

  collection =
    fields:
    define.collection (
      {
        scope = user.scope;
        allow-unread = true;
      }
      // fields
    );

  plugin = t.from {
    name = t.str;
    description = t.default t.str "";

    # LSP and MCP servers by name, rendered to `.lsp.json` and `.mcp.json`
    # at the plugin root.
    lsp = t.default t.attrs { };
    mcp = t.default t.attrs { };
  };
in

{
  # Part of `settings.json`. Attrsets merge and lists join.
  settings = collection { type = t.attrs; };

  # A command run when something happens in a session.
  hook = collection {
    type = {
      # When it runs: `PreToolUse`, `SessionStart`, and so on.
      event = t.str;

      # Narrows the event, such as to tool names: `Write|Edit`.
      matcher = t.optional t.str;

      command = t.path;
    };
  };

  # Key bindings by context, then by key. Null unbinds.
  keybinding = collection {
    type = t.attrs-of (t.attrs-of (t.either t.str t.null));
    combine = entries: lib.foldl' lib.recursiveUpdate { } (map (entry: entry.value) entries);
  };

  # A locally-defined plugin, published through an inline marketplace. It
  # may hold packages, so it may be a function of the Home Manager module's
  # arguments: `{ config, lib, pkgs, ... }: { }`.
  #
  # Every plugin is provisioned *disabled*: the marketplace makes it
  # available, and each repository enables the ones it wants through its own
  # project settings.
  plugin = collection { type = t.either plugin t.function; };

  package = define.derived {
    scope = nixpkgs.scope;
    uses = { inherit (root.pkgs) unstable; };
    value = { unstable }: unstable.callPackage ./_package { };
  };

  unit = define.component {
    uses = {
      inherit (self) package;
      inherit (agents) context;
      rules = agents.rule;
      commands = agents.command;
      skills = agents.rendered;
      trusted-directories = user.trusted-directory;
      settings = self.settings;
      hooks = self.hook;
      keybindings = self.keybinding;
      plugins = self.plugin;
    };

    provides =
      {
        context,
        rules,
        commands,
        skills,
        trusted-directories,
        settings,
        hooks,
        keybindings,
        plugins,
        package,
      }:
      [
        (home-manager.module (
          args@{
            pkgs,
            lib,
            config,
            ...
          }:

          let
            json = pkgs.formats.json { };
            home = "${config.home.homeDirectory}/.claude";

            resolve = value: if lib.isFunction value then value args else value;

            # Claude Code needs absolute prefixes; expand a leading `~` to the home dir.
            toAbsolute =
              dir:
              if lib.hasPrefix "~/" dir then "${config.home.homeDirectory}/${lib.removePrefix "~/" dir}" else dir;

            installed = lib.sortOn (plugin: plugin.name) (
              map (value: t.validate "claude.plugin" plugin (resolve value)) plugins
            );

            manifests =
              plugin:
              [
                {
                  name = "plugins/${plugin.name}/.claude-plugin/plugin.json";
                  path = json.generate "plugin.json" { inherit (plugin) name description; };
                }
              ]
              ++ lib.optional (plugin.lsp != { }) {
                name = "plugins/${plugin.name}/.lsp.json";
                path = json.generate "lsp.json" plugin.lsp;
              }
              ++ lib.optional (plugin.mcp != { }) {
                name = "plugins/${plugin.name}/.mcp.json";
                path = json.generate "mcp.json" plugin.mcp;
              };

            # Copied, not linked. Claude refuses manifests that resolve outside the
            # plugin directory.
            marketplace = pkgs.runCommand "claude-marketplace" { } (
              lib.concatMapStrings
                (entry: ''
                  install -Dm644 ${entry.path} "$out/${entry.name}"
                '')
                (
                  [
                    {
                      name = ".claude-plugin/marketplace.json";
                      path = json.generate "marketplace.json" {
                        name = "managed";
                        owner.name = "Nix";
                        plugins = map (plugin: {
                          inherit (plugin) name description;
                          source = "./plugins/${plugin.name}";
                        }) installed;
                      };
                    }
                  ]
                  ++ lib.concatMap manifests installed
                )
            );

            # `<home>/<subdir>/<name>.md` for each entry.
            markdown =
              subdir:
              lib.mapAttrs' (name: source: lib.nameValuePair "${home}/${subdir}/${name}.md" { inherit source; });

            # One matcher group per hook, under its event.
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
            }) hooks;
          in

          {
            # Deliberately unwrapped. Wrapping `claude` breaks its CLI flag parsing.
            home.packages = [ package ];

            home.file = lib.mkMerge [
              {
                "${home}/CLAUDE.md".text = context;

                "${home}/settings.json".source = json.generate "claude-settings.json" (
                  programs.lib.merge (
                    settings
                    ++ hook-settings
                    ++ lib.optional (trusted-directories != [ ]) {
                      permissions.additionalDirectories = map toAbsolute trusted-directories;
                    }
                    ++ lib.optional (installed != [ ]) {
                      # Declared here rather than in `plugins/known_marketplaces.json`, which
                      # Claude Code rewrites at runtime and cannot be a read-only store symlink.
                      extraKnownMarketplaces.managed.source = {
                        source = "directory";
                        path = "${marketplace}";
                      };

                      enabledPlugins = lib.listToAttrs (
                        map (plugin: lib.nameValuePair "${plugin.name}@managed" false) installed
                      );
                    }
                    ++ [ { "$schema" = "https://json.schemastore.org/claude-code-settings.json"; } ]
                  )
                );
              }

              (lib.mkIf (keybindings != { }) {
                "${home}/keybindings.json".source = json.generate "claude-keybindings.json" {
                  "$schema" = "https://www.schemastore.org/claude-code-keybindings.json";
                  bindings = lib.mapAttrsToList (context: bindings: { inherit context bindings; }) keybindings;
                };
              })

              (markdown "rules" rules)
              (markdown "commands" commands)

              # `recursive` links each file inside the skill separately, so
              # `skills/<name>` stays a real directory. Without it the whole thing is
              # one symlink into the store, and nothing can be dropped alongside a
              # skill at runtime.
              (lib.mapAttrs' (
                name: source:
                lib.nameValuePair "${home}/skills/${name}" {
                  inherit source;
                  recursive = true;
                }
              ) (skills "claude"))
            ];
          }
        ))
      ];
  };
}
