# Nushell, extended by whoever has something to add to the shell.
{
  user,
  types,
  root,
  self,
  define,
  ...
}:

let
  nushell = self;
  t = types;
  inherit (root) programs text;
  inherit (user) home-manager;

  inherit (root.programs.nushell) hooks;

in

{
  # Abbreviations expanded inline at the prompt, by what is typed. Unlike
  # aliases, the expansion is committed to history, keeping substring search
  # reliable.
  abbreviation = define.collection {
    scope = user.scope;
    type = t.attrs-of t.str;
    allow-unread = true;
  };

  # Part of `config.nu`: Nu, or a file to source.
  config = define.collection {
    scope = user.scope;
    type = text.vars.type;
    allow-unread = true;
  };

  # Part of `env.nu`: Nu, or a file to source.
  env = define.collection {
    scope = user.scope;
    type = text.vars.type;
    allow-unread = true;
  };

  # A directory of modules, importable by name: `use <module>`.
  library = define.collection {
    scope = user.scope;
    type = t.path;
    allow-unread = true;
  };

  unit = define.group {
    includes = [
      (programs.enable "nushell")
      nushell.main
    ];
  };

  main = define.component {
    uses = {
      abbreviations = nushell.abbreviation;
      config = nushell.config;
      env = nushell.env;
      libraries = nushell.library;
      pre-prompt = hooks.pre-prompt;
    };

    provides =
      {
        abbreviations,
        config,
        env,
        libraries,
        pre-prompt,
      }:
      [
        (home-manager.module (
          args@{ lib, ... }:

          let
            nu = lib.hm.nushell.toNushell { };
            render = lib.concatMapStringsSep "\n" (
              entry: if text.lib.is-file entry then "source ${entry}" else entry
            );

            # Some modules use POSIX interpolation, which Nushell doesn't
            # support. Just ignore them.
            session-variables = lib.filterAttrs (
              _: value: !(lib.isString value && lib.strings.hasInfix "\${" value)
            ) args.config.home.sessionVariables;
          in

          {
            programs.nushell = {
              # Loaded below, minus what Nushell cannot parse.
              loadSessionVariables = false;

              extraConfig = lib.mkMerge [
                ''
                  ${render config}

                  load-env ${nu session-variables}
                ''

                # Ordered after the rest of the config, which is free to replace
                # `$env.config`. Without it the position depends on module order.
                (lib.mkOrder 1100 ''
                  $env.config.abbreviations = ($env.config.abbreviations | merge ${nu (lib.mergeAttrsList abbreviations)})
                '')

                (lib.mkIf (pre-prompt != [ ]) (
                  lib.mkOrder 1100 ''
                    $env.config.hooks.pre_prompt = ($env.config.hooks.pre_prompt? | default [] | append ${
                      nu (map (code: { inherit code; }) pre-prompt)
                    })
                  ''
                ))
              ];

              extraEnv = lib.mkMerge [
                (lib.mkIf (libraries != [ ]) ''
                  $env.NU_LIB_DIRS ++= ${nu (map (library: "${library}") libraries)}
                '')

                (render env)
              ];
            };
          }
        ))
      ];
  };
}
