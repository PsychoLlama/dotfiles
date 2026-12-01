# Git, configured by whoever has something to say about it.
{
  types,
  root,
  self,
  define,
  ...
}:

let
  git = self;
  t = types;
  inherit (root) home-manager programs user;
in

{
  # A pattern ignored in every repository.
  ignore = define.collection {
    scope = user.scope;
    type = t.str;
    allow-unread = true;
  };

  # Part of the config, by section. Statements merge.
  settings = define.collection {
    scope = user.scope;
    type = t.attrs;
    allow-unread = true;
  };

  unit = define.group {
    includes = [
      (programs.enable "git")
      git.main
    ];
  };

  main = define.component {
    uses = {
      inherit (user) identity;
      ignores = git.ignore;
      settings = git.settings;
    };

    provides =
      {
        identity,
        ignores,
        settings,
      }:
      [
        (home-manager.module (
          { lib, ... }:

          {
            programs.git = {
              inherit ignores;

              settings = lib.mkMerge (
                settings
                ++ [
                  {
                    user = {
                      name = lib.mkDefault identity.name;
                      email = lib.mkDefault identity.email;
                    };
                  }
                ]
              );
            };
          }
        ))
      ];
  };
}
