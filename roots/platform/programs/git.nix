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

  collection =
    type:
    define.collection {
      scope = user.scope;
      inherit type;
      allow-unread = true;
    };
in

{
  # A pattern ignored in every repository.
  ignore = collection t.str;

  # Part of the config, by section. Statements merge.
  settings = collection t.attrs;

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
