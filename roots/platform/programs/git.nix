# Git, configured by whoever has something to say about it.
{
  user,
  types,
  root,
  self,
  define,
  ...
}:

let
  git = self;
  t = types;
  inherit (root) programs;
  inherit (user) home-manager;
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
      inherit (user) email full-name;
      ignores = git.ignore;
      settings = git.settings;
    };

    provides =
      {
        email,
        full-name,
        ignores,
        settings,
      }:
      [
        (home-manager.module (
          { lib, ... }:

          {
            programs.git = {
              inherit ignores;

              # Nothing is signed. Home Manager would name GnuPG as the
              # signer all the same.
              signing.format = null;

              settings = lib.mkMerge (
                settings
                ++ [
                  {
                    user = {
                      name = lib.mkDefault full-name;
                      email = lib.mkDefault email;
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
