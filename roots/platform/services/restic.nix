# Restic backups, sharing one encrypted environment file.
{
  types,
  host,
  root,
  self,
  define,
  ...
}:

let
  restic = self;
  t = types;
  inherit (root) secrets;
  inherit (host) nixos;
in

{
  # Variables every backup runs with, such as the repository's password.
  # Mirrors `environmentFile`.
  environment = define.fact secrets.vars.secret;

  # One backup. Mirrors `services.restic.backups.<name>`.
  backup = define.collection {
    scope = host.scope;

    type = {
      name = t.str;
      settings = t.attrs;
    };
  };

  unit = define.group {
    includes = [
      secrets.unit
      restic.main
    ];
  };

  main = define.component {
    uses = {
      inherit (root.pkgs) unstable;
      inherit (restic) environment;
      backups = restic.backup;
    };

    provides =
      {
        unstable,
        environment,
        backups,
      }:
      [
        (secrets.file {
          name = "restic-env";
          file = environment;
        })

        (nixos.module (
          { config, lib, ... }:

          {
            services.restic.backups = lib.listToAttrs (
              map (
                backup:
                lib.nameValuePair backup.name (
                  {
                    environmentFile = config.age.secrets.restic-env.path;
                    package = lib.mkDefault unstable.restic;
                  }
                  // backup.settings
                )
              ) backups
            );
          }
        ))
      ];
  };
}
