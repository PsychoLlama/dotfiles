# Encrypted files, decrypted on the machine with agenix. Each is encrypted to
# the admins and to every machine that states it.
{
  lib,
  types,
  host,
  flake,
  root,
  self,
  define,
  ...
}:

let
  secrets = self;
  t = types;
  inherit (host) nixos;
  inherit (root.secrets) identity;
in

{
  # A fact holding an encrypted file, for a component that needs one:
  # `auth-key = define.fact secrets.vars.secret;`.
  vars.secret = {
    scope = host.scope;
    type = t.path;
  };

  # An encrypted file, decrypted to `/run/agenix/<name>`. Mirrors
  # `age.secrets.<name>`.
  file = define.collection {
    scope = host.scope;

    type = {
      name = t.str;
      file = t.path;

      # Who may read it once decrypted. Root, unless given.
      owner = t.optional t.str;
    };
  };

  # A person's public key, which every secret is encrypted to. Its private
  # half can read, edit and rekey them all.
  admin = define.collection {
    type = t.str;
    allow-unread = true;
  };

  # One machine's key for one file. Unscoped, so the rules see every machine.
  recipient = define.collection {
    type = {
      file = t.path;
      public-key = t.str;
    };
  };

  # Who each file is encrypted to: the admins, then the machines using it.
  recipients = define.derived {
    uses = {
      admins = secrets.admin;
      entries = secrets.recipient;
    };

    value =
      { admins, entries }:
      lib.mapAttrsToList (_: group: {
        file = (lib.head group).file;
        publicKeys = lib.unique (admins ++ map (entry: entry.public-key) group);
      }) (lib.groupBy (entry: toString entry.file) entries);
  };

  unit = define.component {
    uses = {
      inherit (flake) inputs;
      files = secrets.file;
      paths = identity.path;
      public-keys = identity.public-key;
    };

    provides =
      {
        inputs,
        files,
        paths,
        public-keys,
      }:
      let
        checked = lib.throwIf (
          files != [ ] && public-keys == [ ]
        ) "secrets: this machine states secrets but no `secrets.identity.public-key`." files;
      in
      [
        (nixos.module {
          imports = [ inputs.agenix.nixosModules.default ];

          age.identityPaths = paths;
          age.secrets = lib.listToAttrs (
            map (
              secret:
              lib.nameValuePair secret.name (
                lib.filterAttrs (_: value: value != null) { inherit (secret) file owner; }
              )
            ) checked
          );
        })

        (secrets.recipient.each (
          lib.concatMap (
            secret:
            map (public-key: {
              inherit (secret) file;
              inherit public-key;
            }) public-keys
          ) checked
        ))
      ];
  };
}
