# A machine, and what is true of all of it.
{
  types,
  nixpkgs,
  root,
  inputs,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (root.platform) nixos;

  fact =
    type:
    define.fact {
      scope = self.scope;
      inherit type;
      allow-unread = true;
    };
in

{
  scope = define.scope { };

  name = fact t.str;

  instance = self.scope.instance (input: {
    label = input.name;

    type.name = self.name.type;

    includes = [
      (self.name input.name)

      (nixos.module (
        { config, lib, ... }:

        {
          networking.hostName = input.name;

          # Read by `sys version`. Not `configurationRevision`: that is in
          # the system path, so each commit rebuilds what depends on it.
          system.systemBuilderCommands = ''
            echo ${
              lib.escapeShellArg (
                builtins.toJSON {
                  config = inputs.self.rev or inputs.self.dirtyRev or null;
                  nixpkgs = config.system.nixos.revision;
                }
              )
            } > $out/revisions.json
          '';
        }
      ))

      nixos.unit
    ];
  });
}
