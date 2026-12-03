# Which commit of this config and of nixpkgs a generation was built from.
# Read by `sys version`.
{
  host,
  flake,
  platform,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  unit = define.component {
    uses = { inherit (flake) inputs; };

    provides = { inputs }: [
      (nixos.module (
        { config, ... }:

        {
          # Not `configurationRevision`: that is in the system path, so each
          # commit rebuilds what depends on it.
          environment.etc."revisions.json".text = builtins.toJSON {
            config = inputs.self.rev or inputs.self.dirtyRev or null;
            nixpkgs = config.system.nixos.revision;
          };
        }
      ))
    ];
  };
}
