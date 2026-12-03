# The `agenix.rules` output, read by `agenix-rules.nix`: each secret by its
# path in this repository.
{
  lib,
  flake,
  platform,
  define,
  ...
}:

{
  unit = define.component {
    uses = {
      inherit (flake) inputs;
      inherit (platform.secrets) recipients;
    };

    provides =
      { inputs, recipients }:
      [
        (flake.export.outputs {
          agenix.rules = lib.listToAttrs (
            map (
              secret:
              lib.nameValuePair (lib.removePrefix "${inputs.self}/" (toString secret.file)) {
                inherit (secret) publicKeys;
              }
            ) recipients
          );
        })
      ];
  };
}
