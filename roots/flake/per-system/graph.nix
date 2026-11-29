# `nix build dotfiles#graph`: who states what for whom, across every tree
# member. See `just graph`.
{
  lib,
  types,
  nixpkgs,
  flake,
  self,
  define,
  ...
}:

let
  # The name without what is the same everywhere. `platform.host.instance[ava]`
  # is `host[ava]`, and `services.ntfy.unit` is `services.ntfy`. What is
  # loaded from another root leads with its name: `nixpkgs.set`.
  display =
    { address, label }:
    let
      root = baseNameOf (toString address.namespace);

      parts =
        lib.optional (
          !lib.elem root [
            ""
            "dotfiles"
          ]
        ) root
        ++ lib.remove "platform" address.path
        ++ lib.optional (
          !lib.elem address.name [
            "unit"
            "instance"
          ]
        ) address.name;

      name = lib.concatStringsSep "." parts;
    in
    if label == null then name else "${name}[${label}]";
in

{
  # The routes of the tree this is evaluated in. Whoever calls `eval`
  # states its own result.
  routes = define.fact { type = types.list types.attrs; };

  unit = define.unit {
    uses = {
      pkgs = nixpkgs.set;
      inherit (flake) inputs;
      inherit (self) routes;
    };

    provides =
      {
        pkgs,
        inputs,
        routes,
      }:
      [
        (flake.per-system.package {
          graph = pkgs.callPackage inputs.rhizome.lib.render.dot {
            inherit routes display;
            format = "svg";
          };
        })
      ];
  };
}
