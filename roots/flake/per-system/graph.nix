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
  t = types;
  graph = self;
in

{
  lib = {
    # The name without what is the same everywhere. `hosts:ava.unit[ava]` is
    # `ava[ava]`, and `configs:services.ntfy.unit` is `services.ntfy`. What is
    # loaded from another root leads with its name: `platform:host[ava]`,
    # `rhizome/nixpkgs:set`.
    display =
      { address, label }:
      let
        parts =
          address.path
          ++ lib.optional (
            !lib.elem address.name [
              "unit"
              "instance"
            ]
          ) address.name;

        path = lib.concatStringsSep "." parts;

        name =
          if
            lib.elem address.root [
              null
              "dotfiles/configs"
              "dotfiles/hosts"
            ]
          then
            path
          else
            "${lib.removePrefix "dotfiles/" address.root}:${path}";
      in
      if label == null then name else "${name}[${label}]";
  };

  # The routes of the tree this is evaluated in. Whoever calls `eval`
  # states its own result.
  routes = define.fact { type = t.list t.attrs; };

  unit = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (flake) inputs;
      inherit (graph) routes;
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
            inherit routes;
            inherit (graph.lib) display;
            format = "svg";
          };
        })
      ];
  };
}
