# The `config` argument of `import <nixpkgs> { }`.
{
  types,
  units,
  define,
  ...
}:

let
  inherit (units.platform) host;
in

{
  # Names of unfree packages to allow.
  unfree-packages = define.collection {
    scope = host.scope;
    type = types.str;
  };
}
