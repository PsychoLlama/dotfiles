# The `config` argument of `import <nixpkgs> { }`.
{
  types,
  units,
  define,
  ...
}:

{
  # Names of unfree packages to allow.
  unfree-packages = define.collection {
    scope = units.scope;
    type = types.str;
  };
}
