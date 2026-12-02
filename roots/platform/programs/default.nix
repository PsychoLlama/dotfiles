# Programs that need no more than installing. One that takes configuration
# from other components has a file of its own here.
{
  user,
  lib,
  types,
  root,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (user) home-manager;
in

{
  lib = {
    /**
      Merges settings stated in parts. Attrsets merge, lists join, and
      anything else takes the last.

      # Type

      ```
      merge :: [Attrs] -> Attrs
      ```
    */
    merge = lib.zipAttrsWith (
      _: values:
      if lib.all lib.isAttrs values then
        self.lib.merge values
      else if lib.all lib.isList values then
        lib.concatLists values
      else
        lib.last values
    );
  };

  /**
    Installs a package from the unstable set.
  */
  package = define.component (name: {
    type = t.str;
    label = name;
    uses = { inherit (root.pkgs) unstable; };

    provides =
      { unstable }:
      [
        (home-manager.module { home.packages = [ unstable.${name} ]; })
      ];
  });

  /**
    Installs a program from the unstable set through its Home Manager module.
  */
  enable = define.component (name: {
    type = t.str;
    label = name;
    uses = { inherit (root.pkgs) unstable; };

    provides =
      { unstable }:
      [
        (home-manager.module (
          { lib, ... }:
          {
            programs.${name} = {
              enable = lib.mkDefault true;
              package = lib.mkDefault unstable.${name};
            };
          }
        ))
      ];
  });
}
