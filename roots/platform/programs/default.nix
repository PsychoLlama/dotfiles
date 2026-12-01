# Programs that need no more than installing. One that takes configuration
# from other components has a file of its own here.
{
  lib,
  root,
  self,
  ...
}:

let
  inherit (root) home-manager;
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

    /**
      Installs a package from `pkgs.unstable`.

      # Type

      ```
      package :: String -> Emission
      ```
    */
    package =
      name:
      home-manager.module (
        { pkgs, ... }:
        {
          home.packages = [ pkgs.unstable.${name} ];
        }
      );

    /**
      Installs a program from `pkgs.unstable` through its Home Manager module.

      # Type

      ```
      enable :: String -> Emission
      ```
    */
    enable =
      name:
      home-manager.module (
        { lib, pkgs, ... }:
        {
          programs.${name} = {
            enable = lib.mkDefault true;
            package = lib.mkDefault pkgs.unstable.${name};
          };
        }
      );
  };
}
