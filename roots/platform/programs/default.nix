# Programs that need no more than installing. One that takes configuration
# from other units has a file of its own here.
{ root, ... }:

let
  inherit (root) home-manager;
in

{
  lib = {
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
