{
  types,
  units,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (units.platform) host nixpkgs;
in

{
  # A NixOS module for the host.
  module = define.collection {
    scope = host.scope;
    type = t.module;
    combine = map self.lib.locate;
  };

  # A machine to build, with every module written for it.
  machine = define.collection {
    type = {
      name = t.str;
      system = t.str;
      modules = t.list t.module;
    };
  };

  lib = {
    /**
      A module as its writer emitted it, wrapped so errors name the file
      of the unit that wrote it.

      # Type

      ```
      locate :: { file :: Path, value :: Module } -> Module
      ```
    */
    locate =
      { file, value }:
      {
        _file = file;
        imports = [ value ];
      };
  };

  unit = define.unit {
    uses = {
      inherit (host) name;
      inherit (nixpkgs) system;
      modules = self.module;
    };

    provides =
      {
        name,
        system,
        modules,
      }:
      [
        (self.machine {
          inherit name system;
          inherit modules;
        })
      ];
  };
}
