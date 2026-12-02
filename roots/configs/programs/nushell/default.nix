{
  user,
  nixpkgs,
  platform,
  self,
  define,
  ...
}:

let
  inherit (user) home-manager;
  inherit (platform.programs) nushell;
in

{
  main = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (platform.pkgs) unstable;
    };

    provides =
      { pkgs, unstable }:

      let
        zoxide = pkgs.runCommand "zoxide-init" { buildInputs = [ unstable.zoxide ]; } ''
          zoxide init nushell > "$out"
        '';
      in

      [
        (nushell.config ./config.nu)
        (nushell.config zoxide)
        (nushell.env ./env.nu)
        (nushell.library ./libraries)
        (nushell.abbreviation { p = "project"; })

        (home-manager.module (
          { config, lib, ... }:

          {
            # Use the default aliases, except for `ls` overrides. Nushell has
            # a great `ls` replacement.
            programs.nushell.shellAliases =
              lib.filterAttrs (key: value: key != "l" && key != "ls") config.home.shellAliases
              // {
                l = "ls --all";
              };

            # The default completions are incompatible with newer versions of Nushell.
            programs.zoxide.enableNushellIntegration = false;
          }
        ))
      ];
  };

  unit = define.group {
    includes = [
      nushell.unit
      self.main
    ];
  };
}
