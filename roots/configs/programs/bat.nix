{
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform) home-manager programs;
in

{
  unit = define.group {
    includes = [
      (programs.enable "bat")
      self.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module {
        home.shellAliases.cat = "bat";

        programs.bat.config = {
          theme = "TwoDark";
          style = "changes";
        };
      })
    ];
  };
}
