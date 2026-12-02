{
  user,
  platform,
  self,
  define,
  ...
}:

let
  bat = self;
  inherit (platform) programs;
  inherit (user) home-manager;
in

{
  unit = define.group {
    includes = [
      (programs.enable "bat")
      bat.main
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
