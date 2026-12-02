{
  user,
  platform,
  self,
  define,
  ...
}:

let
  delta = self;
  inherit (platform) programs;
  inherit (user) home-manager;
in

{
  unit = define.group {
    includes = [
      (programs.enable "delta")
      delta.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module ({
        programs.delta = {
          enableGitIntegration = true;

          options = {
            dark = true;
            syntax-theme = "OneHalfDark";
          };
        };
      }))
    ];
  };
}
