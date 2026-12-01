{
  platform,
  self,
  define,
  ...
}:

let
  delta = self;
  inherit (platform) home-manager programs;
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
