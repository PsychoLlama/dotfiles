{
  user,
  platform,
  self,
  define,
  ...
}:

let
  bottom = self;
  inherit (platform) programs;
  inherit (user) home-manager;
in

{
  unit = define.group {
    includes = [
      (programs.enable "bottom")
      bottom.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module ({ programs.bottom.settings.flags.temperature_type = "f"; }))
    ];
  };
}
