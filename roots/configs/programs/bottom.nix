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
      (programs.enable "bottom")
      self.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module ({ programs.bottom.settings.flags.temperature_type = "f"; }))
    ];
  };
}
