# Overnight, when the machine is usually idle. A missed window is skipped.
{
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform.system) maintenance;
in

{
  main = define.component {
    provides = [
      (maintenance.schedule {
        OnCalendar = "daily";
        RandomizedDelaySec = "1h";
      })
    ];
  };

  unit = define.group {
    includes = [
      maintenance.unit
      self.main
    ];
  };
}
