# Overnight, when the machine is usually idle.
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
        Persistent = true;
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
