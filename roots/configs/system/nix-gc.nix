# Garbage collection: old generations, and the roots of projects gone idle.
# nix-direnv refreshes a project's roots each time it loads, and rebuilds
# them when they are gone.
{
  host,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (host) nixos;
  inherit (platform.system) maintenance;
  inherit (self.vars) idle;
in

{
  # How long a root goes unused before it is dropped.
  vars.idle = "30d";

  main = define.component {
    provides = [
      (maintenance.task "nh-clean")

      (nixos.module (
        { config, ... }:

        let
          limit = config.boot.loader.systemd-boot.configurationLimit;

          # A boot entry must not outlive its generation.
          keep = if limit == null then 5 else limit;
        in

        {
          programs.nh.clean = {
            enable = true;
            extraArgs = "--keep ${toString keep} --keep-since ${idle}";
          };

          systemd = {
            # Started by the maintenance window instead.
            timers.nh-clean.enable = false;

            services.nh-clean.serviceConfig = {
              Nice = 19;
              IOSchedulingClass = "idle";
            };
          };
        }
      ))
    ];
  };

  unit = define.group {
    includes = [
      root.system.maintenance.unit
      self.main
    ];
  };
}
