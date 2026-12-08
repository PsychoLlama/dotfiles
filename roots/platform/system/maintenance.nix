# A window for unattended upkeep: one timer, and the services it starts.
# They run one at a time, in the order they were stated.
{
  lib,
  types,
  host,
  self,
  define,
  ...
}:

let
  t = types;
  maintenance = self;
  inherit (host) nixos;
in

{
  # When the window opens. Mirrors `systemd.timers.<name>.timerConfig`.
  schedule = define.fact {
    scope = host.scope;
    type = t.attrs;
  };

  # A systemd service to run in the window, by name: `nh-clean`.
  task = define.collection {
    scope = host.scope;
    type = t.str;
  };

  unit = define.component {
    uses = {
      inherit (maintenance) schedule;
      tasks = maintenance.task;
    };

    provides =
      { schedule, tasks }:

      let
        service = task: "${task}.service";

        # Each waits for the one stated before it.
        ordering = lib.zipListsWith (
          before: task: lib.nameValuePair task { after = [ (service before) ]; }
        ) tasks (lib.drop 1 tasks);
      in

      [
        (nixos.module (
          { pkgs, ... }:

          {
            systemd = {
              timers.maintenance = {
                wantedBy = [ "timers.target" ];
                timerConfig = schedule;
              };

              services = lib.listToAttrs ordering // {
                # A target would stay active and never start twice.
                maintenance = {
                  description = "Maintenance window";
                  wants = map service tasks;

                  serviceConfig = {
                    Type = "oneshot";
                    ExecStart = lib.getExe' pkgs.coreutils "true";
                  };
                };
              };
            };
          }
        ))
      ];
  };
}
