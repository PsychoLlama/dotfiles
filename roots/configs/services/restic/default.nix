{
  host,
  user,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform.services) restic;
  inherit (root.profiles.home-lab) lab;
in

{
  main = define.component {
    uses = {
      inherit lab;
      username = user.name;
      hostname = host.name;
    };

    provides =
      {
        username,
        hostname,
        lab,
      }:

      let
        homeDirectory = "/home/${username}";
      in

      [
        (restic.environment ./env.age)

        (restic.backup {
          name = username;

          settings = {
            repository = "rest:${lab.backups}/workstation-${hostname}/";
            initialize = true;

            paths = [
              homeDirectory
              "/root"
              "/var/log"
            ];

            exclude = [
              # Exclude all projects except these. Must match children, not the
              # parent, or the negations never apply.
              "${homeDirectory}/projects/*"
              "!${homeDirectory}/projects/psychollama"
              "!${homeDirectory}/projects/taylor1791"
              "!${homeDirectory}/projects/@scratch"

              # Caches and temp
              "${homeDirectory}/.cache"
              "${homeDirectory}/.local/share/Trash"
              "${homeDirectory}/.npm"
              "${homeDirectory}/.cargo/registry"
              "${homeDirectory}/.cargo/git"

              # Build artifacts
              "**/node_modules"
              "**/target/debug"
              "**/target/release"
              "**/dist/"
              "**/.direnv"
              "**/result"

              # Git object store (working tree still backed up)
              "**/.git/objects"
              "**/.git/lfs"
            ];

            timerConfig = {
              OnCalendar = "daily";
              Persistent = true;
              RandomizedDelaySec = "1h";
            };
          };
        })
      ];
  };

  unit = define.group {
    includes = [
      root.secrets.unit
      restic.unit
      self.main
    ];
  };
}
