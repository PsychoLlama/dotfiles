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
  restic = self;
  inherit (host) nixos;
  inherit (root.profiles.home-lab) lab;
in

{
  main = define.component {
    uses = {
      inherit (platform.pkgs) unstable;
      inherit lab;
      username = user.name;
    };

    provides = { username, unstable, lab }: [
      (nixos.module (
        {
          config,
          ...
        }:

        let
          inherit (config.home-manager.users.${username}.home) homeDirectory;
          inherit (config.networking) hostName;
        in

        {
          config = {
            age.secrets.restic-env.file = ./env.age;

            services.restic.backups.${username} = {
              repository = "rest:${lab.backups}/workstation-${hostName}/";
              initialize = true;
              environmentFile = config.age.secrets.restic-env.path;
              package = unstable.restic;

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
          };
        }
      ))
    ];
  };

  unit = define.group {
    includes = [
      # Its credentials are a secret.
      root.services.agenix.unit
      restic.main
    ];
  };
}
