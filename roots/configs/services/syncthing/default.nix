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
  inherit (platform) secrets;
  inherit (host) nixos;
  inherit (platform.system.observability) scrape;
  inherit (self.vars) password;
in

{
  # The name the web UI's password is decrypted under.
  vars.password = "syncthing-gui-password";

  main = define.component {
    uses = {
      username = user.name;
    };

    provides = { username }: [
      # In plain text. `syncthing-init` hashes it, running as the user.
      (secrets.file {
        name = password;
        file = ./gui-password.age;
        owner = username;
      })

      # The web UI serves them, where it listens by default.
      (scrape {
        job = "syncthing";
        port = 8384;
      })

      (nixos.module (
        {
          config,
          pkgs,
          ...
        }:

        let
          inherit (config.home-manager.users.${username}.home) homeDirectory;
        in

        {
          services.syncthing = {
            enable = true;

            # Use stable. New version expects flags in a different style.
            package = pkgs.syncthing;

            user = username;
            group = "users";
            dataDir = homeDirectory;
            guiPasswordFile = config.age.secrets.${password}.path;

            settings = {
              options = {
                urAccepted = 3;

                # Peers are pinned to tailnet names. Nothing is announced,
                # and nothing outside carries a connection.
                globalAnnounceEnabled = false;
                localAnnounceEnabled = false;
                relaysEnabled = false;
                natEnabled = false;
              };

              gui = {
                theme = "dark";
                user = "admin";

                # The collector scrapes without signing in.
                metricsWithoutAuth = true;
              };

              # A general-purpose box for reliable storage.
              folders."${homeDirectory}/attic" = {
                id = "attic";
                label = "Attic";
                devices = [
                  "file-server"
                  "phone"
                ];
              };

              devices = {
                file-server = {
                  addresses = [ "tcp://nas-001" ];
                  id = "SJZG6UN-EOBGJV6-RAV5X5F-6QBWY6U-AE5TXOT-2E57WP7-CAWQJRX-F3AO5QG";
                };

                phone = {
                  addresses = [ "tcp://pixel-7" ];
                  id = "7B5KM6T-7NXKMY5-KM7TIQJ-WFX2OBO-OHMZOPA-HAXTV5B-5RNKXFM-OEF5AAL";
                };
              };
            };
          };
        }
      ))
    ];
  };

  unit = define.group {
    includes = [
      root.secrets.unit
      self.main
    ];
  };
}
