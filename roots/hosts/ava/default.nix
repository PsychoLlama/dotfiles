# My personal laptop and primary development machine.
{
  host,
  user,
  platform,
  configs,
  flake,
  self,
  define,
  ...
}:

let
  ava = self;
  inherit (host) nixos;
  inherit (user) home-manager;
  inherit (platform) secrets theme;

  inherit (configs) profiles;
in

{
  # The login, and what only this machine wants in it.
  account = define.component {
    uses = { inherit (user) full-name name; };

    provides =
      { full-name, name }:
      [
        (nixos.module (
          { config, ... }:

          let
            shell = config.home-manager.users.${name}.programs.nushell.package;
          in

          {
            # Important! Keep this in sync with the HM user shell.
            environment.shells = [ shell ];

            users.users.${name} = {
              isNormalUser = true;
              description = full-name;
              shell = shell;

              extraGroups = [
                "wheel"

                # Serial access, for flashing keyboard firmware.
                "dialout"
              ];
            };
          }
        ))

        (home-manager.module (
          { config, ... }:

          {
            home.stateVersion = "22.05";

            wayland.windowManager.sway.config.output = {
              # Built in display. Sits below the external, horizontally centered:
              # (3440 - 1920) / 2 = 760.
              "eDP-1".position = "760 1440";

              # External monitor.
              "LG Electronics LG ULTRAWIDE 404NTLEDA584" = {
                transform = "normal";
                position = "0 0";
              };
            };

            # Where the flake lives on disk, used by `nh os` / `nh home`.
            programs.nh.flake = "${config.home.homeDirectory}/projects/psychollama/dotfiles";
          }
        ))
      ];
  };

  hardware = define.component {
    uses = { inherit (flake) inputs; };

    provides = { inputs }: [
      (nixos.module (
        { lib, ... }:

        {
          imports = [
            inputs.nixos-hardware.nixosModules.lenovo-thinkpad-p1-gen3
            inputs.nixpkgs.nixosModules.notDetected
            ./_hardware-configuration.nix
          ];

          boot.loader.systemd-boot = {
            enable = true;
            configurationLimit = 5;
          };

          # Enabled by nixos-hardware. It breaks login. The pam module takes
          # over and password entry stops working.
          services.fprintd.enable = lib.mkForce false;

          hardware.keyboard.qmk = {
            enable = true;
            keychronSupport = true;
          };

          networking.hostId = "daf96cd8"; # Random. Required by the ZFS pool.

          system.stateVersion = "20.09";
        }
      ))
    ];
  };

  # Decides which package set it is built from.
  vars.system = "x86_64-linux";

  unit = platform.host.instance { name = "ava"; } [
    ava.hardware
    (theme.palette configs.palettes.vars.one-dark)

    # Get with: cat /etc/ssh/ssh_host_agenix_key.pub
    (secrets.identity.public-key "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFlUATv/+bsebVVXQG+/ZQdXCJyRrrPUmZyOGM05HPss")

    # My SSH key here, which can read and edit every secret.
    (secrets.admin "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHAMADENOb8Pe0kysfLc6BxK2VUiPMt57IOaDYa7J/M5")

    (platform.user.instance
      {
        name = "overlord";
        full-name = "Jesse Gibson";
        email = "JesseTheGibson@gmail.com";
      }
      [
        ava.account

        (map platform.user.trusted-directory [
          "~/projects/psychollama"
          "~/projects/@scratch"
          "~/projects/retreon"
          "~/projects/ambient-computer"
        ])

        profiles.workstation.unit
        profiles.nixos.unit
        profiles.nixos.desktop.unit
        profiles.home-lab.unit
      ]
    )
  ];
}
