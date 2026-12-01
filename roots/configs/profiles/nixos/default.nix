# What every NixOS machine of mine runs, with or without a screen.
{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) home-manager nixos;
  inherit (root) programs services system;
in

{
  main = define.component {
    provides = [
      (nixos.module (
        { lib, ... }:

        {
          services = {
            automatic-timezoned.enable = lib.mkDefault true;
            printing.enable = lib.mkDefault true;
          };
        }
      ))

      # The Linux man pages aren't a program, so there's no `enable` to reach
      # for. They're what makes section 2 and 3 lookups resolve.
      (home-manager.module ({ pkgs, ... }: { home.packages = [ pkgs.man-pages ]; }))
    ];
  };

  unit = define.group {
    includes = [
      self.main

      # Configured system-wide, so it needs the machine.
      programs.codex.unit

      programs.wireshark.unit
      services.agenix.unit
      services.avahi.unit
      services.podman.unit
      services.zfs.unit
      system.nix-daemon.unit
      system.observability.unit
      system.revision.unit
      system.zram.unit
    ];
  };
}
