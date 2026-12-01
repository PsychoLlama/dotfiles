# What every NixOS machine of mine runs, with or without a screen.
{
  platform,
  root,
  define,
  ...
}:

let
  inherit (platform.programs) package;
  inherit (root) programs services system;
in

{
  unit = define.group {
    includes = [
      # Sections 2 and 3 of the manual.
      (package "man-pages")

      # Configured system-wide, so it needs the machine.
      programs.codex.unit

      programs.wireshark.unit
      services.agenix.unit
      services.automatic-timezoned.unit
      services.avahi.unit
      services.podman.unit
      services.printing.unit
      services.zfs.unit
      system.nix-daemon.unit
      system.observability.unit
      system.revision.unit
      system.zram.unit
    ];
  };
}
