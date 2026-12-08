# What every NixOS machine of mine runs, with or without a screen.
{
  platform,
  root,
  define,
  ...
}:

let
  inherit (platform.programs) package;
  inherit (root)
    programs
    secrets
    services
    system
    ;
in

{
  unit = define.group {
    includes = [
      # Sections 2 and 3 of the manual.
      (package "man-pages")

      # Configured system-wide, so it needs the machine.
      programs.codex.unit

      programs.ssh.unit
      programs.wireshark.unit
      secrets.unit
      services.automatic-timezoned.unit
      services.avahi.unit
      services.printing.unit
      services.zfs.unit
      system.nix-daemon.unit
      system.nix-gc.unit
      system.revision.unit
      system.zram.unit
    ];
  };
}
