# A graphical session on a NixOS machine: sway and what surrounds it.
{
  platform,
  root,
  self,
  define,
  ...
}:

let
  desktop = self;
  inherit (platform.programs) package;
  inherit (root) programs services system;
  inherit (platform) home-manager;
in

{
  main = define.component {
    provides = [
      (home-manager.module ({ pkgs, ... }: { home.packages = [ pkgs.signal-desktop ]; }))
    ];
  };

  unit = define.group {
    includes = [
      desktop.main

      (map package [
        "acpi"
        "brightnessctl"
        "grim"
        "pamixer"
        "parted"
        "playerctl"
        "slurp"
        "wireplumber"
        "wl-clipboard"
      ])

      programs.bemoji.unit
      programs.chromium.unit
      programs.dictation.unit
      programs.firefox.unit
      programs.fuzzel.unit
      programs.spotify.unit
      programs.sway.unit
      programs.swaylock.unit
      programs.waybar.unit
      services.dunst.unit
      services.gammastep.unit
      services.greetd.unit
      services.network-manager.unit
      services.pipewire.unit
      services.swaybg.unit
      services.swayidle.unit
      system.fonts.unit
      system.gtk.unit
      system.sound-theme.unit
    ];
  };
}
