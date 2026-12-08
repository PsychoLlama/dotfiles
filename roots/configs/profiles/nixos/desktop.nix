# A graphical session on a NixOS machine: sway and what surrounds it.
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
      (map package [
        "acpi"
        "brightnessctl"
        "grim"
        "pamixer"
        "parted"
        "playerctl"
        "signal-desktop"
        "slurp"
        "wireplumber"
        "wl-clipboard"
      ])

      programs.bemoji.unit
      programs.chromium.unit
      platform.programs.dictation.unit
      programs.firefox.unit
      programs.fuzzel.unit
      programs.speak.unit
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
