{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) home-manager programs;
in

{
  main = define.unit {
    provides = [

      (home-manager.module ({ pkgs, ... }: { home.packages = [ pkgs.signal-desktop ]; }))
    ];
  };

  unit = define.group {
    includes = [
      self.main
      (programs.lib.package "acpi")
      root.programs.bemoji.unit
      (programs.lib.package "brightnessctl")
      root.programs.chromium.unit
      root.programs.firefox.unit
      root.programs.fuzzel.unit
      (programs.lib.package "grim")
      (programs.lib.package "pamixer")
      (programs.lib.package "parted")
      (programs.lib.package "playerctl")
      (programs.lib.package "slurp")
      root.programs.sway.unit
      root.programs.swaylock.unit
      root.programs.waybar.unit
      (programs.lib.package "wireplumber")
      (programs.lib.package "wl-clipboard")
      root.services.dunst.unit
      root.services.gammastep.unit
      root.services.network-manager.unit
      root.services.swaybg.unit
      root.services.swayidle.unit
      root.system.fonts.unit
      root.system.gtk.unit
      root.system.sound-theme.unit
    ];
  };
}
