{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) home-manager;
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
      (home-manager.lib.package "acpi")
      root.programs.bemoji.unit
      (home-manager.lib.package "brightnessctl")
      root.programs.chromium.unit
      root.programs.firefox.unit
      root.programs.fuzzel.unit
      (home-manager.lib.package "grim")
      (home-manager.lib.package "pamixer")
      (home-manager.lib.package "parted")
      (home-manager.lib.package "playerctl")
      (home-manager.lib.package "slurp")
      root.programs.sway.unit
      root.programs.swaylock.unit
      root.programs.waybar.unit
      (home-manager.lib.package "wireplumber")
      (home-manager.lib.package "wl-clipboard")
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
