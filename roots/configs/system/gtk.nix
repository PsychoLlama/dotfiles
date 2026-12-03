{
  user,
  platform,
  define,
  ...
}:

let
  inherit (user) home-manager;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (home-manager.module ({
        gtk = {
          enable = true;
          colorScheme = "dark";
        };

        home.pointerCursor = {
          enable = true;
          name = "Adwaita";
          package = unstable.adwaita-icon-theme;
          size = 24;
          gtk.enable = true;
        };

        dconf.settings."org/gnome/desktop/interface".color-scheme = "prefer-dark";
      }))
    ];
  };
}
