# The wallpaper.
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
        systemd.user.services.swaybg = {
          Install.WantedBy = [ "sway-session.target" ];

          Unit = {
            Description = "Sway wallpaper and background service";
            PartOf = [ "sway-session.target" ];
            Documentation = "man:swaybg(1)";
          };

          Service = {
            Type = "simple";

            # The image is relative to `$HOME`.
            ExecStart = "${unstable.swaybg}/bin/swaybg --image attic/images/wallpapers/current --mode fill --output *";
          };
        };
      }))
    ];
  };
}
