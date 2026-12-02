{
  user,
  platform,
  nixpkgs,
  self,
  define,
  ...
}:

let
  sound-theme = self;
  inherit (user) home-manager;
in

{
  /**
    Plays a sound from the theme by name: `play-sound message-new-instant`.
  */
  player = define.derived {
    scope = nixpkgs.scope;
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (platform.pkgs) unstable;
    };

    value =
      { pkgs, unstable }:
      pkgs.writeShellApplication {
        name = "play-sound";
        runtimeInputs = [
          pkgs.pipewire
          pkgs.procps
        ];

        text = ''
          pkill -x pw-play || true
          pw-play "${unstable.kdePackages.ocean-sound-theme}/share/sounds/ocean/stereo/$1.oga"
        '';
      };
  };

  unit = define.component {
    uses = { inherit (sound-theme) player; };

    provides =
      { player }:
      [
        (home-manager.module {
          home.packages = [ player ];

          dconf.settings."org/gnome/desktop/sound" = {
            theme-name = "ocean";
            event-sounds = true;
          };
        })
      ];
  };
}
