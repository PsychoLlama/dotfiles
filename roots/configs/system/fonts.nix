{ platform, define, ... }:

let
  inherit (platform) home-manager nixos;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (nixos.module (
        { lib, pkgs, ... }:

        {
          fonts.enableDefaultPackages = lib.mkDefault true;

          fonts.packages = [
            pkgs.noto-fonts-color-emoji
          ];

          fonts.fontconfig.defaultFonts.emoji = [ "Noto Color Emoji" ];
        }
      ))

      (home-manager.module ({
        fonts.fontconfig.enable = true;

        home.packages = [
          unstable.nerd-fonts.fira-code
        ];
      }))
    ];
  };
}
