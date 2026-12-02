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
        home.packages = [
          unstable.bemoji

          # bemoji uses wtype to type the selected emoji into the focused window.
          unstable.wtype
        ];

        home.sessionVariables.BEMOJI_PICKER_CMD = "fuzzel -d";
      }))
    ];
  };
}
