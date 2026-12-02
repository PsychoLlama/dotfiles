{
  user,
  platform,
  define,
  ...
}:

let
  inherit (user) home-manager;
  inherit (platform.pkgs) stable unstable;
in

{
  unit = define.component {
    uses = { inherit stable unstable; };

    provides =
      { stable, unstable }:
      [
        (home-manager.module {
          home.packages = [ unstable.glow ];

          xdg.configFile."glow/glow.yml".source = (stable.formats.yaml { }).generate "glow-config" {
            local = true;
            pager = false;
          };
        })
      ];
  };
}
