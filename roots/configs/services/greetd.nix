{
  host,
  platform,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (nixos.module (
        {
          config,
          lib,
          ...
        }:

        {
          services.greetd = {
            enable = true;
            settings.default_session = {
              user = "greeter";
              command = "${lib.makeBinPath [ unstable.tuigreet ]}/tuigreet --asterisks -trc sway";
            };
          };

          # Avoids interleaving with systemd output.
          systemd.services.greetd.serviceConfig.Type = "idle";
        }
      ))
    ];
  };
}
