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
      (nixos.module ({
        programs.wireshark = {
          enable = true;
          package = unstable.wireshark;
        };
      }))
    ];
  };
}
