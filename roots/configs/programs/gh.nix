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
      (home-manager.module (
        {
          config,
          lib,
          ...
        }:

        {
          programs.gh = {
            enable = lib.mkDefault true;
            package = unstable.gh;

            settings = {
              git_protocol = "ssh";
            };
          };
        }
      ))
    ];
  };
}
