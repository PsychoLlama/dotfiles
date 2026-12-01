{
  platform,
  define,
  ...
}:

let
  inherit (platform) neovim;
in

{
  unit = define.component {
    uses = {
      inherit (platform.pkgs) unstable;
    };

    provides = { unstable }: [
      (neovim.server {
        name = "nil";
        cmd = [ "${unstable.nil}/bin/nil" ];
        filetypes = [ "nix" ];
        root_markers = [ "flake.nix" ];
        settings.nil.nix.flake.autoArchive = true;
      })
    ];
  };
}
