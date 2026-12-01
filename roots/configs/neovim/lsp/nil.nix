{
  nixpkgs,
  platform,
  define,
  ...
}:

let
  inherit (platform) neovim;
in

{
  unit = define.component {
    uses = { inherit (nixpkgs) pkgs; };

    provides = { pkgs }: [
      (neovim.server {
        name = "nil";
        cmd = [ "${pkgs.unstable.nil}/bin/nil" ];
        filetypes = [ "nix" ];
        root_markers = [ "flake.nix" ];
        settings.nil.nix.flake.autoArchive = true;
      })
    ];
  };
}
