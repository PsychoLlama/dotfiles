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
        name = "taplo";
        cmd = [
          "${pkgs.unstable.taplo}/bin/taplo"
          "lsp"
          "stdio"
        ];
        filetypes = [ "toml" ];
        root_markers = [
          ".taplo.toml"
          "taplo.toml"
          ".git/"
        ];
      })
    ];
  };
}
