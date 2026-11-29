{
  nixpkgs,
  units,
  define,
  ...
}:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    uses.pkgs = nixpkgs.set;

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
