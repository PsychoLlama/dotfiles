{ platform, define, ... }:

let
  inherit (platform) neovim;
in

{
  unit = define.component {
    provides = [
      (neovim.server {
        name = "rust-analyzer";
        cmd = [ "rust-analyzer" ];
        filetypes = [ "rust" ];
        root_markers = [
          "Cargo.lock"
          "Cargo.toml"
        ];
      })
    ];
  };
}
