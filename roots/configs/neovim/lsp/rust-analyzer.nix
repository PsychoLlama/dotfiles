{ root, define, ... }:

let
  inherit (root) neovim;
in

{
  unit = define.unit {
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
