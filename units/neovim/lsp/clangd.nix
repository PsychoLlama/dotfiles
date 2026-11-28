{ units, define, ... }:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    provides = [
      (neovim.server {
        name = "clangd";
        cmd = pkgs: [ "${pkgs.unstable.clang-tools}/bin/clangd" ];
        root_markers = [ "compile_commands.json" ];
        filetypes = [
          "c"
          "cpp"
          "objc"
          "objcpp"
        ];
      })
    ];
  };
}
