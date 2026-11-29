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
        name = "clangd";
        cmd = [ "${pkgs.unstable.clang-tools}/bin/clangd" ];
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
