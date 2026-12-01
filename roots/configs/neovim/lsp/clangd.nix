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
        name = "clangd";
        cmd = [ "${unstable.clang-tools}/bin/clangd" ];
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
