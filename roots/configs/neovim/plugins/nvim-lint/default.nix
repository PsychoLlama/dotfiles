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
      (neovim.plugin {
        name = "nvim-lint";
        config = ./config.lua;
        opts = {
          linters = {
            eslint_d.cmd = "${unstable.eslint_d}/bin/eslint_d";
            shellcheck.cmd = "${unstable.shellcheck}/bin/shellcheck";

            # Built-in vint config does not support stdin.
            vint = {
              cmd = "${unstable.vim-vint}/bin/vint";
              stdin = true;
              args = [
                "--enable-neovim"
                "--style-problem"
                "--json"
                "-"
              ];
            };

            # Assumes this is installed in the local dev shell.
            luacheck.cmd = "luacheck";
          };

          linters_by_ft = rec {
            sh = bash;
            bash = [ "shellcheck" ];
            vim = [ "vint" ];
            lua = [ "luacheck" ];
            rust = [ "clippy" ];

            javascript = typescript;
            javascriptreact = typescript;
            typescriptreact = typescript;
            typescript = [ "eslint_d" ];
          };
        };
      })
    ];
  };
}
