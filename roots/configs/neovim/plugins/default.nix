# Every plugin. One with settings of its own gets a directory beside this.
{
  lib,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) neovim;
  inherit (root.neovim) plugins;
  inherit (plugins.lib) plugin;
in

{
  # A plugin that needs no more than a name and its config.
  lib.plugin = name: config: neovim.plugin { inherit name config; };

  main = define.component {
    uses = {
      inherit (platform.pkgs) unstable vim-plugins;
    };

    provides =
      { unstable, vim-plugins }:
      [
        (plugin "deja-view-nvim" null)
        (plugin "dotfiles-nvim" null)
        (plugin "fzf-vim" null)
        (plugin "git-nvim" null)
        (plugin "gutenberg-nvim" ./gutenberg.lua)

        # Defer gitsigns until a buffer is read (~18ms saved)
        (neovim.plugin {
          name = "gitsigns-nvim";
          config = ./gitsigns.lua;
          defer.event = "BufReadPre";
        })

        # Defer the markdown preview until markdown files are opened. It runs a
        # Node.js server to render the preview.
        (neovim.plugin {
          name = "markdown-preview-nvim";
          config = ./markdown-preview.lua;
          defer.ft = "markdown";
          nodejs = true;
        })

        (plugin "navitron-nvim" ./navitron.lua)

        # Configured through `opts`; its config forwards them to
        # `require('note').setup`.
        (neovim.plugin {
          name = "note-nvim";
          config = ./note.lua;
          opts.path = "~/attic/slip-box";
        })

        (plugin "nvim-autopairs" ./autopairs.lua)

        # Bundle every grammar. `withAllGrammars` keeps the `nvim-treesitter`
        # pname, so this stays a single manifest entry rather than shadowing a
        # grammar-less copy installed separately.
        (neovim.plugin {
          name = "nvim-treesitter";
          package = vim-plugins.nvim-treesitter.withAllGrammars;
        })

        (plugin "nvim-treesitter-textobjects" ./nvim-treesitter-textobjects.lua)

        (plugin "onedarkpro-nvim" ./onedarkpro.lua)
        (plugin "picker-nvim" ./picker.lua)

        (neovim.plugin {
          name = "project-nvim";
          config = ./project.lua;
          opts.root = "~/projects";
        })

        (plugin "statusline-nvim" ./statusline.lua)

        # Defer treesj until its keymap is used (~13ms saved)
        (neovim.plugin {
          name = "treesj";
          config = ./treesj.lua;
          defer.keys = "<leader>j";
        })

        (plugin "vim-endwise" null)
        (plugin "vim-fugitive" null)
        (plugin "vim-repeat" null)
        (plugin "vim-surround" null)

        (neovim.plugin {
          name = "zoxide-nvim";
          config = ./zoxide-nvim.lua;
          opts.exe = lib.getExe unstable.zoxide;
        })
      ];
  };

  unit = define.group {
    includes = [
      self.main
      plugins.alternaut.unit
      plugins.conform.unit
      plugins.nvim-lint.unit
      plugins.snacks.unit
    ];
  };
}
