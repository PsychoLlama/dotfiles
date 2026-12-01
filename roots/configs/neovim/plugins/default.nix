# Every plugin. One with settings of its own gets a directory beside this.
{
  nixpkgs,
  flake,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) neovim;
  inherit (root.neovim) plugins;

  plugin = name: config: neovim.plugin { inherit name config; };
in

{
  main = define.component {
    uses = {
      inherit (flake) inputs;
      inherit (nixpkgs) pkgs system;
      inherit (platform.pkgs) unstable;
    };

    provides =
      {
        inputs,
        pkgs,
        system,
        unstable,
      }:

      let
        # A plugin of mine, from its own flake.
        mine =
          name: config:
          neovim.plugin {
            inherit name config;
            package = inputs.${name}.packages.${system}.default;
          };
      in

      [
        (plugin "cmp-buffer" null)
        (plugin "cmp-cmdline" null)
        (plugin "cmp-nvim-lsp" null)
        (plugin "cmp-path" null)
        (mine "deja-view-nvim" null)
        (neovim.plugin {
          name = "dotfiles-nvim";
          package = unstable.callPackage ./_dotfiles.nvim { };
        })
        (plugin "fzf-vim" null)
        (plugin "gitlinker-nvim" ./gitlinker.lua)
        (mine "gutenberg-nvim" ./gutenberg.lua)

        # Defer gitsigns until a buffer is read (~18ms saved)
        (neovim.plugin {
          name = "gitsigns-nvim";
          config = ./gitsigns.lua;
          defer.event = "BufReadPre";
        })

        (plugin "lualine-nvim" ./lualine.lua)

        # Defer the markdown preview until markdown files are opened. It runs a
        # Node.js server to render the preview.
        (neovim.plugin {
          name = "markdown-preview-nvim";
          config = ./markdown-preview/config.lua;
          defer.ft = "markdown";
          nodejs = true;
        })

        (mine "navitron-nvim" ./navitron.lua)

        # Configured through `opts`; its config forwards them to
        # `require('note').setup`.
        (neovim.plugin {
          name = "note-nvim";
          package = unstable.callPackage ./_note.nvim { };
          config = ./note.lua;
          opts.path = "~/attic/slip-box";
        })

        (plugin "nvim-autopairs" ./autopairs.lua)
        (plugin "nvim-cmp" ./nvim-cmp.lua)

        # Bundle every grammar. `withAllGrammars` keeps the `nvim-treesitter`
        # pname, so this stays a single manifest entry rather than shadowing a
        # grammar-less copy installed separately.
        (neovim.plugin {
          name = "nvim-treesitter";
          package = unstable.vimPlugins.nvim-treesitter.withAllGrammars;
        })

        # Nixpkgs tracks frozen master branch; main branch has nvim-treesitter compat fixes
        (neovim.plugin {
          name = "nvim-treesitter-textobjects";
          config = ./nvim-treesitter-textobjects.lua;

          package = unstable.vimPlugins.nvim-treesitter-textobjects.overrideAttrs {
            doCheck = false;
            version = "0-unstable-2026-01-02";
            src = pkgs.fetchFromGitHub {
              owner = "nvim-treesitter";
              repo = "nvim-treesitter-textobjects";
              rev = "28a3494c075ef0f353314f627546537e43c09592";
              hash = "sha256-5VeIAW09my+4fqXbzVG7RnLXrjpXAk/g2vd7RbhNws8=";
            };
          };
        })

        (plugin "onedarkpro-nvim" ./onedarkpro.lua)
        (mine "teleport-vim" ./teleport.lua)
        (plugin "telescope-fzf-native-nvim" ./telescope-fzf-native.lua)
        (plugin "telescope-nvim" ./telescope.lua)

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
