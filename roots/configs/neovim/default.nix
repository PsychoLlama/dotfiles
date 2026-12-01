# Everything I want in the editor.
{
  nixpkgs,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) agents home-manager neovim;
  inherit (root.neovim) lsp plugins;
  inherit (platform.programs) git;
in

{
  main = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (platform.pkgs) unstable;
    };

    provides =
      {
        pkgs,
        unstable,
      }:
      [
        (neovim.package (
          if pkgs.stdenv.hostPlatform.isLinux then
            (unstable.wrapNeovim (unstable.callPackage ./_nvim-rs { }) { })
          else
            unstable.neovim
        ))

        (neovim.config ''
          -- Set mapleader before loading plugins so deferred keymaps expand correctly.
          vim.g.mapleader = ' '
          vim.api.nvim_set_keymap('n', '<space>', '<nop>', {})
          vim.o.shell = "${pkgs.dash}/bin/dash"
        '')

        (neovim.config ./neovim.lua)
      ];
  };

  # Makes it the editor everything else opens.
  session = define.component {
    uses.neovim = neovim.product;

    provides =
      { neovim }:
      [
        (home-manager.module {
          home.sessionVariables = {
            EDITOR = "${neovim}/bin/nvim";
            MANPAGER = "${neovim}/bin/nvim -c 'Man!'";
          };
        })

        (git.ignore ".vimrc.lua")

        (agents.rule { neovim-development = ./rules/neovim-development.md; })
        (agents.rule { neovim-local-vimrc = ./rules/neovim-local-vimrc.md; })
      ];
  };

  # What goes in the editor. Stands with nobody around it:
  # `nix shell dotfiles#neovim`.
  editor = define.group {
    includes = [
      self.main
      lsp.clangd.unit
      lsp.jsonls.unit
      lsp.luals.unit
      lsp.nil.unit
      lsp.nushell.unit
      lsp.rust-analyzer.unit
      lsp.taplo.unit
      lsp.typescript.unit
      plugins.unit
    ];
  };

  unit = neovim.installed { } [
    self.editor
    self.session
  ];
}
