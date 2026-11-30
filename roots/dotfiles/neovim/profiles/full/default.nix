# Everything I want in the editor. Stands without a machine around it:
# `nix shell dotfiles#neovim`.
{
  nixpkgs,
  root,
  self,
  define,
  ...
}:

let
  inherit (root) neovim;
in

{
  main = define.unit {
    uses = { inherit (nixpkgs) pkgs; };

    provides = { pkgs }: [
      (neovim.package (
        if pkgs.stdenv.hostPlatform.isLinux then pkgs.unstable.custom.nvim-rs else pkgs.unstable.neovim
      ))

      (neovim.config ''
        -- Set mapleader before loading plugins so deferred keymaps expand correctly.
        vim.g.mapleader = ' '
        vim.api.nvim_set_keymap('n', '<space>', '<nop>', {})
        vim.o.shell = "${pkgs.dash}/bin/dash"
        vim.cmd.source('${./neovim.lua}')
      '')
    ];
  };

  unit = define.group {
    includes = [
      self.main
      neovim.lsp.clangd.unit
      neovim.lsp.jsonls.unit
      neovim.lsp.luals.unit
      neovim.lsp.nil.unit
      neovim.lsp.nushell.unit
      neovim.lsp.rust-analyzer.unit
      neovim.lsp.taplo.unit
      neovim.lsp.typescript.unit
      neovim.plugins.unit
    ];
  };
}
