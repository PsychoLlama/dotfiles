# `vimPlugins`, with my own added. Each is built against the set given.
{ pkgs, inputs }:

let
  # A plugin with a flake of its own.
  external =
    input:
    pkgs.callPackage "${input}/package.nix" {
      version = input.shortRev or "latest";
    };
in

pkgs.vimPlugins
// {
  alternaut-nvim = external inputs.alternaut-nvim;
  deja-view-nvim = external inputs.deja-view-nvim;
  dotfiles-nvim = pkgs.callPackage ./dotfiles.nvim { };
  git-nvim = pkgs.callPackage ./git.nvim { };
  gutenberg-nvim = external inputs.gutenberg-nvim;
  mdr-nvim = pkgs.callPackage ./mdr.nvim { };
  navitron-nvim = external inputs.navitron-nvim;
  note-nvim = pkgs.callPackage ./note.nvim { };
  picker-nvim = pkgs.callPackage ./picker.nvim { };
  project-nvim = pkgs.callPackage ./project.nvim { };
  statusline-nvim = pkgs.callPackage ./statusline.nvim { };
  surround-nvim = pkgs.callPackage ./surround.nvim { };
  zoxide-nvim = pkgs.callPackage ./zoxide.nvim { };
}
