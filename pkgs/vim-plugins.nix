# `vimPlugins`, with my own added.
inputs: pkgs:

let
  inherit (inputs.nixpkgs) lib;

  overlay = lib.composeManyExtensions [
    inputs.alternaut-nvim.overlays.default
    inputs.deja-view-nvim.overlays.default
    inputs.gutenberg-nvim.overlays.default
    inputs.navitron-nvim.overlays.default
    inputs.teleport-vim.overlays.default

    (final: prev: {
      vimPlugins = prev.vimPlugins.extend (
        _: _: {
          dotfiles-nvim = final.callPackage ./dotfiles.nvim { };
          note-nvim = final.callPackage ./note.nvim { };
        }
      );
    })
  ];
in

(overlay pkgs pkgs).vimPlugins
