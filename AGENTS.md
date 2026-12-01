# Overview

Nix configs for my workstations. Includes many custom features.

## Structure

- `flake.nix`: Inputs. Evaluates the trees and returns what they offer.
- `pkgs/`: Custom package derivations. Read as `platform.pkgs.custom`.
  - `overlays.nix`: Patches to upstream packages. The only overlays.
  - `vim-plugins.nix`, `*.nvim/`: Custom neovim plugins. Read as `platform.pkgs.vim-plugins`.
- `roots/`: Config composed with `rhizome` (typed facts and collections shared between components). One `rhizome.load` root per directory, exported as `rhizome.roots.<name>`. A file reaches its own root as `root.<path>` and the earlier ones by name.
  - `platform/`: What makes configuration possible. Scopes, facts, collections and the components that render them. Holds no values I chose.
    - `host`, `user`, `nixos`, `home-manager`: The scopes, their instances and the module classes.
    - `pkgs`: The stable and unstable package sets, my packages and the vim plugins.
    - `programs/`: A program other components configure. `lib` installs the rest.
    - `agents/`: What every agent is told, and the skill renderer.
    - `neovim/`: Neovim, assembled from collections. An unopinionated nixvim alternative.
      - `runtime/`: Lua `core` library. Reads what the build generates.
  - `configs/`: My configuration, stated against the platform. Defines no facts or collections.
    - `programs/`, `services/`, `system/`, `agents/`, `neovim/`: One module per concern.
    - `profiles/`: Groups of components. Hold no opinions themselves.
  - `hosts/`: One tree per machine. Becomes `nixosConfigurations.<name>`.
  - `flake/`: What the flake offers besides machines.
    - `per-system/`: Packages, dev shell, graph.
    - `templates/`: Scaffolds other projects as `dotfiles#<tpl>`, one `_<tpl>/` each.
- `nixpkgs` and `flake`, as module arguments, are the roots rhizome ships (`inputs.rhizome.roots`).

## Downstream

- Only me. Breaking changes are expected.
- Private workstations. Nothing else consumes this flake.

## Conventions

- Use code comments to say the bare minimum. No historical decisions. Short facts or no comment at all.

## Editing Configs

- All programs are declaratively managed.
- Default to editing Nix, not source files (e.g. `~/.claude/settings.json`).
