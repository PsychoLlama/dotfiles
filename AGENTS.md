# Overview

Nix configs for my workstations. Includes many custom features.

## Structure

- `flake.nix`: Inputs. Evaluates the trees and returns what they offer.
- `pkgs/`: Custom package derivations. Overlayed as `pkgs.custom`.
  - `overlays.nix`: Every overlay the package set is built with.
  - `*.nvim/`: Custom neovim plugins.
- `roots/`: Config composed with `rhizome` (typed facts and collections shared between units). One `rhizome.load` root per directory, exported as `rhizome.roots.<name>`.
  - `dotfiles/`: Machines and what runs on them. Its files reach each other as `units.<path>`.
    - `platform/`: The `host` and `user` scopes and instances, and the facts and collections every unit shares.
    - `programs/`, `services/`, `system/`, `agents/`: One unit per concern.
    - `neovim/`: Neovim, assembled from collections. An unopinionated nixvim alternative.
      - `runtime/`: Lua `core` library. Reads what the build generates.
    - `profiles/`: Groups of units. Hold no opinions themselves.
    - `hosts/`: One tree per machine. Becomes `nixosConfigurations.<name>`.
  - `flake/`: What the flake offers besides machines. Reaches the other root as `dotfiles`.
    - `per-system/`: Packages, dev shell, graph.
    - `templates/`: Scaffolds other projects as `dotfiles#<tpl>`, one `_<tpl>/` each.
- `nixpkgs` and `flake`, as unit file arguments, are the roots rhizome ships (`inputs.rhizome.roots`).

## Downstream

- Only me. Breaking changes are expected.
- Private workstations. Nothing else consumes this flake.

## Conventions

- Use code comments to say the bare minimum. No historical decisions. Short facts or no comment at all.

## Editing Configs

- All programs are declaratively managed.
- Default to editing Nix, not source files (e.g. `~/.claude/settings.json`).
