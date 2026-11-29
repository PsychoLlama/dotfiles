# Overview

Nix configs for my workstations. Includes many custom features.

## Structure

- `flake.nix`: Inputs. Evaluates the trees and returns what they offer.
- `pkgs/`: Custom package derivations. Overlayed as `pkgs.custom`.
  - `overlays.nix`: Every overlay the package set is built with.
  - `*.nvim/`: Custom neovim plugins.
- `nixpkgs/`: Rhizome units that build a package set. Passed to `units/` as `nixpkgs`.
- `flake/`: Rhizome units that collect flake outputs. Passed to `units/` as `flake`.
- `units/`: Everything else, composed with `rhizome` (typed facts and collections shared between units). Loaded as `units.<path>`.
  - `platform/`: The `host` and `user` scopes and instances, and the facts and collections every unit shares.
  - `programs/`, `services/`, `system/`, `agents/`: One unit per concern.
  - `neovim/`: Neovim, assembled from collections. An unopinionated nixvim alternative.
    - `runtime/`: Lua `core` library. Reads what the build generates.
  - `profiles/`: Groups of units. Hold no opinions themselves.
  - `hosts/`: One tree per machine. Becomes `nixosConfigurations.<name>`.
  - `outputs/`: What the flake offers besides machines: packages, dev shell, templates.
- `templates/`: Scaffolds other projects as `dotfiles#<tpl>`.

## Downstream

- Only me. Breaking changes are expected.
- Private workstations. Nothing else consumes this flake.

## Conventions

- Use code comments to say the bare minimum. No historical decisions. Short facts or no comment at all.

## Editing Configs

- All programs are declaratively managed.
- Default to editing Nix, not source files (e.g. `~/.claude/settings.json`).
