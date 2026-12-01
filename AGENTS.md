# Overview

Nix configs for my workstations. Includes many custom features.

## Stack

- Rhizome: My nix framework.
- NixOS and Home Manager: Activated with `nh`.
- Agenix: For secrets management.
- Neovim: Assembled here, with Lua I write. Tested with `vusted`.
- Hosts: `ava`, an x86_64 laptop.

## Goals

- Preserve iteration speed. Eval/builds stay fast.
- Avoid duplicate `nixpkgs` evals. Share between hosts on one system, `follows` for inputs.
- Code is optimized for understanding and clarity, including file structure.
- Consistent: if a change would benefit the whole, then it is applied to the whole.

## Invariants

Stop and discuss if a change would break any of these invariants.

- NixOS rollbacks stay safe. No change risks permanently breaking a machine.
- No dead code or unused features left in the repo.
- No IFD.

## Structure

- `flake.nix`: Inputs. Evaluates the trees and returns what they offer.
- `pkgs/`: Packages I build. Read as `platform.pkgs.custom`.
  - `vim-plugins.nix`, `*.nvim/`: My neovim plugins. Read as `platform.pkgs.vim-plugins`.
- `roots/`: Config composed with `rhizome` (typed facts and collections shared between components). One `rhizome.load` root per directory, exported as `rhizome.roots.<name>`. A file reaches its own root as `root.<path>` and the earlier ones by name.
  - `platform/`: What makes configuration possible. Scopes, facts, collections and the components that render them. Holds no values I chose.
    - `host`, `user`, `nixos`, `home-manager`: The scopes, their instances and the module classes.
    - `pkgs`: The stable and unstable package sets, `custom` and `vim-plugins`. There are no overlays.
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

### `roots/platform`

- APIs are structured and declarative. Their meaning is clear and hard to misuse.
- Does not assume `roots/configs` as sole consumer. Another set of opinions could plausibly build on it.

## Downstream

- Only me. Breaking changes are expected.
- Private workstations. Nothing else consumes this flake.

## Style

### General

- Use code comments to say the bare minimum. No historical decisions. Short facts or no comment at all.
- `nixfmt`'s behavior wins if guidance conflicts.
- Files earn a directory when their self-contained logic spreads across 2+ files. Example: a skill and its `SKILL.md`.

### Rhizome

- Convention: `let t = types`.
- Prefer `vars.*` and `lib.*` over private `let` helpers/constants.
- Nesting that maps to an upstream option adopts its naming and structure. Example: `git.settings`.

## Editing Configs

- All programs are declaratively managed.
- Default to editing Nix, not source files (e.g. `~/.claude/settings.json`).

## Testing

- Lua only: `vusted` specs named `<name>_spec.lua`, in a `tests/` directory beside the code they test.
- Nix has no tests. A build is the check.

## Tools

- Format: `just fmt`. Always run before committing.
- Check: `just check`. Formatting, Lua lint, types and tests, then a build.
- Lua: `just lua <lint|typecheck|test>`
- Build: `just build`
- Activate: `just activate <test|switch>`. Prompts for sudo.
- Graph: `just graph`
- Packages: `just packages update[-<name>]`

### Activation

- Use `test` activations unless given approval to `switch`.
