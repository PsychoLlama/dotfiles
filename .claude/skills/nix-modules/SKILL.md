---
name: nix-modules
description: Use when reading or writing Nix config in this repo — units, profiles, hosts, facts and collections. Covers this repo's facts and collections, layout and house conventions. For rhizome itself, load the `rhizome` skill.
---

- Config is composed with rhizome. The `rhizome` skill documents the library; this one covers only what is specific to this repo.
- `flake.nix` loads each directory of `roots/` as its own `rhizome.load` root: `dotfiles` and `flake`. Paths below are under `roots/dotfiles/` unless they name the other.
- Every file takes `{ lib, nixpkgs, flake, root, self, define, ... }` and returns an attrset. `root` is the file's own root. `dotfiles` files also take `inputs`; `flake` files take `dotfiles`.
- `nixpkgs` and `flake` as arguments are the roots rhizome ships. The `rhizome` skill documents them under `reference/roots.md`.

## House conventions

- `unit` is what a consumer includes: one unit, or a group.
- Typed input is named `input`, and its type goes in `type`.
- One value is a fact (`define.fact`, optionally with a `default`). Any number of values is a collection (`define.collection`, read as a list unless it has a `combine`). `allow-unread = true` lets either go unread.
- A unit that is a group names its own unit `main`.
- A file reaches its own definitions through `self`, never `rec`.
- No NixOS or Home Manager `options`. A unit's settings are its input, a fact or a collection.

## Facts

- `nixos.module`, `home-manager.module`: a module for that class. Units write to them; the host and user instances hand them over.
- `home-manager.lib.program "name"` installs through a Home Manager module that exists upstream. `home-manager.lib.package "name"` installs a bare package. Both from `pkgs.unstable`.
- `user.identity`, `theme.palette`, `agents.memory`: facts. `user.trusted-directory`: a collection. There is no `host` module argument.
- `nushell.abbreviation`: shell abbreviations, from any unit.
- `agents.skill`: a skill for every agent. `claude-code.settings` and `claude-code.plugin`: Claude Code only.
- `nixpkgs.set` is `pkgs`. A unit that needs a package reads it: `uses.pkgs = nixpkgs.set`.
- `system.package-set` shapes the set: it applies every `flake.overlay` and the unfree names to one set.
- `flake.inputs` is the flake's inputs as a fact. `dotfiles` files also still take `inputs` as an argument.
- `roots/flake/` states what the flake offers besides machines: `overlays`, `templates` (one scaffold per `templates/_<name>/`, which the loader skips), and under `per-system/` the packages, dev shell, graph and standalone editor.
- `flake.nix` evaluates one tree, a `flake.per-system.instance` per system, and returns `collect flake.output`.
- `claude-code.plugin` may be a function of the Home Manager module's arguments.
- What another unit needs that is not a fact or collection is a function in `lib` or a constant in `values`: `swayidle.lib.disabled-flag`, `sound-theme.lib.player`, `theme.values.palettes`.

## Editor (`neovim/`)

- `neovim.plugin`, `neovim.server`, `neovim.config`, `neovim.tool`, `neovim.package`. Emitting a plugin installs it.
- `neovim.main` builds Neovim from what was collected and states it as `neovim.product`. `neovim.install` installs it for a user. `neovim.unit` is both.
- `roots/flake/per-system/neovim.nix` builds it inside `user.detached`, with no machine around it, and offers it as a flake package.

## Profiles

- A profile is a group of units.
- Profiles do not define new features: only groupings.
- Hosts prefer profiles over specific units.
- `profiles/substrate` is the baseline every host needs: nix daemon, secrets.

## Hosts

- `hosts/<name>/default.nix` exports its `unit`, a `host.instance` holding a `user.instance`, and `values.system`.
- `flake.nix` builds one `flake.per-system.instance` per system (a `nixpkgs.instance` that also offers the per-system outputs) and puts each host in the one for its system. Hosts on one system share a package set.
- `system.package-set` states the overlays and unfree names. It sits beside the hosts, never inside one.
- The host writes the facts: identity, trusted directories, palette.
- Every host becomes `nixosConfigurations.<name>`.

## Nix conventions

- Prefer upstream `home-manager`/`nixos` options, set from a unit. Prefer `home-manager` over per-OS modules; it's the most cross-platform option.
- Prefer `config.programs.<name>.package` over `pkgs.<name>` for programs Home Manager manages, to avoid stable/unstable copies in closures.
- Resolve executables with `lib.getExe` or `lib.getExe'`. Bind at top of file.
- `git add --intent-to-add` new files so Nix can discover them.
- After moving config, compare the system derivation with `nix-diff`. A port should change ordering at most.
