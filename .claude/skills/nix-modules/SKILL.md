---
name: nix-modules
description: Use when reading or writing Nix config in this repo — units, profiles, hosts, facts and collections. Covers this repo's facts and collections, layout and house conventions. For rhizome itself, load the `rhizome` skill.
---

- Config is composed with rhizome. The `rhizome` skill documents the library; this one covers only what is specific to this repo.
- `flake.nix` loads each directory of `roots/` as its own `rhizome.load` root. Paths below are under `roots/dotfiles/` unless they name another root. Every file takes `{ lib, inputs, nixpkgs, flake, units, self, define, ... }` and returns an attrset.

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
- `nixpkgs` is its own load root (`roots/nixpkgs/`), passed to every unit file as `nixpkgs`. Its scope is whatever owns one package set.
- `nixpkgs.set` is `pkgs`, built once per `nixpkgs.instance { source; system; }`. A unit that needs a package reads it: `uses.pkgs = nixpkgs.set`.
- `nixpkgs.overlays` and `nixpkgs.config.unfree-packages` shape the set, named after the arguments of `import <nixpkgs> { }`. A unit that states one cannot read `nixpkgs.set`: that is a loop.
- `flake` is its own load root (`roots/flake/`). `flake.per-system.package { name = drv; }` and `flake.per-system.dev-shell { … }` are stated once for each system; `flake.template { … }`, `flake.overlay { … }`, `flake.nixos-configuration { … }` and `flake.root { … }` (`rhizome.roots`) are not. `flake.output { … }` is anything else a flake returns.
- `flake.inputs` is the flake's inputs as a fact. Unit files also still take `inputs` as an argument.
- `outputs/` states them. `flake.nix` evaluates one tree, a `flake.per-system.instance` per system, and returns `collect flake.output`.
- `outputs.graph` draws that tree's routes as the `graph` package.
- `claude-code.plugin` may be a function of the Home Manager module's arguments.
- What another unit needs that is not a fact or collection is a function in `lib` or a constant in `values`: `swayidle.lib.disabled-flag`, `sound-theme.lib.player`, `theme.values.palettes`.

## Editor (`neovim/`)

- `neovim.plugin`, `neovim.server`, `neovim.config`, `neovim.tool`, `neovim.package`. Emitting a plugin installs it.
- `neovim.main` builds Neovim from what was collected and states it as `neovim.product`. `neovim.install` installs it for a user. `neovim.unit` is both.
- `outputs.neovim` builds it inside `user.detached`, with no machine around it, and offers it as a flake package.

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
