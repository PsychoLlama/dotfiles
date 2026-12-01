---
name: nix-modules
description: Use when reading or writing Nix config in this repo — modules, profiles, hosts, facts and collections. Covers this repo's facts and collections, layout and house conventions. For rhizome itself, load the `rhizome` skill.
---

- Config is composed with rhizome. The `rhizome` skill documents the library; this one covers only what is specific to this repo.
- `flake.nix` loads each directory of `roots/` as its own `rhizome.load` root, in order: `platform`, `configs`, `hosts`, `flake`.
- Every module takes `{ lib, nixpkgs, flake, root, self, define, ... }` and returns an attrset. `root` is the module's own root. Earlier roots arrive by name: `configs` files take `platform`; `hosts` and `flake` files take `platform` and `configs`.
- `nixpkgs` and `flake` as arguments are the roots rhizome ships. The `rhizome` skill documents them under `reference/roots.md`.

## Platform and configs

- `platform` defines scopes, facts, collections, types and the components that render them. It holds no values I chose. Including a platform component alone gives a stock program.
- `configs` states things into the platform and carries assets: scripts, config files, skills. It defines no facts, collections or scopes. Needing one means the platform is missing a capability. A derived value is fine: it reads the platform and states nothing.
- `hosts` instantiate the scopes, state the facts, include profiles, and hold what only that machine wants.
- Paths mirror: `configs.programs.git` configures `platform.programs.git`.
- A config `unit` is a group of the platform `unit`, its own `main`, and any config it cannot work without. Including it is enough.
- A program gets a platform module when other components configure it or it needs rendering. One that only needs installing is `programs.enable "name"`, and its settings are a Home Manager module in `configs`.
- Raw `home-manager.module` and `nixos.module` are fine in `configs` for a program's own options. Writing another program's options from one is the sign a collection is missing.

## House conventions

- `unit` is what a consumer includes: one component, or a group.
- Typed input is named `input`, and its type goes in `type`.
- One value is a fact (`define.fact`, optionally with a `default`). Any number of values is a collection (`define.collection`, read as a list unless it has a `combine`). `allow-unread = true` lets either go unread.
- A collection takes one value per statement. State it again for the next: `(git.ignore ".direnv")` then `(git.ignore ".envrc")`. What is keyed by name takes one attrset and merges in `combine`.
- Text is given inline or as a file, typed `platform.text.vars.type`. The reader decides what a file means; callers never `readFile`.
- A component that needs a package reads a set: `uses = { inherit (platform.pkgs) stable unstable; }`. There is no `pkgs.unstable`. Statements then hold packages directly and need not be functions of module arguments.
- A component that is a group names its own component `main`.
- A module reaches its own definitions through `self`, never `rec`, aliased to the name others see: `let git = self;`. It keeps plain `self` when that name is already bound, as in a config module that binds the platform module it configures.
- Bind what a file uses with `let inherit`: `(git.ignore …)`, not `(platform.programs.git.ignore …)`.
- Nest definitions when it says what they are: `nushell.hooks.pre-prompt`. A file is flat, so nesting is a directory.
- No NixOS or Home Manager `options`. A component's settings are its input, a fact or a collection.
- What another component needs that is not a fact or collection is a function in `lib` or a constant in `vars`: `swayidle.lib.disabled-flag`, `palettes.vars.one-dark`.
- What it needs that is computed from facts, the package set included, is `define.derived`: `sound-theme.player`, `agents.rendered`, `neovim.product`. Never a `lib` function handed `pkgs`.

## Platform

- `nixos.module`, `home-manager.module`: a module for that class. Components write to them; the host and user instances hand them over. A NixOS module stated where no NixOS host reads it fails as unread, on purpose.
- `programs.enable "name"` installs through a Home Manager module that exists upstream. `programs.package "name"` installs a bare package. Both are components that read `pkgs.unstable`, so they go in `includes`, never `provides`. `programs.lib.merge` merges settings stated in parts.
- `user.lib.optional { type = …; }`: the fields of a fact or collection in the user's scope that may go unread. Hand it to `define.fact` or `define.collection`.
- `user.identity`, `theme.palette`: facts. `user.trusted-directory`: a collection. There is no `host` module argument.
- `programs.git`: `ignore`, `settings`.
- `programs.nushell`: `abbreviation`, `config`, `env`, `library`, `hooks.pre-prompt`.
- `agents`: `context` (a section of memory), `rule` and `command` (by name), `skill`. For every agent. `agents.rendered "claude"` is the skills rendered for one.
- `programs.claude`: `settings`, `hook`, `keybinding`, `plugin`. `plugin` may be a function of the Home Manager module's arguments. `programs.codex`: `settings`, `hook`. A hook is the same record for both, `agents.vars.hook`.
- `secrets.unit` imports agenix. A component declares a secret through `age.secrets` in its own module.
- `pkgs.stable` is `nixpkgs.pkgs`. `pkgs.unstable` is `nixpkgs-unstable` imported with `nixpkgs.options`, so it matches the stable set. Both derived, one per package set.
- `pkgs.custom` is what `pkgs/` builds, against the unstable set: `custom.claude-code-bin`. Package building stays in `pkgs/`, never beside a module.
- No overlays. A patch is an `overrideAttrs` where the package is used.
- `pkgs.vim-plugins` is the unstable `vimPlugins` plus mine, each built with `callPackage` against that one set. Never a plugin flake's `packages`: that evaluates a nixpkgs of its own.
- `package-set.unit` states what every set allows. It sits beside the hosts, never inside one.
- `nixpkgs.config.allow-unfree-packages` is stated by the component that installs the package.
- `flake.inputs` is the flake's inputs as a fact: the flake that built the machine. `inputs` as a file argument is this flake's, fixed at load.

## Editor (`neovim/`)

- `platform.neovim.scope` is one editor. `plugin`, `server`, `config`, `tool`, `package` and `trusted-directory` are scoped to it. Emitting a plugin installs it.
- `neovim.instance { } [ … ]` holds one editor. `neovim.product` is derived from what its members state. It needs no user or machine.
- `neovim.installed { } [ … ]` also installs it for the user it sits in and trusts what the user trusts.
- `configs.neovim.editor` is what goes in it: servers, plugins, my init. `configs.neovim.unit` is `installed` holding that and the session variables.
- `roots/flake/per-system/neovim.nix` puts `editor` in a bare `neovim.instance` and offers the product as a flake package.

## Profiles (`configs/profiles/`)

- A profile is a group of components. It defines no features, only groupings.
- Cut by which machines can take one: `workstation` (Home Manager only), `nixos`, `nixos.desktop`, `home-lab`.
- Hosts prefer profiles over specific modules. There is no `full`; a host lists what it takes.

## Hosts

- `hosts/<name>/default.nix` exports its `unit`, a `host.instance` holding a `user.instance`, and `vars.system`.
- `flake.nix` builds one `flake.per-system.instance` per system (a `nixpkgs.instance` that also offers the per-system outputs) and puts each host in the one for its system. Hosts on one system share a package set.
- The host writes the facts: identity, trusted directories, palette.
- Every host becomes `nixosConfigurations.<name>`.

## Flake (`roots/flake/`)

- States what the flake offers besides machines: `templates` (one scaffold per `templates/_<name>/`, which the loader skips), and under `per-system/` the packages, dev shell, graph and standalone editor.
- `flake.nix` evaluates one tree and returns `collect flake.output`.

## Nix conventions

- Prefer upstream `home-manager`/`nixos` options, set from a component. Prefer `home-manager` over per-OS modules; it's the most cross-platform option.
- Prefer `config.programs.<name>.package` over `pkgs.<name>` for programs Home Manager manages, to avoid stable/unstable copies in closures.
- Resolve executables with `lib.getExe` or `lib.getExe'`. Bind at top of file.
- `git add --intent-to-add` new files so Nix can discover them.
- After moving config, compare the system derivation with `nix-diff`. A port should change ordering at most.
