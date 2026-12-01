## Stack

- Rhizome: My nix framework.
- NixOS and Home Manager: Activated with `nh`.
- Agenix: For secrets management.
- Neovim: Custom neovim wrapper. Built on my `nvim.rs` fork.

## Goals

- Preserve iteration speed. Eval/builds stay fast.
- Avoid duplicate `nixpkgs` evals. Share between hosts on one system, `follows` for inputs.
- No `flake.lock` duplicates without a strong reason.
- Code is optimized for understanding and clarity, including file structure.
- Consistent: if a change would benefit the whole, then it is applied to the whole.

## Consumers

- Only me. Breaking changes are expected. Nothing else consumes this flake.

## Config Files

- All programs are managed declaratively. Config files are immutable.
- Default to editing Nix, not source files (e.g. `~/.claude/settings.json`).
- Optional: `swizzle` skill for faster iteration.

## Structure

### `roots/platform`

- Owns capabilities: scopes, facts, collections and the components that render them.
- Free of opinions. Including a platform component alone gives a stock program.
- APIs are structured and declarative. Their meaning is clear and hard to misuse.
- Does not assume `roots/configs` as sole consumer. Another set of opinions could plausibly build on it.

### `roots/configs`

- Owns my opinions. Composes over `roots/platform`.
- Defines no capabilities. Needing one means the platform is missing it.
- Mirrors the platform's paths. Example: `configs.programs.git` configures `platform.programs.git`.
- Profiles group components by which machines can take them. They hold no opinions themselves.

### `roots/hosts`

- One tree per machine. Owns what only that machine knows. Example: hardware, identity.
- Thin: composes profiles over individual components.

### `roots/flake`

- Thin: owns flake outputs other than machines.
- Builds on `roots/platform` and `roots/configs`.

### `pkgs/`

- Owns package building. Nothing is built beside a module.
- Free of Rhizome. Reached only through the platform, which builds everything against one package set.

## Style

### General

- Use code comments to say the bare minimum. No historical decisions. Short facts or no comment at all.
- Files earn a directory when their self-contained logic spreads across 2+ files. Example: a skill and its `SKILL.md`.
- `nixfmt`'s behavior wins if guidance conflicts.

### Rhizome

- Convention: `let t = types`.
- Prefer `vars.*` and `lib.*` over private `let` helpers/constants.
- Nesting that maps to an upstream option adopts its naming and structure. Example: `git.settings`.

## Tools

- Format: `just fmt`. Always run before committing.
- Check: `just check`. Formatting, Lua lint, types and tests, then a build.
- Lua: `just lua <lint|typecheck|test>`
- Build: `just build`
- Activate: `just activate <test|switch>` (User only.)
- Packages: `just packages update[-<name>]`
