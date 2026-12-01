# General

- Use `nix eval` or `nix build` to experiment with your changes.
- New files are not discoverable by Nix until you `git add` them.
- NEVER run `find`, `fd`, `glob`, `grep`, or any broad search against `/nix/store`. It will cripple the machine. Learn the store path instead.

# Conventions

- Always prefer `lib` over `builtins`.
- Clear and boring names over clever ones.
- `foo.bar` over `fooBar`; `foo-bar` when nesting does not fit.
- Use `/** ... */` docstrings, placed against the value they document. Inline rationale stays a `#` comment.
- Give a docstring a `# Type` block when the value is a function.
- Comments say what a reader cannot see in the code.
- Newlines between multi-line statements or blocks when `nixfmt` allows it.

# Inspecting

- Use `echo ':doc lib.mkIf' | nix repl nixpkgs` to see function usage and type signatures.
- Use `nix flake show --json` to see flake exports.
- Use `EDITOR=cat nix edit nixpkgs#<package>` to view a package's source. Does not work with modules.
- Resolve store paths with `nix flake archive --json [<flake>]` (defaults to `.`): the flake itself is `.path`, a pinned input is `.inputs["<name>"].path`, and transitive inputs nest under `.inputs.<name>.inputs.<child>.path`.
- Query outputs with `nix eval` (`--apply` to transform, `--json` for clean output):

```sh
# List an output's attribute names
nix eval .#nixosConfigurations --apply builtins.attrNames --json

# Read a nested value directly by attribute path
nix eval .#nixosConfigurations.<host>.config.networking.hostName

# Evaluate an arbitrary expression (--impure unlocks getFlake, <nixpkgs>, getEnv)
nix eval --impure --expr '(builtins.getFlake (toString ./.)).inputs.nixpkgs.lib.versions.major "1.2.3"'
```
