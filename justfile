# Lint, typecheck, and test Lua sources.
mod lua 'lua.just'

# Manage custom package derivations.
mod packages 'pkgs/justfile'

set default-list
set indentation := "  "
set script-interpreter := ["bash", "-euo", "pipefail"]

# Activate the current NixOS configuration.
[arg("mode", pattern="boot|switch|test")]
[script]
activate mode="test":
  sudo true # Prompt for sudo up front.
  nh os {{ mode }} .

# Build the NixOS configuration without activating.
build:
  nh os build .

# Edit a secret with `-e <file>`, print it with `-d <file>`, or re-encrypt all with `-r`. Run `unlock` first.
secrets +args:
  @agenix --identity "$XDG_RUNTIME_DIR/age/admin" {{ args }}

# Format all files.
fmt:
  treefmt

# Check that all files are formatted.
fmt-check:
  treefmt --ci

# Draw how every component is connected, as `graph.svg`.
graph:
  nix build .#graph --out-link graph.svg

# Update all flake inputs and custom packages.
update: && packages::update
  nix flake update

# Run all checks, reporting all failures.
[script]
check:
  failed=0
  echo "--- Checking formatting ---"
  just fmt-check || failed=1
  echo "--- Running linter ---"
  just lua lint || failed=1
  echo "--- Running type checker ---"
  just lua typecheck || failed=1
  echo "--- Running unit tests ---"
  just lua test || failed=1
  echo "--- Building NixOS configuration ---"
  just build || failed=1
  exit $failed
