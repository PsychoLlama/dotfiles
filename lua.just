set default-list
set indentation := "  "
set script-interpreter := ["bash", "-euo", "pipefail"]

# Run luacheck on all Lua files.
lint:
  luacheck pkgs roots

# Run Lua unit tests with vusted. `runtimepath` puts this checkout's `core`
# ahead of the installed one.
[script]
test:
  export VUSTED_ARGS="--headless --clean --cmd let&runtimepath='$PWD/roots/platform/neovim/runtime,'.&runtimepath"
  vusted pkgs roots

# Run lua-language-server type checks.
[script]
typecheck:
  export VIMRUNTIME=$(nvim --clean --headless --cmd 'echo $VIMRUNTIME | q' 2>&1)
  lua-language-server --check . --checklevel=Warning
