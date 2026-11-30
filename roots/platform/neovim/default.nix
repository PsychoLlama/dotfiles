# Neovim, assembled from what units say they want in it: plugins, language
# servers, and config. An unopinionated nixvim alternative. `runtime/` is the
# Lua `core` library that reads what is generated here.
{
  lib,
  types,
  nixpkgs,
  root,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (root) home-manager text user;

  optional = type: t.default (t.either type t.null) null;

  collection =
    type:
    define.collection {
      scope = self.scope;
      inherit type;
      allow-unread = true;
    };

  # Assembles the editor from what was added to its collections.
  build =
    {
      pkgs,
      neovim,
      plugins,
      servers,
      config,
      tools,
      trusted,
    }:

    let
      lua = lib.generators.toLua { };

      # `sep = null` keeps the flag and value as separate arguments, which
      # `makeWrapper` requires to read `--add-flags` and its value.
      optionFormat = name: {
        option = if builtins.stringLength name > 1 then "--${name}" else "-${name}";
        sep = null;
        explicitBool = false;
      };

      installed = map (
        plugin:
        plugin
        // {
          package =
            if plugin.package == null then pkgs.unstable.vimPlugins.${plugin.name} else plugin.package;
        }
      ) (lib.sortOn (plugin: plugin.name) plugins);

      # Resolve a plugin config to a store path.
      configFile =
        plugin:
        if plugin.config == null then
          null
        else if lib.isPath plugin.config then
          # Isolates the file so unrelated repo changes don't invalidate the
          # editor derivation.
          builtins.path {
            name = "${plugin.package.pname}-config.lua";
            path = plugin.config;
          }
        else
          toString (pkgs.writeText "${plugin.package.pname}-config.lua" plugin.config);

      manifest = lib.sortOn (plugin: plugin.name) (
        map (plugin: {
          name = plugin.package.pname;
          source = plugin.package.outPath;
          inherit (plugin) opts;
          type = "pack";
          config = configFile plugin;
          inherit (plugin) defer;
        }) installed
      );

      clients = lib.listToAttrs (
        map (
          server:
          lib.nameValuePair server.name (
            lib.filterAttrs (_: value: value != null) {
              inherit (server)
                cmd
                filetypes
                root_markers
                settings
                ;
            }
          )
        ) servers
      );

      init = pkgs.writeText "user-config.lua" (
        lib.concatMapStringsSep "\n" (
          entry: if text.lib.is-file entry then "vim.cmd.source('${entry}')" else entry
        ) config
      );

      # Isolate the runtime directory so changes elsewhere in the repo don't
      # invalidate the editor derivation. Tests (`*_spec.lua`) are excluded: they
      # pull in vusted/luassert, which aren't present during `buildVimPlugin`'s
      # require-check and would fail the build.
      runtime = lib.fileset.toSource {
        root = ./runtime;
        fileset = lib.fileset.difference ./runtime (
          lib.fileset.fileFilter (file: lib.hasSuffix "_spec.lua" file.name) ./runtime
        );
      };

      # This is the generated `&packpath` directory for all plugins.
      packdir = pkgs.unstable.vimUtils.packDir {
        managed-by-nix = {
          start = [
            # Core framework, automatically loaded. Provides package loading and
            # language server support.
            (pkgs.unstable.vimUtils.buildVimPlugin {
              pname = "neovim-core";
              version = "latest";
              src = runtime;
            })
          ];

          # Provide access to all plugins but don't load them immediately.
          opt = map (plugin: plugin.package) installed;
        };
      };
    in

    (if neovim == null then pkgs.unstable.neovim else neovim).override {
      withNodeJs = lib.any (plugin: plugin.nodejs) plugins;

      extraMakeWrapperArgs = lib.concatStringsSep " " [
        "--suffix PATH : ${lib.makeBinPath tools}"
        (lib.cli.toCommandLineShell optionFormat {
          add-flags = [
            ''--cmd "set packpath^=${packdir}"''
            ''--cmd "set rtp^=${packdir}"''
          ];
        })
      ];

      configure.customRC = ''
        lua << CORE_FRAMEWORK
        require('core.pkg._loader').set_manifest(${lua manifest})
        require('core.lsp').setup(${lua clients})
        require('core.env').setup(${lua { trusted_prefixes = trusted; }})
        CORE_FRAMEWORK

        source ${init}

        " Run per-plugin configs after the vimrc finishes.
        lua require('core.pkg._loader').eval_configs()
      '';
    };
in

{
  # One editor. What is stated for it is stated inside.
  scope = define.scope { };

  # The editor alone, with nobody around it.
  instance = self.scope.instance { includes = [ self.main ]; };

  # The editor, installed for the user it sits in.
  installed = self.scope.instance {
    includes = [
      self.main
      self.install
      self.trust
    ];
  };

  # The editor itself. Defaults to `pkgs.unstable.neovim`.
  package = define.fact {
    scope = self.scope;
    type = t.either t.path t.null;
    default = null;
    allow-unread = true;
  };

  # A plugin to install.
  plugin = collection {
    # Its attribute in `vimPlugins`.
    name = t.str;

    # The package, when it isn't the one found by name.
    package = optional t.path;

    # A Lua file, or inline Lua. Runs after the plugin loads.
    config = optional (t.either t.path t.str);

    # Passed to the config if it returns a function.
    opts = t.default t.any { };

    # Load only once a trigger fires: `event`, `pattern`, `cmd`, `keys`, `ft`.
    defer = optional (t.attrs-of t.any);

    # It runs on Node.js.
    nodejs = t.default t.bool false;
  };

  # A language server. Fields mirror `vim.lsp.Config`.
  server = collection {
    name = t.str;

    # The executable and its arguments.
    cmd = t.list t.str;

    # Attach for these filetypes.
    filetypes = t.default (t.list t.str) [ ];

    # Search upward for these. The directory found is the workspace root.
    root_markers = t.default (t.list t.str) [ ];

    settings = optional t.attrs;
  };

  # Part of `init.lua`: Lua, or a file to source.
  config = collection text.vars.type;

  # A program on the editor's `PATH`.
  tool = collection t.path;

  # A directory prefix. At or beneath one, a project-local vimrc is sourced
  # without prompting. `~` is expanded at runtime by the env framework.
  trusted-directory = define.collection {
    scope = self.scope;
    type = user.trusted-directory.type;
  };

  # The finished editor.
  product = define.fact {
    scope = self.scope;
    type = t.path;
  };

  install = define.unit {
    uses.neovim = self.product;
    provides = { neovim }: [ (home-manager.module { home.packages = [ neovim ]; }) ];
  };

  # Trusts what the user trusts.
  trust = define.unit {
    uses.directories = user.trusted-directory;
    provides = { directories }: [ (self.trusted-directory.each directories) ];
  };

  # Builds the editor from what was collected.
  main = define.unit {
    uses = {
      inherit (nixpkgs) pkgs;
      neovim = self.package;
      plugins = self.plugin;
      servers = self.server;
      config = self.config;
      tools = self.tool;
      trusted = self.trusted-directory;
    };

    provides = collected: [ (self.product (build collected)) ];
  };
}
