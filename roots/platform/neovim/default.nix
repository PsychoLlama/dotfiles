# Neovim, assembled from what components say they want in it: plugins, language
# servers, and config. An unopinionated nixvim alternative. `runtime/` is the
# Lua `core` library that reads what is generated here.
{
  user,
  lib,
  types,
  nixpkgs,
  root,
  self,
  define,
  ...
}:

let
  inherit (root.user) trusted-directory;
  neovim = self;
  t = types;
  inherit (root) text;
  inherit (user) home-manager;

  # Assembles the editor from what was added to its collections.
  build =
    {
      pkgs,
      unstable,
      vim-plugins,
      package,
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
          package = if plugin.package == null then vim-plugins.${plugin.name} else plugin.package;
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
      packdir = unstable.vimUtils.packDir {
        managed-by-nix = {
          start = [
            # Core framework, automatically loaded. Provides package loading and
            # language server support.
            (unstable.vimUtils.buildVimPlugin {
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

    (if package == null then unstable.neovim else package).override {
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
        -- Cache compiled Lua. Must precede every other `require`.
        vim.loader.enable()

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
  instance = neovim.scope.instance { };

  # The editor, installed for the user it sits in.
  installed = neovim.scope.instance {
    includes = [
      neovim.install
      neovim.trust
    ];
  };

  # The editor itself. Defaults to the unstable `neovim`.
  package = define.fact {
    scope = neovim.scope;
    allow-unread = true;

    type = t.one-of [
      t.path
      t.null
    ];
    default = null;
  };

  # A plugin to install.
  plugin = define.collection {
    scope = neovim.scope;
    allow-unread = true;

    type = {
      # Its attribute in `pkgs.vim-plugins`.
      name = t.str;

      # The package, when it isn't the one found by name.
      package = t.optional t.path;

      # A Lua file, or inline Lua. Runs after the plugin loads.
      config = t.optional (
        t.one-of [
          t.path
          t.str
        ]
      );

      # Passed to the config if it returns a function.
      opts = t.default t.any { };

      # Load only once a trigger fires: `event`, `pattern`, `cmd`, `keys`, `ft`.
      defer = t.optional (t.attrs-of t.any);

      # It runs on Node.js.
      nodejs = t.default t.bool false;
    };
  };

  # A language server. Fields mirror `vim.lsp.Config`.
  server = define.collection {
    scope = neovim.scope;
    allow-unread = true;

    type = {
      name = t.str;

      # The executable and its arguments.
      cmd = t.list t.str;

      # Attach for these filetypes.
      filetypes = t.default (t.list t.str) [ ];

      # Search upward for these. The directory found is the workspace root.
      root_markers = t.default (t.list t.str) [ ];

      settings = t.optional t.attrs;
    };
  };

  # Part of `init.lua`: Lua, or a file to source.
  config = define.collection {
    scope = neovim.scope;
    type = text.vars.type;
    allow-unread = true;
  };

  # A program on the editor's `PATH`.
  tool = define.collection {
    scope = neovim.scope;
    type = t.path;
    allow-unread = true;
  };

  # A directory prefix. At or beneath one, a project-local vimrc is sourced
  # without prompting. `~` is expanded at runtime by the env framework.
  trusted-directory = define.collection {
    scope = neovim.scope;
    type = trusted-directory.type;
  };

  # The finished editor, built from what was collected.
  product = define.derived {
    scope = neovim.scope;

    uses = {
      inherit (nixpkgs) pkgs;
      inherit (root.pkgs) unstable vim-plugins;
      package = neovim.package;
      plugins = neovim.plugin;
      servers = neovim.server;
      config = neovim.config;
      tools = neovim.tool;
      trusted = neovim.trusted-directory;
    };

    value = build;
  };

  install = define.component {
    uses = { inherit (neovim) product; };
    provides = { product }: [ (home-manager.module { home.packages = [ product ]; }) ];
  };

  # Trusts what the user trusts.
  trust = define.component {
    uses.directories = trusted-directory;
    provides = { directories }: [ (neovim.trusted-directory.each directories) ];
  };
}
