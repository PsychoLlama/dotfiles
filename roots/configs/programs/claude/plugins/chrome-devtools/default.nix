{
  nixpkgs,
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform.programs) claude;
in

{
  package = define.derived {
    scope = nixpkgs.scope;
    uses = { inherit (platform.pkgs) unstable; };
    value = { unstable }: unstable.callPackage ./_package { };
  };

  unit = define.component {
    uses = { inherit (self) package; };

    provides = { package }: [
      (claude.plugin (
        {
          config,
          lib,
          pkgs,
          ...
        }:

        let
          chromiumExe = lib.getExe' config.programs.chromium.package "chromium";

          wrapper = pkgs.writeShellApplication {
            name = "chrome-devtools-mcp";
            text = ''
              if [ "''${CHROME_MCP_AUTOCONNECT:-}" = "true" ]; then
                args=(--autoConnect ${lib.optionalString pkgs.stdenv.isLinux "--userDataDir ${config.home.homeDirectory}/.config/chromium"})
              else
                args=(${lib.optionalString pkgs.stdenv.isLinux "--executablePath ${chromiumExe}"})
              fi

              exec ${lib.getExe package} "''${args[@]}" "$@"
            '';
          };
        in

        {
          name = "chrome-devtools";
          description = "Chrome DevTools MCP server for Claude Code.";
          mcp.chrome-devtools.command = lib.getExe wrapper;
        }
      ))
    ];
  };
}
