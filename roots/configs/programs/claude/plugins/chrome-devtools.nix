{ platform, define, ... }:

let
  inherit (platform.programs) claude;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) custom; };

    provides = { custom }: [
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
              export CHROME_DEVTOOLS_MCP_NO_UPDATE_CHECKS=1

              if [ "''${CHROME_MCP_AUTOCONNECT:-}" = "true" ]; then
                args=(--autoConnect ${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "--userDataDir ${config.home.homeDirectory}/.config/chromium"})
              else
                args=(${lib.optionalString pkgs.stdenv.hostPlatform.isLinux "--executablePath ${chromiumExe}"})
              fi

              exec ${lib.getExe custom.chrome-devtools-mcp} \
                --no-usage-statistics \
                --no-performance-crux \
                "''${args[@]}" "$@"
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
