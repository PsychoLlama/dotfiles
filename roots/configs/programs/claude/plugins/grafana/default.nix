{
  user,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) secrets;
  inherit (platform.programs) claude;
  inherit (self.vars) token;
in

{
  # The name the service account's token is decrypted under.
  vars.token = "grafana-mcp-token";

  main = define.component {
    uses = {
      inherit (platform.pkgs) unstable;
      username = user.name;
    };

    provides =
      { unstable, username }:
      [
        (secrets.file {
          name = token;
          file = ./token.age;
          owner = username;
        })

        (claude.plugin (
          {
            lib,
            pkgs,
            osConfig,
            ...
          }:

          let
            # Read when the server starts. The token never enters the store.
            wrapper = pkgs.writeShellApplication {
              name = "mcp-grafana";
              text = ''
                GRAFANA_SERVICE_ACCOUNT_TOKEN="$(< ${osConfig.age.secrets.${token}.path})"
                export GRAFANA_SERVICE_ACCOUNT_TOKEN

                exec ${lib.getExe unstable.mcp-grafana} "$@"
              '';
            };
          in

          {
            name = "grafana";
            description = "Grafana MCP server for the home lab.";

            mcp.grafana = {
              command = lib.getExe wrapper;
              env.GRAFANA_URL = "https://grafana.selfhosted.city";
            };
          }
        ))
      ];
  };

  unit = define.group {
    includes = [
      root.secrets.unit
      self.main
    ];
  };
}
