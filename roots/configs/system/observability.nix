# Sends what programs report as OpenTelemetry to the home lab. A local
# collector takes it in, keeps it on disk until the lab has it, and sends
# it on: Alloy.
{
  host,
  platform,
  root,
  self,
  define,
  ...
}:

let
  observability = self;
  inherit (host) nixos;
  inherit (platform.programs) claude;
  inherit (root.profiles.home-lab) lab;
  inherit (observability.vars) address;
in

{
  # The collector's only listener. Loopback: nothing is exposed off-box.
  vars.address = "127.0.0.1:4318";

  unit = define.component {
    uses = { inherit lab; };

    provides = { lab }: [
      (nixos.module {
        services.alloy = {
          enable = true;

          extraFlags = [
            # `otelcol.storage.file` is public-preview.
            "--stability.level=public-preview"

            # Alloy reports usage stats to Grafana by default.
            "--disable-reporting"
          ];
        };

        environment.etc."alloy/config.alloy".text = ''
          otelcol.receiver.otlp "local" {
            http {
              endpoint = "${address}"

              // Raw API bodies push batches past the 20MiB default.
              max_request_body_size = "128MiB"
            }

            output {
              metrics = [otelcol.processor.batch.lab.input]
              logs    = [otelcol.processor.batch.lab.input]
            }
          }

          // The lab refuses requests over 64MiB. A record is 1MiB at most.
          otelcol.processor.batch "lab" {
            send_batch_size     = 32
            send_batch_max_size = 32

            output {
              metrics = [otelcol.exporter.otlphttp.lab.input]
              logs    = [otelcol.exporter.otlphttp.lab.input]
            }
          }

          otelcol.storage.file "queue" { }

          otelcol.exporter.otlphttp "lab" {
            metrics_endpoint = "${lab.otlp.metrics}"
            logs_endpoint    = "${lab.otlp.logs}"

            // Required, and unused: each signal has its own.
            client {
              endpoint = "${lab.otlp.metrics}"
            }

            // On disk, and removed once the lab has it.
            sending_queue {
              storage = otelcol.storage.file.queue.handler
            }

            // Never gives up: the machine is often offline for days.
            retry_on_failure {
              max_elapsed_time = "0s"
            }
          }
        '';
      })

      (claude.settings {
        env = {
          CLAUDE_CODE_ENABLE_TELEMETRY = "1";
          OTEL_METRICS_EXPORTER = "otlp";
          OTEL_LOGS_EXPORTER = "otlp";
          OTEL_EXPORTER_OTLP_PROTOCOL = "http/protobuf";
          OTEL_EXPORTER_OTLP_ENDPOINT = "http://${address}";

          # Defaults are 60s/5s.
          OTEL_METRIC_EXPORT_INTERVAL = "10000";
          OTEL_LOGS_EXPORT_INTERVAL = "5000";

          OTEL_LOG_USER_PROMPTS = "1";
          OTEL_LOG_ASSISTANT_RESPONSES = "1";
          OTEL_LOG_TOOL_CONTENT = "1";
          OTEL_LOG_TOOL_DETAILS = "1";
          OTEL_LOG_RAW_API_BODIES = "1";

          # Default (61440) truncates mid-system-prompt, which makes the raw
          # bodies useless. Note this is the dominant cost of raw body capture.
          CLAUDE_CODE_OTEL_CONTENT_MAX_LENGTH = "1048576";
        };
      })
    ];
  };
}
