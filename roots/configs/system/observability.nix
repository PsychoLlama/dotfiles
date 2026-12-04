# What this machine reports to the home lab: its metrics, its journal, the
# health of its disks, and what programs on it say as OpenTelemetry:
# Claude Code, and whatever else is pointed at `vars.address`.
{
  platform,
  root,
  self,
  define,
  ...
}:

let
  observability = self;
  inherit (platform.programs) claude codex;
  inherit (platform.system.observability) destination pipeline;
  inherit (platform.system.observability.vars) queue;
  inherit (root.profiles.home-lab) lab;
  inherit (observability.vars) address;
in

{
  # Where programs send OpenTelemetry. Loopback: nothing is exposed
  # off-box.
  vars.address = "127.0.0.1:4318";

  main = define.component {
    uses = { inherit lab; };

    provides = { lab }: [
      (destination { inherit (lab.otlp) metrics logs; })

      # Apart from the machine's own: a day of metrics couldn't then crowd
      # a session out of the queue, and nothing here is ever dropped.
      (pipeline {
        name = "claude";

        config = ''
          otelcol.receiver.otlp "claude" {
            http {
              endpoint = "${address}"

              // Raw API bodies push batches past the 20MiB default.
              max_request_body_size = "128MiB"
            }

            output {
              metrics = [otelcol.processor.batch.claude.input]
              logs    = [otelcol.processor.batch.claude.input]
              traces  = [otelcol.processor.batch.traces.input]
            }
          }

          // The lab refuses requests over 64MiB. A record is 1MiB at most.
          otelcol.processor.batch "claude" {
            send_batch_size     = 32
            send_batch_max_size = 32

            output {
              metrics = [otelcol.exporter.otlphttp.lab.input]
              logs    = [otelcol.exporter.otlphttp.lab.input]
            }
          }

          // Spans are small, and batched as they usually are.
          otelcol.processor.batch "traces" {
            output {
              traces = [otelcol.exporter.otlphttp.lab.input]
            }
          }

          // What already waits in the queue is kept under this name.
          otelcol.exporter.otlphttp "lab" {
            metrics_endpoint = "${lab.otlp.metrics}"
            logs_endpoint    = "${lab.otlp.logs}"
            traces_endpoint  = "${lab.otlp.traces}"

            // Required, and unused: each signal has its own.
            client {
              endpoint = "${lab.otlp.metrics}"
            }

            // On disk, and removed once the lab has it.
            sending_queue {
              storage = ${queue}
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

          # Spans are in beta, and need both.
          CLAUDE_CODE_ENHANCED_TELEMETRY_BETA = "1";
          OTEL_TRACES_EXPORTER = "otlp";

          OTEL_EXPORTER_OTLP_PROTOCOL = "http/protobuf";
          OTEL_EXPORTER_OTLP_ENDPOINT = "http://${address}";

          # Defaults are 60s/5s.
          OTEL_METRIC_EXPORT_INTERVAL = "10000";
          OTEL_LOGS_EXPORT_INTERVAL = "5000";

          # `vcs.*`, from the `origin` remote.
          OTEL_METRICS_INCLUDE_REPOSITORY = "1";

          OTEL_METRICS_INCLUDE_VERSION = "1";
          OTEL_METRICS_INCLUDE_ENTRYPOINT = "1";

          # `host.name` and `host.id`.
          OTEL_RESOURCE_INCLUDE_HOST = "1";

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

      (codex.settings {
        otel = {
          trace_exporter.otlp-http = {
            endpoint = "http://${address}/v1/traces";
            protocol = "binary";
          };

          log_user_prompt = true;
        };
      })
    ];
  };

  unit = define.group {
    includes = [
      platform.system.observability.collector
      platform.system.observability.journal
      platform.system.observability.machine
      platform.system.observability.disks
      observability.main
    ];
  };
}
