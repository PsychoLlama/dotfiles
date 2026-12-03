# Telemetry, sent rather than fetched: Grafana Alloy. The machine scrapes
# the metrics it serves itself, reads its own journal, and sends both on
# as OpenTelemetry, along with whatever else is given to Alloy to send.
# What can't be sent waits on disk.
{
  lib,
  types,
  host,
  self,
  define,
  ...
}:

let
  t = types;
  observability = self;
  inherit (host) nixos;

  inherit (observability.vars)
    buffer
    interval
    ports
    queue
    timeout
    ;

  # Alloy writes strings as JSON does.
  string = lib.strings.toJSON;
in

{
  vars = {
    # How often a target is scraped.
    interval = "15s";
    timeout = "10s";

    # How much waits on disk while it can't be sent, for metrics and for
    # logs each. Past it, what is new is dropped.
    buffer = 256 * 1024 * 1024;

    # The queue on disk, for a pipeline with an exporter of its own:
    # `sending_queue { storage = … }`.
    queue = "otelcol.storage.file.queue.handler";

    ports = {
      # Alloy's own pages.
      collector = 12345;

      machine = 9100;
      disks = 9633;
    };
  };

  # Where OpenTelemetry is sent, a URL for each kind.
  destination = define.fact {
    scope = host.scope;

    type = {
      metrics = t.str;
      logs = t.str;
    };
  };

  # Somewhere on this machine that serves Prometheus metrics.
  scrape = define.collection {
    scope = host.scope;
    allow-unread = true;

    type = {
      # The scrape job this belongs to.
      job = t.str;
      port = t.int;

      # The path metrics are served at.
      path = t.default t.str "/metrics";
    };
  };

  # Something else for Alloy to send, from whoever knows how to read it:
  # components of its configuration, in a file of their own. They are
  # named apart from every other file's.
  pipeline = define.collection {
    scope = host.scope;
    allow-unread = true;

    type = {
      # The file: `journal`.
      name = t.str;
      config = t.str;
    };
  };

  # Scrapes what the machine serves and sends it on.
  collector = define.group {
    includes = [
      observability.render
      observability.itself
    ];
  };

  # Alloy's own metrics: what waits in its queue, and what failed to send.
  itself = define.component {
    provides = [
      (observability.scrape {
        job = "alloy";
        port = ports.collector;
      })
    ];
  };

  # Alloy, and its configuration from what the machine stated.
  render = define.component {
    uses = {
      inherit (host) name;
      inherit (observability) destination;
      pipelines = observability.pipeline;
      targets = observability.scrape;
    };

    provides =
      {
        name,
        destination,
        pipelines,
        targets,
      }:
      let
        # Alloy names a block by an identifier, which a job needn't be.
        label = lib.replaceStrings [ "-" ] [ "_" ];

        scrape = target: ''
          prometheus.scrape ${string (label target.job)} {
            job_name        = ${string target.job}
            metrics_path    = ${string target.path}
            scrape_interval = ${string interval}
            scrape_timeout  = ${string timeout}
            targets         = [{"__address__" = ${string "localhost:${toString target.port}"}, "instance" = ${string name}}]
            forward_to      = [otelcol.receiver.prometheus.scraped.receiver]
          }
        '';
      in
      [
        (nixos.module {
          services.alloy = {
            enable = true;

            # The check has no way to allow public-preview components.
            checkConfig = false;

            extraFlags = [
              "--server.http.listen-addr=127.0.0.1:${toString ports.collector}"

              # `otelcol.storage.file` is public-preview.
              "--stability.level=public-preview"

              # Alloy reports usage to Grafana unless told not to.
              "--disable-reporting"
            ];
          };

          environment.etc = lib.listToAttrs (
            map (pipeline: lib.nameValuePair "alloy/${pipeline.name}.alloy" { text = pipeline.config; }) (
              pipelines
              ++ [
                {
                  name = "collector";

                  config = ''
                    otelcol.storage.file "queue" { }

                    ${lib.concatMapStringsSep "\n" scrape targets}
                    otelcol.receiver.prometheus "scraped" {
                      output {
                        metrics = [otelcol.processor.transform.scraped.input]
                      }
                    }

                    // The job and the machine arrive as what OpenTelemetry
                    // calls them. A query asks for these.
                    otelcol.processor.transform "scraped" {
                      metric_statements {
                        context    = "datapoint"
                        statements = [
                          `set(datapoint.attributes["job"], resource.attributes["service.name"])`,
                          `set(datapoint.attributes["instance"], resource.attributes["service.instance.id"])`,
                        ]
                      }

                      output {
                        metrics = [otelcol.processor.batch.destination.input]
                      }
                    }

                    otelcol.processor.batch "destination" {
                      output {
                        metrics = [otelcol.exporter.otlphttp.destination.input]
                        logs    = [otelcol.exporter.otlphttp.destination.input]
                      }
                    }

                    otelcol.exporter.otlphttp "destination" {
                      metrics_endpoint = ${string destination.metrics}
                      logs_endpoint    = ${string destination.logs}

                      // Required, and unused: each signal has its own.
                      client {
                        endpoint = ${string destination.metrics}
                      }

                      // On disk, and removed once it is sent.
                      sending_queue {
                        storage    = ${queue}
                        sizer      = "bytes"
                        queue_size = ${toString buffer}
                      }

                      // Never gives up. The queue is what limits it.
                      retry_on_failure {
                        max_elapsed_time = "0s"
                      }
                    }
                  '';
                }
              ]
            )
          );
        })
      ];
  };

  # Sends the machine's journal. An entry arrives as its journal fields,
  # under the names journald gave them: its message is the log's, and the
  # machine and the unit are what it is filed under.
  journal = define.component {
    provides = [
      (observability.pipeline {
        name = "journal";

        config = ''
          loki.source.journal "journal" {
            format_as_json = true
            forward_to     = [otelcol.receiver.loki.journal.receiver]
          }

          otelcol.receiver.loki "journal" {
            output {
              logs = [otelcol.processor.transform.journal.input]
            }
          }

          otelcol.processor.transform "journal" {
            error_mode = "ignore"

            log_statements {
              context    = "log"
              statements = [
                `merge_maps(log.attributes, ParseJSON(log.body), "upsert")`,
                `set(log.body, log.attributes["MESSAGE"])`,
                `delete_key(log.attributes, "MESSAGE")`,

                // Alloy's name for the pipeline, which it sends with each.
                `delete_key(log.attributes, "job")`,
                `delete_key(log.attributes, "loki.attribute.labels")`,
              ]
            }

            output {
              logs = [otelcol.processor.groupbyattrs.journal.input]
            }
          }

          otelcol.processor.groupbyattrs "journal" {
            keys = ["_HOSTNAME", "_SYSTEMD_UNIT"]

            output {
              logs = [otelcol.processor.batch.destination.input]
            }
          }
        '';
      })
    ];
  };

  # Machine metrics: the Prometheus node exporter.
  machine = define.component {
    provides = [
      (nixos.module {
        services.prometheus.exporters.node = {
          enable = true;
          enabledCollectors = [ "systemd" ];
          port = ports.machine;

          # Whoever scrapes it is on this machine.
          listenAddress = "127.0.0.1";
        };
      })

      (observability.scrape {
        job = "node";
        port = ports.machine;
      })
    ];
  };

  # What the disks say of their own health: SMART.
  disks = define.component {
    provides = [
      (nixos.module {
        services.prometheus.exporters.smartctl = {
          enable = true;
          port = ports.disks;
          listenAddress = "127.0.0.1";
        };
      })

      (observability.scrape {
        job = "smartctl";
        port = ports.disks;
      })
    ];
  };
}
