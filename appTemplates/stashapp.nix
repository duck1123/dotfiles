{ config, lib, ... }:
with lib;
let
  cfg = config.services.stashapp;
in
rec {
  name = "stashapp";
  uses-ingress = true;
  uses-replicas = true;

  volumes = cfg: {
    config.size = "200Gi";
  };

  extraOptions = {
    image = mkOption {
      description = mdDoc "The docker image";
      type = types.str;
      default = "stashapp/stash:v0.31.1";
    };

    service.port = mkOption {
      description = mdDoc "The service port";
      type = types.int;
      default = 9999;
    };

    apiKey = mkOption {
      description = mdDoc ''
        Stash API key (Settings -> Security -> API Key). Stored in
        secrets.enc.yaml as `stashapp.key` and wired in via
        `env/dev/stashapp.nix`. Only powers the auto-added homepage
        dashboard widget below -- never injected into the stashapp
        container itself.
      '';
      type = types.str;
      default = "";
    };

    # Auto-add a Stash widget to this app's homepage dashboard tile once an
    # API key is configured -- see appTemplates/immich.nix for the same
    # pattern with more detail. Note homepage's widget type is "stash", not
    # "stashapp". Set `services.homepage.widgetSecrets.STASHAPP_API_KEY`
    # from `config.services.stashapp.apiKey` in env/dev/homepage.nix.
    homepage.extraSettings = mkOption {
      default = lib.optionalAttrs (cfg.apiKey != "") {
        widget = {
          type = "stash";
          url = "http://${name}.${cfg.namespace}:${toString cfg.service.port}";
          key = "{{HOMEPAGE_VAR_STASHAPP_API_KEY}}";
        };
      };
    };

    nfs = {
      enable = mkOption {
        description = mdDoc "Enable NFS for data volume";
        type = types.bool;
        default = true;
      };

      server = mkOption {
        description = mdDoc "NFS server hostname/IP";
        type = types.str;
        default = "nasnix";
      };

      path = mkOption {
        description = mdDoc "NFS server path";
        type = types.str;
        default = "/mnt/media";
      };
    };

    # Stash's regenerable output (transcodes, previews, sprites, markers).
    # Mounted over /root/.stash/generated, which is the `generated` path in
    # Stash's config.yml, so it moves off the config volume without a config
    # change. Everything in it can be rebuilt by Stash's Generate task.
    generated = {
      enable = mkOption {
        description = mdDoc "Keep generated files on an NFS share instead of the config volume";
        type = types.bool;
        default = false;
      };

      server = mkOption {
        description = mdDoc "NFS server hostname/IP for generated files";
        type = types.str;
        default = "nasnix";
      };

      path = mkOption {
        description = mdDoc "NFS server path for generated files";
        type = types.str;
        default = "/mnt/stash-generated";
      };
    };

    pgid = mkOption {
      description = mdDoc "The group ID";
      type = types.int;
      default = 1000;
    };

    puid = mkOption {
      description = mdDoc "The user ID";
      type = types.int;
      default = 1000;
    };

    enableGPU = mkOption {
      description = mdDoc "Enable shared GPU for hardware encoding (mounts /dev/dri)";
      type = types.bool;
      default = false;
    };
  };

  extraResources = cfg: {
    deployments = {
      ${name} = {
        metadata.labels = {
          "app.kubernetes.io/instance" = name;
          "app.kubernetes.io/name" = name;
          "app.kubernetes.io/version" = "latest";
        };

        spec = {
          inherit (cfg) replicas;
          strategy.type = "Recreate";
          selector.matchLabels = {
            "app.kubernetes.io/instance" = name;
            "app.kubernetes.io/name" = name;
          };

          template = {
            metadata.labels = {
              "app.kubernetes.io/instance" = name;
              "app.kubernetes.io/name" = name;
            };

            spec = {
              automountServiceAccountToken = true;
              serviceAccountName = "default";
            }
            // {
              containers = [
                (
                  {
                    inherit name;
                    inherit (cfg) image;
                    imagePullPolicy = "IfNotPresent";
                    env = [
                      {
                        name = "PGID";
                        value = "${toString cfg.pgid}";
                      }
                      {
                        name = "PUID";
                        value = "${toString cfg.puid}";
                      }
                      {
                        name = "TZ";
                        value = cfg.tz;
                      }
                      {
                        name = "STASH_STASH_DIR";
                        value = "/data";
                      }
                      {
                        name = "FFMPEG_EXE";
                        value = "/usr/bin/ffmpeg";
                      }
                      {
                        name = "FFPROBE_EXE";
                        value = "/usr/bin/ffprobe";
                      }
                    ];
                    ports = [
                      {
                        containerPort = cfg.service.port;
                        name = "http";
                        protocol = "TCP";
                      }
                    ];
                    readinessProbe = {
                      httpGet = {
                        path = "/";
                        port = cfg.service.port;
                      };
                      initialDelaySeconds = 30;
                      periodSeconds = 10;
                      timeoutSeconds = 5;
                      successThreshold = 1;
                      failureThreshold = 3;
                    };
                    livenessProbe = {
                      httpGet = {
                        path = "/";
                        port = cfg.service.port;
                      };
                      initialDelaySeconds = 60;
                      periodSeconds = 30;
                      timeoutSeconds = 5;
                      successThreshold = 1;
                      failureThreshold = 3;
                    };
                    volumeMounts = [
                      {
                        mountPath = "/root/.stash";
                        name = "config";
                      }
                      {
                        mountPath = "/data";
                        name = "data";
                      }
                    ]
                    ++ (lib.optionals cfg.generated.enable [
                      {
                        mountPath = "/root/.stash/generated";
                        name = "generated";
                      }
                    ])
                    ++ (lib.optionals cfg.enableGPU (
                      if cfg.vaapiRenderDevice != "" then
                        [
                          {
                            mountPath = "/dev/dri/renderD128";
                            name = "dri";
                          }
                        ]
                      else
                        [
                          {
                            mountPath = "/dev/dri";
                            name = "dri";
                          }
                        ]
                    ));
                  }
                  // (lib.optionalAttrs cfg.enableGPU {
                    securityContext = {
                      privileged = false;
                      capabilities = {
                        add = [ "SYS_ADMIN" ];
                      };
                    };
                  })
                )
              ];
              volumes = [
                cfg.volumes.config.volume
                {
                  name = "data";
                  persistentVolumeClaim.claimName = "${name}-${name}-data";
                }
              ]
              ++ (lib.optionals cfg.generated.enable [
                {
                  name = "generated";
                  persistentVolumeClaim.claimName = "${name}-${name}-generated";
                }
              ])
              ++ (lib.optionals cfg.enableGPU (
                if cfg.vaapiRenderDevice != "" then
                  [
                    {
                      name = "dri";
                      hostPath.path = "/dev/dri/${cfg.vaapiRenderDevice}";
                    }
                  ]
                else
                  [
                    {
                      name = "dri";
                      hostPath = {
                        path = "/dev/dri";
                        type = "Directory";
                      };
                    }
                  ]
              ));
            };
          };
        };
      };
    };

    ingresses.${name} = with cfg.ingress; {
      metadata.annotations = optionalAttrs (clusterIssuer != "") {
        "cert-manager.io/cluster-issuer" = clusterIssuer;
      };

      spec = {
        inherit ingressClassName;

        rules = [
          {
            host = domain;

            http.paths = [
              {
                backend.service = {
                  inherit name;
                  port.name = "http";
                };

                path = "/";
                pathType = "ImplementationSpecific";
              }
            ];
          }
        ];

        tls = [
          {
            hosts = [ domain ];
            secretName = "${domain}-tls";
          }
        ];
      };
    };

    persistentVolumeClaims = {
      "${name}-${name}-data".spec =
        if cfg.nfs.enable then
          {
            accessModes = [ "ReadWriteMany" ];
            resources.requests.storage = "1Gi";
            storageClassName = "";
            volumeName = "${name}-${name}-data-nfs";
          }
        else
          {
            inherit (cfg) storageClassName;
            accessModes = [ "ReadWriteOnce" ];
            resources.requests.storage = "100Gi";
          };
    }
    // lib.optionalAttrs cfg.generated.enable {
      "${name}-${name}-generated".spec = {
        accessModes = [ "ReadWriteMany" ];
        resources.requests.storage = "1Gi";
        storageClassName = "";
        volumeName = "${name}-${name}-generated-nfs";
      };
    };

    services.${name}.spec = {
      ports = [
        {
          name = "http";
          port = cfg.service.port;
          protocol = "TCP";
          targetPort = "http";
        }
      ];

      selector = {
        "app.kubernetes.io/instance" = name;
        "app.kubernetes.io/name" = name;
      };

      type = "ClusterIP";
    };

    # Create NFS PersistentVolume for data when NFS is enabled
    persistentVolumes =
      lib.optionalAttrs cfg.nfs.enable {
        "${name}-${name}-data-nfs" = {
          apiVersion = "v1";
          kind = "PersistentVolume";
          metadata = {
            name = "${name}-${name}-data-nfs";
          };
          spec = {
            capacity = {
              storage = "1Ti";
            };
            accessModes = [ "ReadWriteMany" ];
            mountOptions = [
              "nolock"
              "nfsvers=3"
              "noexec"
              "soft"
              "timeo=30"
            ];
            nfs = {
              server = cfg.nfs.server;
              path = cfg.nfs.path;
            };
            persistentVolumeReclaimPolicy = "Retain";
          };
        };
      }
      // lib.optionalAttrs cfg.generated.enable {
        "${name}-${name}-generated-nfs" = {
          apiVersion = "v1";
          kind = "PersistentVolume";
          metadata = {
            name = "${name}-${name}-generated-nfs";
          };
          spec = {
            capacity = {
              storage = "500Gi";
            };
            accessModes = [ "ReadWriteMany" ];
            # hard, not soft: this mount is write-heavy (transcodes), and soft
            # mounts have been leaving zero holes in media writes (ticket
            # esn8xx0Jqh2v).
            mountOptions = [
              "nolock"
              "nfsvers=3"
              "noexec"
              "hard"
            ];
            nfs = {
              server = cfg.generated.server;
              path = cfg.generated.path;
            };
            persistentVolumeReclaimPolicy = "Retain";
          };
        };
      };
  };
}
