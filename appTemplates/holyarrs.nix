{ config, lib, ... }:
with lib;
let
  name = "holyarrs";
  owner-secret = "holyarrs-owner";

  # NAS shares this app reads and writes, keyed by volume name. Each is
  # mounted at the same path sonarr/radarr/lidarr use, so the root folders
  # and download paths the importer brings over from them stay valid.
  # Every share is its own btrfs subvolume on the NAS (docs/nas.md), so
  # HolyArrs can't hardlink between them whatever the layout: a single
  # /data mount wouldn't help, and imports are copies either way.
  shares = {
    downloads = {
      mountPath = "/downloads";
      subPath = "Downloads";
      size = "50Gi";
    };
    tv = {
      mountPath = "/tv";
      subPath = "TV";
      size = "100Gi";
    };
    movies = {
      mountPath = "/movies";
      subPath = "Movies";
      size = "100Gi";
    };
    music = {
      mountPath = "/music";
      subPath = "Music";
      size = "100Gi";
    };
    # slskd's downloads, for the Soulseek plugin: the top-level
    # slskd_downloads share slskd writes to, not the unrelated
    # Downloads/slskd_downloads folder (which stays visible under /downloads).
    slskd-downloads = {
      mountPath = "/slskd_downloads";
      subPath = "slskd_downloads";
      size = "50Gi";
    };
  };

  claimName = share: "${name}-${name}-${share}";
  pvName = share: "${claimName share}-nfs";
in
rec {
  inherit name;
  uses-ingress = true;
  uses-nfs = true;
  uses-replicas = true;

  # /config holds HolyArrs' databases and holyarrs.key (the master key),
  # so it must be local disk, never NFS. It also holds the artwork cache
  # (~3G after 11 days) and HolyArrs' own backups, and a backup needs about
  # twice the database's size free.
  volumes = cfg: {
    config.size = "20Gi";
  };

  extraOptions = {
    image = mkOption {
      description = mdDoc "The docker image. Pin an exact version: releases come several times a week.";
      type = types.str;
      default = "holyarrs/holyarrs:1.4.10";
    };

    service.port = mkOption {
      description = mdDoc "The service port";
      type = types.int;
      default = 6262;
    };

    puid = mkOption {
      description = mdDoc "The user ID HolyArrs drops to after chowning /config. It never chowns the media shares, so this user needs write access to them on the NAS.";
      type = types.int;
      default = 1000;
    };

    pgid = mkOption {
      description = mdDoc "The group ID HolyArrs drops to.";
      type = types.int;
      default = 1000;
    };

    trustedProxies = mkOption {
      description = mdDoc "HOLYARRS_TRUSTED_PROXIES: the addresses allowed to set X-Forwarded-For. Defaults to k3s's pod network, where Traefik runs.";
      type = types.str;
      default = "10.42.0.0/16";
    };

    extraAllowedHosts = mkOption {
      description = mdDoc "Host names to allow besides the ingress domain. HolyArrs only saves settings when it's reached by an IP address, `localhost`, or a name in HOLYARRS_ALLOWED_HOSTS.";
      type = types.listOf types.str;
      default = [ ];
    };

    owner = {
      name = mkOption {
        description = mdDoc "HOLYARRS_OWNER_NAME: the owner account created at first start. Without it, the first visitor to the web UI becomes the owner.";
        type = types.str;
        default = "";
      };

      password = mkOption {
        description = mdDoc "The owner account's password, passed in as HOLYARRS_OWNER_PASSWORD_FILE from a sops secret. Only read when the owner is created.";
        type = types.str;
        default = "";
      };
    };
  };

  sopsSecrets =
    cfg:
    optionalAttrs (cfg.owner.password != "") {
      ${owner-secret}.password = cfg.owner.password;
    };

  extraResources =
    cfg:
    let
      labels = {
        "app.kubernetes.io/instance" = name;
        "app.kubernetes.io/name" = name;
      };
      hasOwner = cfg.owner.name != "" && cfg.owner.password != "";
    in
    {
      deployments.${name} = {
        metadata.labels = labels;

        spec = {
          inherit (cfg) replicas;
          # Two pods must never share /config's databases.
          strategy.type = "Recreate";
          selector.matchLabels = labels;

          template = {
            metadata.labels = labels;

            spec = {
              serviceAccountName = "default";

              # The image starts as root only to chown /config, then drops to
              # PUID:PGID. It has no shell, so `kubectl exec` runs
              # `/holyarrs <command>` (e.g. `/holyarrs reset-owner`).
              containers = [
                {
                  inherit name;
                  inherit (cfg) image;
                  imagePullPolicy = "IfNotPresent";

                  env = [
                    {
                      name = "PUID";
                      value = toString cfg.puid;
                    }
                    {
                      name = "PGID";
                      value = toString cfg.pgid;
                    }
                    {
                      name = "TZ";
                      value = cfg.tz;
                    }
                    {
                      name = "HOLYARRS_PORT";
                      value = toString cfg.service.port;
                    }
                    {
                      name = "HOLYARRS_TRUSTED_PROXIES";
                      value = cfg.trustedProxies;
                    }
                    {
                      name = "HOLYARRS_ALLOWED_HOSTS";
                      value = concatStringsSep "," ([ cfg.ingress.domain ] ++ cfg.extraAllowedHosts);
                    }
                  ]
                  ++ optionals hasOwner [
                    {
                      name = "HOLYARRS_OWNER_NAME";
                      value = cfg.owner.name;
                    }
                    {
                      name = "HOLYARRS_OWNER_PASSWORD_FILE";
                      value = "/run/secrets/holyarrs/password";
                    }
                  ];

                  ports = [
                    {
                      containerPort = cfg.service.port;
                      name = "http";
                      protocol = "TCP";
                    }
                  ];

                  # Probe paths and timings from docs.holyarrs.com/run/probes.
                  # /ping answers whenever the process does, so a long data
                  # update doesn't get the pod restarted; /readyz only once
                  # startup has finished.
                  startupProbe = {
                    httpGet = {
                      path = "/ping";
                      port = "http";
                    };
                    periodSeconds = 5;
                    failureThreshold = 60;
                  };
                  livenessProbe = {
                    httpGet = {
                      path = "/ping";
                      port = "http";
                    };
                    periodSeconds = 30;
                    timeoutSeconds = 5;
                    failureThreshold = 3;
                  };
                  readinessProbe = {
                    httpGet = {
                      path = "/readyz";
                      port = "http";
                    };
                    periodSeconds = 10;
                    timeoutSeconds = 5;
                    failureThreshold = 3;
                  };

                  volumeMounts = [
                    {
                      mountPath = "/config";
                      name = "config";
                    }
                  ]
                  ++ mapAttrsToList (share: s: {
                    inherit (s) mountPath;
                    name = share;
                  }) shares
                  ++ optional hasOwner {
                    mountPath = "/run/secrets/holyarrs";
                    name = owner-secret;
                    readOnly = true;
                  };
                }
              ];

              volumes = [
                cfg.volumes.config.volume
              ]
              ++ mapAttrsToList (share: _: {
                name = share;
                persistentVolumeClaim.claimName = claimName share;
              }) shares
              ++ optional hasOwner {
                name = owner-secret;
                secret.secretName = owner-secret;
              };
            };
          };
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
        selector = labels;
        type = "ClusterIP";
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

      # NFS-backed when cfg.nfs.enable (the usual mode), otherwise ordinary
      # per-app PVCs.
      persistentVolumeClaims = mapAttrs' (
        share: s:
        nameValuePair (claimName share) {
          spec =
            if cfg.nfs.enable then
              {
                accessModes = [ "ReadWriteMany" ];
                resources.requests.storage = "1Gi";
                storageClassName = "";
                volumeName = pvName share;
              }
            else
              {
                inherit (cfg) storageClassName;
                accessModes = [ "ReadWriteOnce" ];
                resources.requests.storage = s.size;
              };
        }
      ) shares;

      persistentVolumes = optionalAttrs cfg.nfs.enable (
        mapAttrs' (
          share: s:
          nameValuePair (pvName share) {
            apiVersion = "v1";
            kind = "PersistentVolume";
            metadata.name = pvName share;
            spec = {
              capacity.storage = "1Ti";
              accessModes = [ "ReadWriteMany" ];
              # hard, not soft: imports are copied between shares, and a NAS
              # stall on a soft mount truncates the copy after the source is
              # gone (same as sonarr).
              mountOptions = [
                "nolock"
                "nfsvers=3"
                "noexec"
                "hard"
                "timeo=600"
              ];
              nfs = {
                inherit (cfg.nfs) server;
                path = "${cfg.nfs.path}/${s.subPath}";
              };
              persistentVolumeReclaimPolicy = "Retain";
            };
          }
        ) shares
      );
    };
}
