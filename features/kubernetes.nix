{
  description = "Kubernetes configuration";
  gated = false;

  option =
    { inputs, lib }:
    with lib;
    let
      inherit (inputs.self.types.generic) simpleFeature;
    in
    mkOption {
      type = types.submodule {
        options = {
          # k3s applies the rendered kubernetes/infra-manifests/argocd on startup and whenever
          # it changes. Server role only. Enable it on one server per cluster (k3s doesn't sync
          # AddOns between servers). Turning it off leaves ArgoCD running.
          argocd = simpleFeature { inherit inputs lib; } "ArgoCD install via k3s auto-deploy manifests";
          client = simpleFeature { inherit inputs lib; } "kubernetes client";
          clusterInit = mkOption {
            type = types.bool;
            default = false;
            description = "Initialize a new HA embedded-etcd cluster (passes --cluster-init to k3s). Enable on exactly one server per cluster. Incompatible with serverAddr — this node becomes the bootstrap server that others join.";
          };
          controlPlane = mkOption {
            type = types.bool;
            default = false;
            description = "Join an existing cluster as a control plane (server) node rather than a worker agent. Requires serverAddr and token/tokenFile. The first server in the cluster must have clusterInit = true.";
          };
          dualStack = simpleFeature { inherit inputs lib; } "IPv6 dual-stack networking";
          gpu = mkOption {
            type = types.nullOr (
              types.enum [
                "amd"
                "nvidia"
              ]
            );
            default = null;
            description = "Enable GPU support for Kubernetes pods (amd or nvidia)";
          };
          server = simpleFeature { inherit inputs lib; } "kubernetes server";
          serverAddr = mkOption {
            type = types.nullOr types.str;
            default = null;
            description = "Server address (hostname or IP) for joining an existing k3s cluster";
          };
          token = mkOption {
            type = types.nullOr types.str;
            default = null;
            description = "Token for joining an existing k3s cluster as an agent (plain text, not recommended)";
          };
          tokenFile = mkOption {
            type = types.nullOr types.path;
            default = null;
            description = "Path to sops-encrypted secrets file containing k3s_token key";
            example = ./../secrets/k3s-token.yaml;
          };
          extraK3sFlags = mkOption {
            type = types.listOf types.str;
            default = [ ];
            description = ''
              Extra k3s CLI flags appended after the defaults. For dual-stack, you often need a
              host IPv6 address on some interface; if k3s fails with "no IPv6 address was found on node",
              enable IPv6 on the NIC or set e.g. "--node-ip=192.168.0.1,2001:db8:…" here (see k3s dual-stack docs).
            '';
          };
        };
      };
      default = { };
      description = "Kubernetes configuration";
    };

  homeManager =
    { config, pkgs, ... }:
    {
      home.packages = with pkgs; [
        # argo-workflows
        # argocd
        # arkade
        # devspace
        kubernetes-helm
        kubectl
        kubernix
        kubeseal
        kustomize
        k3d
        k9s
        # krew
        # kty
        # lens
        mqttx-cli
      ];
    };

  nixos =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    lib.mkMerge [
      # Declared unconditionally (whenever tokenFile is set) rather than nested under the
      # server.enable check below: NixOS's module merge has to force the *shape* of
      # services.k3s (it's built with `//`/optionalAttrs) to push mkIf down onto its leaves,
      # which forces tokenPath even when server.enable is false. Keeping this secret
      # available regardless of server.enable means that forced read never hits a missing
      # attribute, so server.enable can be toggled off without also having to clear tokenFile.
      {
        sops.secrets = lib.mkIf (config.host.features.kubernetes.tokenFile != null) {
          k3s-token = {
            sopsFile = config.host.features.kubernetes.tokenFile;
            key = "k3s_token";
            path = "/run/secrets/k3s-token";
            mode = "0400";
            owner = "root";
            group = "root";
            restartUnits = [ "k3s.service" ];
          };
        };
      }
      (
        let
          kubernetes = config.host.features.kubernetes;
          isJoiningAsAgent =
            (kubernetes.token != null || kubernetes.tokenFile != null)
            && kubernetes.serverAddr != null
            && !kubernetes.controlPlane;
          # install.yaml leaves namespaces off (kustomize sets them) and doesn't create the
          # namespace, so k3s gets the kustomize output with the Namespace in front.
          argocdManifest =
            pkgs.runCommand "argocd-install.yaml" { nativeBuildInputs = [ pkgs.kustomize ]; }
              ''
                cat > $out <<'EOF'
                apiVersion: v1
                kind: Namespace
                metadata:
                  name: argocd
                ---
                EOF
                kustomize build ${../kubernetes/infra-manifests/argocd} >> $out
              '';
        in
        lib.mkIf (kubernetes.server.enable && kubernetes.argocd.enable) {
          assertions = [
            {
              assertion = !isJoiningAsAgent;
              message = "host.features.kubernetes.argocd needs a k3s server; this host joins as an agent (k3s agents ignore auto-deploy manifests).";
            }
          ];
          services.k3s.manifests.argocd.source = argocdManifest;
        }
      )
      (lib.mkIf config.host.features.kubernetes.server.enable {
        # Read access to the k3s journal without sudo
        users.users.${config.host.identity.username}.extraGroups = [ "systemd-journal" ];

        environment.systemPackages =
          with pkgs;
          [
            k3s
            nfs-utils
            openiscsi
          ]
          ++ lib.optional (config.host.features.kubernetes.gpu == "nvidia") [
            nvidia-podman
          ];

        networking.firewall = {
          enable = false;
          allowedTCPPorts = [ 6443 ];
          allowedUDPPorts = [ 8472 ];
        };

        # Trim the token file using a systemd service that runs before k3s
        systemd.services."k3s-token-trim" = lib.mkIf (config.host.features.kubernetes.tokenFile != null) {
          description = "Trim k3s token file";
          wantedBy = [ "k3s.service" ];
          requiredBy = [ "k3s.service" ];
          before = [ "k3s.service" ];
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
          };
          script =
            let
              tokenPath = config.sops.secrets.k3s-token.path;
            in
            ''
              # Wait for the secret file to be available (sops-nix installs it during activation)
              for i in {1..60}; do
                if [ -f ${tokenPath} ]; then
                  # Read and trim any trailing/leading whitespace/newlines from the token
                  # Use a temp file to ensure atomic write
                  token=$(tr -d '\n\r\t ' < ${tokenPath} | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')

                  # Write trimmed token back atomically using a temp file
                  tmpfile=$(mktemp)
                  echo -n "$token" > "$tmpfile"
                  chmod 400 "$tmpfile"
                  mv "$tmpfile" ${tokenPath}
                  token_len=$(echo -n "$token" | wc -c)
                  echo "Token file trimmed successfully (length: $token_len chars, starts with: $(echo -n "$token" | head -c 3))"
                  exit 0
                fi
                sleep 0.5
              done
              echo "Error: Token file ${tokenPath} not found after waiting 30 seconds"
              exit 1
            '';
        };

        # Configure GPU support if enabled
        hardware.graphics = lib.mkIf (config.host.features.kubernetes.gpu == "amd") {
          enable = true;
          enable32Bit = true;
          extraPackages = with pkgs; [
            mesa
            rocmPackages.clr.icd
            rocmPackages.rocm-device-libs
          ];
        };

        services = {
          k3s =
            let
              kubernetes = config.host.features.kubernetes;
              # Use sops secret path if tokenFile is set, otherwise use plain token
              tokenPath = if kubernetes.tokenFile != null then config.sops.secrets.k3s-token.path else null;
              isJoiningCluster = (kubernetes.token != null || tokenPath != null) && kubernetes.serverAddr != null;
              isAgent = isJoiningCluster && !kubernetes.controlPlane;
              isDualStack = kubernetes.dualStack.enable;
              baseFlags =
                (
                  if isJoiningCluster then
                    [ ]
                  else
                    [
                      (
                        if isDualStack then "--cluster-cidr=10.42.0.0/16,fd42:42:42::/56" else "--cluster-cidr=10.42.0.0/16"
                      )
                      (
                        if isDualStack then
                          "--service-cidr=10.43.0.0/16,fd43:43:43::/112"
                        else
                          "--service-cidr=10.43.0.0/16"
                      )
                      "--disable=traefik"
                    ]
                    ++ lib.optional isDualStack "--flannel-ipv6-masq"
                    ++ lib.optional kubernetes.clusterInit "--cluster-init"
                )
                # Applies to every role (agent and server both run a kubelet). Without this,
                # kubepods.slice's memory.max equals the node's full physical RAM with zero
                # headroom for the OS/kubelet/containerd — under heavy pod + build memory
                # pressure the kernel cgroup OOM-killer intervenes blindly instead of kubelet's
                # own eviction manager getting a chance to react first. Sized as a modest slice
                # of the ~32Gi typical node in this cluster; revisit if a much smaller node joins.
                ++ [
                  "--kubelet-arg=system-reserved=cpu=500m,memory=1Gi"
                  "--kubelet-arg=kube-reserved=cpu=500m,memory=1Gi"
                ]
                # Image GC has to start before Longhorn's limit. Longhorn stops scheduling
                # on a disk under 25% free (75% used), but the kubelet's defaults (85/80)
                # don't prune unused images until then. On 2026-12-04 nixmini had 117G in
                # containerd when its disk filled and every Longhorn replica there faulted.
                ++ [
                  "--kubelet-arg=image-gc-high-threshold=65"
                  "--kubelet-arg=image-gc-low-threshold=55"
                ]
                # CoreDNS forwards to this file instead of the host's /etc/resolv.conf,
                # which DHCP fills with the ISP's IPv6 resolvers. Those time out from
                # here, and pods can't reach the router's link-local entry, so CoreDNS
                # (which picks an upstream at random) SERVFAILed most external lookups,
                # e.g. atticd's storage host garage.home.kronkltd.net.
                ++ [ "--resolv-conf=/etc/k3s-resolv.conf" ]
                ++ kubernetes.extraK3sFlags;
            in
            {
              enable = true;
              role = if isAgent then "agent" else "server";
            }
            // lib.optionalAttrs (tokenPath != null) {
              tokenFile = tokenPath;
            }
            // lib.optionalAttrs (tokenPath == null && kubernetes.token != null) {
              inherit (kubernetes) token;
            }
            // lib.optionalAttrs (kubernetes.serverAddr != null) {
              inherit (kubernetes) serverAddr;
            }
            // {
              extraFlags = baseFlags;
            };

          openiscsi = {
            enable = true;
            name = "${config.host.hostname}-initiatorhost";
          };
        };

        environment.etc."k3s-resolv.conf".text = ''
          nameserver 192.168.0.1
          nameserver 1.1.1.1
        '';

        system.activationScripts.makeUsrBinSymlinks = ''
          mkdir -p /usr/bin
          ln -sf ${pkgs.openiscsi}/bin/iscsiadm /usr/bin/iscsiadm
        '';
      })
    ];
}
