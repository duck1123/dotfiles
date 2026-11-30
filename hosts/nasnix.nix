{ config, ... }:
let
  lan-ip = "192.168.0.16";
  nas-ip = "192.168.0.124";
in
{
  lanIp = lan-ip;
  system = "x86_64-linux";
  id = "WUCVTEF-D2NOIGW-IFJPFKD-RHT7NSP-CZSIWM7-KLCHS3S-EIO3WFD-6DGAVAN";
  identity = config.identities.duck;

  environments.primary = "headless";

  features = {
    clojure.enable = false;
    common.enable = true;
    crystal-forge.enable = true;
    developer.enable = true;
    docker.enable = true;
    emacs.enable = true;
    firefox.enable = true;
    font.enable = true;
    git.enable = true;
    glances.enable = false;
    jujutsu.enable = false;

    kubernetes = {
      argocd.enable = true;
      client.enable = true;
      server.enable = true;
      dualStack.enable = false;
      # Keep ordinary workloads off this node (it's the NAS VM, with one slow
      # virtual disk). Soft on purpose: Longhorn's engine-image and
      # instance-manager pods don't tolerate a hard taint. Apps that may stay
      # set allowControlPlane. k3s only applies this when the node registers;
      # on the running cluster it was set with `kubectl taint`.
      extraK3sFlags = [ "--node-taint=node-role.kubernetes.io/control-plane=true:PreferNoSchedule" ];
    };

    network.enable = true;
    nix = {
      atticPush.enable = true;
      enable = true;
    };
    nostr.enable = false;
    nushell.enable = true;
    sddm.enable = true;
    ssh.enable = true;
    starship.enable = true;
    stylix.enable = true;

    syncthing = {
      enable = true;

      shares = {
        camera.enable = false;
        keepass.enable = true;
        org-roam.enable = false;
        renpy.enable = true;
      };
    };

    tailscale = {
      enable = true;
      advertiseRoutes = [ "192.168.0.0/24" ];
    };

    vscode.enable = false;
    xserver.enable = true;
    zen-browser.enable = false;
    zsh.enable = true;
  };

  nixos.enable = true;
  # home-manager runs in the NixOS config, so Crystal Forge deploys it too.
  home-manager.embedded = true;

  modules.homeManager = _: {
    home.sessionPath = [
      "$HOME/.cargo/bin:$PATH"
      "$HOME/.local/bin:$PATH"
    ];
  };

  modules.nixos =
    {
      config,
      inputs,
      lib,
      modulesPath,
      ...
    }:
    let
      core-module = {
        boot.loader.grub = {
          enable = true;
          device = "/dev/vda";
          useOSProber = true;
        };

        time.timeZone = "America/Detroit";

        # Pin the LAN IP so it doesn't drift under DHCP -- other hosts/services
        # (k3s serverAddr, ssh known_hosts, homepage widgets) reference it by IP.
        networking.networkmanager.ensureProfiles.profiles."Wired connection 1" = {
          connection = {
            id = "Wired connection 1";
            type = "ethernet";
            interface-name = "ens3";
          };
          ipv4 = {
            method = "manual";
            addresses = "${lan-ip}/24";
            gateway = "192.168.0.1";
            dns = "192.168.0.1;";
          };
        };
      };
      hardware-configuration = {
        imports = [ (modulesPath + "/profiles/qemu-guest.nix") ];

        boot = {
          extraModulePackages = [ ];

          initrd = {
            availableKernelModules = [
              "ata_piix"
              "uhci_hcd"
              "virtio_pci"
              "sr_mod"
              "virtio_blk"
            ];
            kernelModules = [ ];
          };

          kernelModules = [ "kvm-intel" ];
        };

        fileSystems = {
          "/" = {
            device = "/dev/disk/by-uuid/1f61c6bf-be89-48fe-8081-7a74ec707a38";
            fsType = "ext4";
          };

          # The NAS's /volume1, shared into this VM over virtiofs (the "volume1"
          # tag set in the VM's libvirt XML on the NAS), so the apps on this node
          # can read the media without going through UGOS's NFS server. The NAS
          # side, including why virtiofsd runs as duck, is in docs/nas.md.
          # Read-only while it's being tried out; nofail keeps boot going if the
          # VM was started without the device.
          "/mnt/volume1" = {
            device = "volume1";
            fsType = "virtiofs";
            options = [
              "ro"
              "nofail"
            ];
          };
        }
        // inputs.self.lib.nas-mounts {
          ip = nas-ip;
          shares = [
            "Audiobooks"
            "Books"
            "Comedy"
            "Downloads"
            "Movies"
            "Music"
            "Photos"
            "Pinchflat"
            "Roms"
            "TV"
            "Videos"
          ];
        };

        swapDevices = [ ];
        networking.useDHCP = lib.mkDefault true;
        nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
      };
    in
    {
      _module.args = { inherit inputs; };
      imports = [
        core-module
        hardware-configuration
        inputs.self.modules.nixos.base
      ];
    };
}
