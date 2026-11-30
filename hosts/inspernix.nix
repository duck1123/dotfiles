{ config, ... }:
let
  mount-nas = true;
  nas-ip = "192.168.0.124";
in
{
  system = "x86_64-linux";
  id = "OWMQLRL-CD5VB7H-A3T436E-6XT4H66-6XRF22Y-MQXMNAU-DFRNGOV-ADSKFAV";
  identity = config.identities.duck;

  environments = {
    primary = "niri";
    budgie.enable = true;
    cosmic.enable = true;
    gnome.enable = false;
    hyprland.enable = false;
    # niri.enable = true;
    plasma6.enable = true;
  };

  features = {
    battery.enable = true;
    bluetooth.enable = true;
    claude = {
      enable = true;
      gortex = {
        enable = true;
        hooks.enable = true;
        skills.enable = true;
      };
    };
    clojure.enable = false;
    common.enable = true;
    crystal-forge.enable = true;
    docker.enable = false;
    emacs.enable = true;
    firefox.enable = true;
    font.enable = true;
    gaming.enable = true;
    git.enable = true;
    glances.enable = false;
    java.enable = true;
    jujutsu.enable = false;
    kubernetes.client.enable = true;
    music.enable = true;
    network.enable = true;
    nfs.enable = true;
    nix = {
      atticPush.enable = true;
      enable = true;
    };
    nostr.enable = true;
    nushell.enable = true;
    sddm.enable = true;
    sound.enable = true;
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
      # Reach the home LAN through nasnix's subnet route when away
      acceptRoutes = true;
    };
    touch.enable = true;
    vpn.enable = false;
    vscode.enable = true;
    windmill.enable = true;
    xserver.enable = true;
    zen-browser.enable = true;
    zsh.enable = true;
  };

  nixos.enable = true;
  pubkey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPOVof4NXp3oq5lRnBawW5n8FEeMZY7H55NtCOeO+hoL duck@inspernix";

  modules.homeManager =
    { pkgs, ... }:
    {
      home = {
        packages = with pkgs; [
          antigravity
          bespokesynth
          cheese
          clonehero
          comical
          comigo
          dig
          efibootmgr
          feh
          ffmpeg
          geeqie
          gh
          helio-workstation
          # hermes-agent
          kubectl
          mqttx-cli
          muse
          nicotine-plus
          nmap
          picard
          qbittorrent
          qcomicbook
          usbimager
          vlc
          yt-dlp
        ];
        sessionPath = [
          "$HOME/.cargo/bin:$PATH"
          "$HOME/.local/bin:$PATH"
        ];
      };
    };

  modules.nixos =
    {
      config,
      inputs,
      lib,
      modulesPath,
      pkgs,
      ...
    }:
    let
      core-module = {
        boot.loader = {
          systemd-boot.enable = true;
          efi.canTouchEfiVariables = true;
        };

        programs = {
          dconf.enable = true;

          gnupg.agent = {
            enable = true;
            enableSSHSupport = true;
          };
        };

        services = {
          gnome.gnome-keyring.enable = true;
          printing.enable = true;
        };

        networking.hosts = {
          "192.168.0.25" = [ "nixmini" ];
        };

        time.timeZone = "America/Detroit";
      };
      hardware-configuration = {
        imports = [ (modulesPath + "/installer/scan/not-detected.nix") ];

        boot = {
          extraModulePackages = [ ];

          initrd = {
            availableKernelModules = [
              "nvme"
              "xhci_pci"
              "ahci"
              "usb_storage"
              "sd_mod"
            ];
            kernelModules = [ ];
          };

          kernelModules = [ "kvm-amd" ];

          # tiny_power_button turns the firmware's power-button notify on
          # lid-open wake into SIGRTMIN+4 to PID 1, powering off on resume
          # (NixOS/nixpkgs#577729)
          blacklistedKernelModules = [ "tiny_power_button" ];
        };

        fileSystems = {
          "/" = {
            device = "/dev/disk/by-uuid/b0dd8d1b-b9e2-4ca8-87b2-d99d40809cfd";
            fsType = "ext4";
          };

          "/boot" = {
            device = "/dev/disk/by-uuid/1D60-65FB";
            fsType = "vfat";
            options = [
              "fmask=0077"
              "dmask=0077"
            ];
          };
        }
        // lib.optionalAttrs mount-nas (
          inputs.self.lib.nas-mounts {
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
          }
        );

        swapDevices = [
          {
            device = "/dev/disk/by-uuid/34a6b6d6-cccf-474e-a2d6-7b3e9dc29d80";
          }
        ];

        networking.useDHCP = lib.mkDefault true;
        nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
        hardware.cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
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
