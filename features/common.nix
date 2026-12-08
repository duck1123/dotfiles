{
  homeManager =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      inherit (config.host.identity) username;
    in
    {
      home = {
        homeDirectory = "/home/${username}";

        # Skip what the host's platform can't build (lens is x86_64-only).
        packages = lib.filter (lib.meta.availableOn pkgs.stdenv.hostPlatform) (
          with pkgs;
          [
            appimage-run
            argocd
            baobab
            bat
            brotab
            byobu
            curl
            feh
            ffmpeg
            geeqie
            glow
            gnupg
            hstr
            htop
            keepassxc
            lens
            libnotify
            nerdfetch
            # nh ships a nushell autoload completer that uses the deprecated
            # positional `spans` input and wraps ours; drop it. nushell/config.nu
            # completes nh instead.
            (symlinkJoin {
              name = "nh-${nh.version}";
              paths = [ nh ];
              postBuild = "rm $out/share/nushell/vendor/autoload/nh.nu";
            })
            nix-tree
            nixd
            nixfmt
            ripgrep
            smartmontools
            unzip
            xsel
          ]
        );

        username = "${username}";
      };

      programs = {
        alacritty.enable = false;
        bash.enable = true;
        bat.enable = true;
        btop.enable = true;

        direnv = {
          enable = true;
          nix-direnv.enable = true;
        };

        eza.enable = false;

        fish.enable = true;
        # gnome-terminal.enable = true;
        gpg.enable = true;
        home-manager.enable = true;
        hstr.enable = true;
        k9s.enable = true;
        mr.enable = false;
        jq.enable = true;

        tmux.enable = true;
      };

      targets.genericLinux.enable = !config.host.nixos.enable;

      xdg = {
        enable = true;
        mime.enable = true;
      };
    };
}
