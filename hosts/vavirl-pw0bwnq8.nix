{ config, ... }:
{
  system = "x86_64-linux";

  features = {
    common.enable = true;
    crystal-forge.enable = false;
    dbt.enable = true;
    developer.enable = true;
    emacs.enable = true;
    font.enable = true;
    git.enable = true;
    java.enable = true;
    nix.enable = true;
    nushell.enable = true;
    starship.enable = true;
    stylix.enable = true;
    zsh.enable = true;
  };

  id = "TEED77K-QOLTQ37-BL76MFB-LJD46CW-EJ7CZTJ-7GQNEF6-FZAMQRP-BCCRTQ6";
  identity = config.identities.drenfer;
  name = "VallenPC";
  home-manager.enable = true;
  nixos.enable = true;

  modules.homeManager =
    { config, pkgs, ... }:
    let
      inherit (config.host.identity)
        email
        gpgKey
        name
        username
        ;
    in
    {
      programs.home-manager.enable = true;

      home = {
        username = "${username}";
        homeDirectory = "/home/${username}";
        sessionPath = [ "$HOME/.local/bin" ];

        # This is stock Ubuntu WSL (the nixos.enable/wsl module below never
        # successfully activated here, so it isn't live). WSLg's Wayland
        # socket isn't at the usual $XDG_RUNTIME_DIR/wayland-0; point
        # WAYLAND_DISPLAY at it directly (a value containing '/' bypasses
        # XDG_RUNTIME_DIR), so GUI apps like jake can find the compositor.
        sessionVariables.WAYLAND_DISPLAY = "/mnt/wslg/runtime-dir/wayland-0";

        packages = with pkgs; [
          # bat
          # direnv
          # htop
          # nh
          # ripgrep
          # sqlcmd
        ];
      };

      dconf.enable = false;

      programs = {
        bash.enable = true;

        direnv = {
          enable = true;
          nix-direnv.enable = true;
        };

        git = {
          enable = true;
          lfs.enable = true;

          settings.user = { inherit email name; };

          signing = {
            signByDefault = false;
            key = gpgKey;
          };
        };

        hstr.enable = true;
        jq.enable = true;
        tmux.enable = true;
      };
    };

  homeConfigurationName = "drenfer@VAVIRL-PW0BWNQ8";
  info.sshHost = "vallen";

  modules.nixos =
    { config, inputs, ... }:
    {
      imports = [ inputs.self.modules.nixos.wsl ];
      time.timeZone = "America/Detroit";
      wsl.defaultUser = config.host.identity.username;
    };
}
