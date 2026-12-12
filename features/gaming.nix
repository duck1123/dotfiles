{
  homeManager =
    { pkgs, ... }:
    let
      # Wine prefixes record host fonts by their /nix/store path. Once a GC
      # deletes them, every Wine process scans all of /nix/store for each
      # missing font, and the game stalls or never opens a window. This drops
      # those entries; the timer runs it so a GC never breaks a prefix.
      wine-prune-fonts = pkgs.writers.writePython3Bin "wine-prune-fonts" {
        flakeIgnore = [ "E501" ];
      } (builtins.readFile ../resources/wine-prune-fonts/wine-prune-fonts.py);
    in
    {
      systemd.user.services.wine-prune-fonts = {
        Unit.Description = "Remove Wine registry fonts that point at garbage-collected /nix/store paths";
        Service = {
          Type = "oneshot";
          ExecStart = "${wine-prune-fonts}/bin/wine-prune-fonts";
          # 1 = a running prefix was skipped; the next run gets it.
          SuccessExitStatus = 1;
        };
      };

      systemd.user.timers.wine-prune-fonts = {
        Unit.Description = "Prune stale Wine registry fonts after Nix garbage collection";
        Timer = {
          OnStartupSec = "1min";
          OnCalendar = "hourly";
          Persistent = true;
        };
        Install.WantedBy = [ "timers.target" ];
      };

      home.packages = with pkgs; [
        wine-prune-fonts
        clonehero
        dolphin-emu
        # heroic
        itch
        lutris

        # nexusmods-app
        protontricks
        satisfactorymodmanager
        steamcmd
        wine
      ];
    };

  nixos =
    { pkgs, ... }:
    {
      programs.steam.enable = true;

      # Lets prebuilt/non-nixpkgs game binaries (GOG/Lutris installs, etc.)
      # dynamically link against a normal FHS-ish library set on NixOS.
      programs.nix-ld = {
        enable = true;
        libraries = with pkgs; [
          alsa-lib
          fontconfig
          freetype
          libGL
          libGLU
          libjpeg
          libpng
          libpulseaudio
          libxkbcommon
          openssl
          SDL2
          SDL2_image
          SDL2_mixer
          SDL2_ttf
          stdenv.cc.cc
          vulkan-loader
          zlib
          libx11
          libxcomposite
          libxcursor
          libxdamage
          libxext
          libxfixes
          libxi
          libxinerama
          libxrandr
          libxrender
          libxtst
          libxxf86vm
        ];
      };
    };
}
