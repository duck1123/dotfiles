{ inputs, ... }:
let
  pkgs = import inputs.nixpkgs {
    config.allowUnfree = true;
    system = "x86_64-linux";
  };

  # Caldera's desktop Plexamp-style player. Upstream only ships a Flatpak
  # bundle, so unpack it and patch the binary to run natively.
  caldera-amp =
    let
      version = "1.1.1";
    in
    pkgs.stdenv.mkDerivation {
      pname = "caldera-amp";
      inherit version;
      src = pkgs.fetchurl {
        url = "https://releases.caldera.homes/music/amp/linux/v${version}/CalderaAmp-${version}-x64.flatpak";
        hash = "sha256-74XAIg5WcWh0Sza/myCKtncrU/1mHp5daFK/4qDODlw=";
      };
      nativeBuildInputs = with pkgs; [
        autoPatchelfHook
        flatpak
        ostree
        wrapGAppsHook4
      ];
      buildInputs = with pkgs; [
        alsa-lib
        brotli
        cairo
        gdk-pixbuf
        glib
        gtk4
        libGL
        libidn2
        libvdpau
        nghttp2
        openssl
        pipewire
        stdenv.cc.cc.lib
        zlib
        zstd
      ];
      unpackPhase = ''
        export HOME=$TMPDIR
        ostree init --repo=repo --mode=archive-z2
        flatpak build-import-bundle repo $src
        ostree checkout --repo=repo -U app/com.caldera.CalderaAmp/x86_64/master app
      '';
      dontBuild = true;
      installPhase = ''
        mkdir -p $out/bin $out/lib/caldera-amp $out/share
        cp app/files/bin/caldera-amp $out/bin/
        # Bundled ffmpeg 8 libs, so the binary gets the exact ABI it was built against
        cp -P app/files/lib/lib*.so* $out/lib/caldera-amp/
        cp -r app/files/share/{applications,caldera-amp,icons,metainfo} $out/share/

        # Besides /app and /usr, it finds its data by walking up from the
        # executable to its source-tree layout
        data=$out/share/caldera-amp
        mkdir -p $out/platform/linux "$out/vendor/MilkDrop Data"
        ln -s $data/opengl_shaders $out/platform/linux/opengl_shaders
        ln -s $data/fonts $out/vendor/fonts
        ln -s $data/presets "$out/vendor/MilkDrop Data/presets"
      '';
      meta.mainProgram = "caldera-amp";
    };

  # Caldera's headless Plex Companion player. Upstream only publishes a
  # `latest` tarball, so this hash breaks on every release; bump it then.
  caldera-music = pkgs.stdenv.mkDerivation {
    pname = "caldera-music";
    version = "1.1.0";
    src = pkgs.fetchurl {
      url = "https://releases.caldera.homes/music/headless/latest/caldera-music-linux-x86_64.tar.gz";
      hash = "sha256-R2giaoB3vwHDfK9iL9wvMXsCAYqV1fwLH3hntB/aGJ8=";
    };
    sourceRoot = ".";
    nativeBuildInputs = [ pkgs.autoPatchelfHook ];
    buildInputs = with pkgs; [
      alsa-lib
      stdenv.cc.cc.lib
      zlib
    ];
    dontBuild = true;
    installPhase = ''
      mkdir -p $out/bin $out/lib/caldera-music
      cp bin/caldera-music $out/bin/
      cp -P lib/lib*.so* $out/lib/caldera-music/
    '';
    meta.mainProgram = "caldera-music";
  };

  # jake (https://github.com/fdncred/jake): a graphical Nushell REPL on GPUI.
  # Not in nixpkgs, and it builds against Nushell's main branch, so use the
  # release binary. GPUI dlopens Vulkan, Wayland and EGL, hence
  # runtimeDependencies. It writes its own .desktop entry on first launch.
  jake = pkgs.stdenv.mkDerivation (finalAttrs: {
    pname = "jake";
    version = "0.2.1";
    src = pkgs.fetchurl {
      url = "https://github.com/fdncred/jake/releases/download/v${finalAttrs.version}/jake-x86_64-unknown-linux-gnu.tar.xz";
      hash = "sha256-OPsIMlHzu9GvIhdCjKdXfPNzfuio+WCkVOZlRZ6LLxM=";
    };
    nativeBuildInputs = [ pkgs.autoPatchelfHook ];
    buildInputs = with pkgs; [
      libxcb
      libxkbcommon
      stdenv.cc.cc.lib
      zlib
    ];
    runtimeDependencies = with pkgs; [
      libGL
      vulkan-loader
      wayland
    ];
    dontBuild = true;
    installPhase = ''
      install -Dm755 jake $out/bin/jake
    '';
    meta.mainProgram = "jake";
  });

  soap-cli = pkgs.stdenv.mkDerivation {
    pname = "soap-cli";
    version = "1.3";
    src = pkgs.fetchFromGitHub {
      owner = "pmamico";
      repo = "soap-cli";
      rev = "v1.3";
      hash = "sha256-2YIzeHMhF8HQDI04olqZ6q8z3+L66VpqlyrClNp2BLQ=";
    };
    nativeBuildInputs = [ pkgs.makeWrapper ];
    dontBuild = true;
    installPhase = ''
      mkdir -p $out/bin
      cp src/soap $out/bin/soap
      chmod +x $out/bin/soap
      wrapProgram $out/bin/soap \
        --prefix PATH : ${
          pkgs.lib.makeBinPath [
            pkgs.curl
            pkgs.libxml2.bin
            pkgs.xmlstarlet
            pkgs.gnugrep
          ]
        }
    '';
    meta.mainProgram = "soap";
  };

  ngit =
    let
      version = "2.6.2";
      src = pkgs.fetchCrate {
        pname = "ngit";
        inherit version;
        hash = "sha256-SxPYYgfPf13GxFGdECAMh08J9vfGxIEXhIc28AbWJDc=";
      };
    in
    pkgs.rustPlatform.buildRustPackage {
      pname = "ngit";
      inherit version src;
      cargoLock.lockFile = "${src}/Cargo.lock";
      nativeBuildInputs = [ pkgs.pkg-config ];
      buildInputs = [
        pkgs.libgit2
        pkgs.openssl
      ];
      doCheck = false;
      meta.mainProgram = "ngit";
    };

  # Lets the back side button drag windows like Mod+LMB, which niri hardcodes
  # and can't bind from config.
  niri = pkgs.niri.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ../../patches/niri-side-button-drag.patch ];
  });

  # Built for every system (unlike the x86_64-only packages above): it's how
  # a new host gets `nur` before home-manager is applied (`nix run .#pnu`).
  mkPnu =
    pkgs:
    pkgs.writeShellApplication {
      name = "pnu";
      runtimeInputs = [ pkgs.nushell ];
      text = ''
        CONFIG_DIR="''${XDG_CONFIG_HOME:-$HOME/.config}/nushell"
        CONFIG="$CONFIG_DIR/config.nu"
        ENV_CONFIG="$CONFIG_DIR/env.nu"
        SCRIPT="$PWD/scripts/nur.nu"

        TMP=$(mktemp --suffix=.nu)
        trap 'rm -f "$TMP"' EXIT

        # A fresh machine has no nushell config until home-manager is applied.
        : > "$TMP"
        if [ -f "$CONFIG" ]; then
          printf 'source "%s"\n' "$CONFIG" >> "$TMP"
        fi
        if [ -f "$SCRIPT" ]; then
          printf 'overlay use "%s"\n' "$SCRIPT" >> "$TMP"
        fi

        ENV_ARGS=()
        if [ -f "$ENV_CONFIG" ]; then
          ENV_ARGS=(--env-config "$ENV_CONFIG")
        fi

        exec nu "''${ENV_ARGS[@]}" --config "$TMP" "$@"
      '';
    };

  # Doccupine (https://doccupine.com): turns a folder of MDX into a Next.js
  # docs site. Not in nixpkgs. At runtime it scaffolds a Next.js app and
  # installs that app's dependencies with pnpm, so node and pnpm are put on
  # its PATH. Used by `features.documentation` and `nur site`. x86_64-only:
  # pnpm fetches only the build platform's native deps (sharp, next-swc), so
  # the pnpmDeps hash is per-platform.
  doccupine = pkgs.stdenv.mkDerivation (finalAttrs: {
    pname = "doccupine";
    version = "0.1.6";
    src = pkgs.fetchFromGitHub {
      owner = "doccupine";
      repo = "cli";
      tag = "v${finalAttrs.version}";
      hash = "sha256-RTw7z+oqjUbVbwdZCnCD9WKB2GRfpSH4W6uC9E7RHDg=";
    };
    pnpmDeps = pkgs.fetchPnpmDeps {
      inherit (finalAttrs) pname version src;
      pnpm = pkgs.pnpm_12;
      fetcherVersion = 5;
      hash = "sha256-bWyNiOxaHuLrEddwumHv3VGu6lTaF+faJGd7N6aop5A=";
    };
    nativeBuildInputs = [
      pkgs.makeWrapper
      pkgs.nodejs_24
      pkgs.pnpm_12
      pkgs.pnpmConfigHook
    ];
    buildPhase = ''
      runHook preBuild
      pnpm exec tsc
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      pnpm prune --prod --ignore-scripts
      mkdir -p $out/lib/doccupine $out/bin
      cp -r package.json dist node_modules $out/lib/doccupine/
      makeWrapper ${pkgs.lib.getExe pkgs.nodejs_24} $out/bin/doccupine \
        --add-flags $out/lib/doccupine/dist/index.js \
        --prefix PATH : ${
          pkgs.lib.makeBinPath [
            pkgs.nodejs_24
            pkgs.pnpm_12
          ]
        } \
        --set-default NEXT_TELEMETRY_DISABLED 1
      runHook postInstall
    '';
    meta.mainProgram = "doccupine";
  });

in
{
  perSystem =
    { pkgs, system, ... }:
    {
      packages = {
        pnu = mkPnu pkgs;
      }
      // (
        if system == "x86_64-linux" then
          {
            inherit
              caldera-amp
              caldera-music
              doccupine
              jake
              ngit
              niri
              soap-cli
              ;
          }
        else
          { }
      );
    };
}
