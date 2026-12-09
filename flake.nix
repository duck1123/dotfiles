{
  description = "Duck's system configuration";

  nixConfig = {
    allow-import-from-derivation = true;
    extra-experimental-features = "nix-command flakes";
    extra-substituters = [
      "https://duck1123.cachix.org"
      "https://look.cachix.org"
      "https://nix-community.cachix.org"
    ];
    extra-trusted-public-keys = [
      "duck1123.cachix.org-1:Cj3r3BH7Xuy0zFWy8V/VIB3F7+Gi1m9HB302E9UGV3E="
      "look.cachix.org-1:8elPCeSVBzlDZXqIRKBK9GyLIK/Hoe1xiWZF0ir7uX4="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
  };

  inputs = {
    attic = {
      inputs = {
        flake-compat.follows = "flake-compat";
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:zhaofengli/attic";
    };

    # Crystal Forge (features/crystal-forge.nix). Deliberately not following
    # our nixpkgs: it's a crane/Rust build pinned to its own release branch,
    # with no public binary cache, so it's built locally either way and its
    # own lock is the combination upstream tests.
    crystal-forge.url = "gitlab:crystal-forge/crystal-forge/dev";

    # Dux Modular Shell (DMS), the Quickshell bar/shell behind features/dms.nix.
    dms = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:duxlabs-dev/dux-shell/stable";
    };

    flake-compat.url = "github:edolstra/flake-compat";

    flake-parts = {
      inputs.nixpkgs-lib.follows = "nixpkgs-lib";
      url = "github:hercules-ci/flake-parts";
    };

    flake-utils = {
      inputs.systems.follows = "systems";
      url = "github:numtide/flake-utils";
    };

    home-manager = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:nix-community/home-manager";
    };

    hyprland = {
      inputs = {
        nixpkgs.follows = "nixpkgs";
        pre-commit-hooks.follows = "pre-commit-hooks";
        systems.follows = "systems";
      };
      url = "github:hyprwm/Hyprland";
    };

    import-tree.url = "github:vic/import-tree";

    # Deliberately not following our nixpkgs: Look pins its own rust toolchain
    # via rust-overlay, and keeping its lock intact is what lets the build come
    # from look.cachix.org instead of compiling from source.
    look.url = "github:kunkka19xx/look";

    # nixkube (formerly nix-csi), the CSI driver behind the "no Dockerfile"
    # pattern; consumed by appTemplates/nix-csi.nix.
    # Not a flake in practice: default.nix takes its sources from the nixidae
    # umbrella revision named in its own nix/umbrella.rev, which is what keeps
    # its store paths identical to the ones upstream CI pushes to
    # nixkube.cachix.org. Pinned by rev because upstream churns heavily; bump
    # it on purpose and check `nix build
    # .#nixidyEnvs.x86_64-linux.dev.activationPackage --impure` plus the
    # rendered dev/nix-csi manifests (see
    # modules/kubernetes/docs/nix-csi-and-binary-cache.md).
    nixkube = {
      flake = false;
      url = "github:Lillecarl/nixkube/3f618b46feb37f01aac048033fc079db764097f1";
    };

    nix-kube-generators.url = "github:farcaller/nix-kube-generators";

    nixhelm = {
      inputs = {
        flake-utils.follows = "flake-utils";
        nix-kube-generators.follows = "nix-kube-generators";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:farcaller/nixhelm";
    };

    nixidy = {
      inputs = {
        flake-utils.follows = "flake-utils";
        nix-kube-generators.follows = "nix-kube-generators";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:arnarg/nixidy";
    };

    nixos-wsl = {
      inputs = {
        flake-compat.follows = "flake-compat";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:nix-community/NixOS-WSL";
    };

    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    # Kernel source for hosts with the `vr` feature. Its amdgpu patch means the
    # kernel has to be compiled locally (~2h), so it's pinned by rev to keep
    # `nix flake update` from triggering a rebuild. Bump the rev on purpose.
    nixpkgs-kernel.url = "github:nixos/nixpkgs/e554fab72f81915600f3f449b786fd9af40439a5";

    nixpkgs-lib.url = "github:nix-community/nixpkgs.lib";

    # Polaris game-stream host (features/polaris.nix). git+https with
    # submodules=1 because the github: shorthand skips the third-party
    # submodules the build needs. Pinned to a release tag; bump it on purpose.
    polaris = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "git+https://github.com/papi-ux/polaris?ref=refs/tags/v1.5.0&submodules=1";
    };

    nur = {
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:nix-community/NUR";
    };

    nur-taskrunner = {
      inputs = {
        flake-utils.follows = "flake-utils";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:duck1123/nur";
    };

    pre-commit-hooks = {
      inputs = {
        flake-compat.follows = "flake-compat";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:cachix/git-hooks.nix";
    };

    sddm-sugar-candy-nix = {
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
      };
      url = "gitlab:Zhaith-Izaliel/sddm-sugar-candy-nix";
    };

    sops-nix = {
      inputs.nixpkgs.follows = "nixpkgs";
      url = "github:Mic92/sops-nix";
    };

    stylix = {
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
        nur.follows = "nur";
        systems.follows = "systems";
      };
      url = "github:danth/stylix";
    };

    systems.url = "github:nix-systems/default";

    zen-browser = {
      inputs = {
        home-manager.follows = "home-manager";
        nixpkgs.follows = "nixpkgs";
      };
      url = "github:0xc000022070/zen-browser-flake";
    };
  };

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./modules);
}
