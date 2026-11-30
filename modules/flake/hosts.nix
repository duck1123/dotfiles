# Registry for `hosts.<name>`, loaded from ../../hosts by ./registries.nix.
#
# `info` is the host's JSON-friendly summary, published as
# `inputs.self.hostInfo` and written to ~/.config/dotfiles/hosts.json by
# `modules.homeManager.host-info` (read by nushell/modules/hosts_module.nu).
# Its fields default to `defaultInfo` below; a host file can override or add
# any of them with `info.<field> = ...`.
#
# A host file holds the host's data (the `hostSubmodule` options: features,
# environments, identity, ...) plus its own modules:
#
#   modules.homeManager  -> modules.homeManager.<name> + homeConfigurations
#                           (unless `home-manager.embedded`)
#   modules.nixos        -> modules.nixos.<name> + nixosConfigurations (when
#                           `nixos.enable`)
#
# A NixOS host with a home-manager module gets its home into the system
# closure, so whatever builds the system (Crystal Forge) builds and caches the
# home too: a standalone host pins its homeConfigurations activation package
# (`system.extraDependencies`; activation stays `nur switch home`), and a
# `home-manager.embedded` host runs it through the home-manager NixOS module,
# so a NixOS switch activates it as well.
#
# The generated nixos/home-manager configurations set `host =
# config.hosts.<name>`; anything else importing modules.<class>.<name> must set
# it itself. The modules are published as-is (not wrapped), so merge order
# matches a module written directly in flake.modules. The data is
# evaluated once here and published as `inputs.self.hosts`; generic modules see
# it read-only as `config.hosts` (modules/options/hosts-options.nix).
{
  config,
  inputs,
  lib,
  ...
}:
let
  inherit (lib) mkOption types;
  cfg = config.hosts;

  hostSubmodule = config.flake.types.generic.hostSubmodule { inherit inputs lib; };

  # Options that only exist in the registry, stripped from the published data.
  registryOnly = [
    "homeConfigurationName"
    "info"
    "modules"
  ];

  # A feature counts as enabled when its `enable` is set, or (for features with
  # a custom option like kubernetes) any direct sub-option's `enable` is.
  isEnabled =
    feature:
    feature.enable or false
    || lib.any (v: lib.isAttrs v && (v.enable or false) == true) (builtins.attrValues feature);

  # What gets recorded about each host. Keep it JSON-serialisable: no paths
  # (they'd be copied to the store) or functions.
  defaultInfo = host: {
    inherit (host) hostname name system;
    user = host.identity.username;
    nixos = host.nixos.enable;
    android = host.android.enable;
    environments = {
      inherit (host.environments) primary;
      used = inputs.self.lib.environments.usedBy host.environments;
    };
    features = builtins.attrNames (lib.filterAttrs (_: isEnabled) host.features);
    # Name to reach the host by (ssh, `nur --host`).
    sshHost = host.hostname;
    # Flake attributes built for the host, or null.
    homeConfiguration =
      if host.modules.homeManager != null && !host.home-manager.embedded then
        host.homeConfigurationName
      else
        null;
    # home-manager runs inside the NixOS config: `nur switch os` activates it.
    homeManagerEmbedded = host.home-manager.embedded;
    nixosConfiguration =
      if host.modules.nixos != null && host.nixos.enable then host.hostname else null;
  };

  registryModule =
    { name, config, ... }:
    {
      options = {
        modules = {
          homeManager = mkOption {
            type = types.nullOr types.raw;
            default = null;
            description = "home-manager module for this host.";
          };

          nixos = mkOption {
            type = types.nullOr types.raw;
            default = null;
            description = "NixOS module for this host.";
          };
        };

        info = mkOption {
          type = types.attrsOf types.anything;
          description = "JSON summary of the host (see `defaultInfo`).";
        };

        homeConfigurationName = mkOption {
          type = types.str;
          default = "${config.identity.username}@${config.hostname}";
          description = "Attribute name under `homeConfigurations`.";
        };
      };

      config = {
        hostname = lib.mkDefault name;
        name = lib.mkDefault config.hostname;
        info = lib.mapAttrs (_: lib.mkDefault) (defaultInfo config);
      };
    };

  registryType = types.submoduleWith {
    modules = hostSubmodule.getSubModules ++ [ registryModule ];
    shorthandOnlyDefinesConfig = true;
  };

  withModule = class: lib.filterAttrs (_: host: host.modules.${class} != null) cfg;

  # Points `host` at the host's published data.
  setHost =
    name:
    { config, ... }:
    {
      host = config.hosts.${name};
    };

  # Suffixes the generation's derivation name with the hostname, so builds of
  # several hosts (`nur build --all`) tell their home-manager-generation apart.
  # home-manager declares this option without an `apply`, so a second
  # declaration can add one.
  nameGeneration =
    name:
    { lib, ... }:
    {
      options.home.activationPackage = lib.mkOption {
        apply = pkg: pkg.overrideAttrs { name = "home-manager-generation-${name}"; };
      };
    };

  # The home-manager modules of a host's home, standalone or embedded.
  homeModules = name: [
    inputs.self.modules.homeManager.base
    inputs.self.modules.homeManager.${name}
    (setHost name)
    (nameGeneration name)
  ];

  # Puts the host's home into its NixOS system closure (see the top comment).
  nixosHome =
    name: host:
    if host.modules.homeManager == null then
      { }
    else if host.home-manager.embedded then
      {
        home-manager = {
          useGlobalPkgs = true;
          useUserPackages = true;
          # Like the `-b backup.<ts>` of `nur switch home`, but fixed, so
          # replace an older backup instead of failing on it.
          backupFileExtension = "hm-backup";
          overwriteBackup = true;
          extraSpecialArgs = { inherit inputs; };
          users.${host.identity.username} = {
            imports = homeModules name;
            # It sets `nixpkgs.overlays`, which useGlobalPkgs forbids; the
            # NixOS stylix applies the same overlays to the global pkgs.
            stylix.overlays.enable = false;
          };
        };
        # homeManager.base imports stylix's home module itself.
        stylix.homeManagerIntegration.autoImport = false;
      }
    else
      {
        system.extraDependencies = [
          inputs.self.homeConfigurations.${host.homeConfigurationName}.activationPackage
        ];
      };

  pkgsFor = lib.genAttrs config.systems (
    system:
    import inputs.nixpkgs {
      inherit system;
      config.allowUnfree = true;
    }
  );
in
{
  options.hosts = mkOption {
    type = types.attrsOf registryType;
    default = { };
    description = "Host registry (see hosts/).";
  };

  config.flake = {
    hosts = lib.mapAttrs (_: host: removeAttrs host registryOnly) cfg;
    hostInfo = lib.mapAttrs (_: host: host.info) cfg;

    modules = {
      homeManager = lib.mapAttrs (_: host: host.modules.homeManager) (withModule "homeManager") // {
        # Every host's `info`, for nushell (hosts_module.nu) and other tools.
        # Imported by homeManager.base.
        host-info =
          { config, inputs, ... }:
          {
            xdg.configFile."dotfiles/hosts.json".text = builtins.toJSON {
              current = config.host.hostname;
              hosts = builtins.attrValues inputs.self.hostInfo;
            };
          };
      };
      nixos = lib.mapAttrs (_: host: host.modules.nixos) (withModule "nixos");
    };

    nixosConfigurations = lib.mapAttrs (
      name: host:
      (inputs.self.lib.mk-os.mkNixos host.system "nixos" name).extendModules {
        modules = [
          (setHost name)
          (nixosHome name host)
        ];
      }
    ) (lib.filterAttrs (_: host: host.nixos.enable) (withModule "nixos"));

    homeConfigurations =
      lib.mapAttrs'
        (
          name: host:
          lib.nameValuePair host.homeConfigurationName (
            inputs.home-manager.lib.homeManagerConfiguration {
              pkgs = pkgsFor.${host.system};
              extraSpecialArgs = {
                inherit inputs;
                pkgs = pkgsFor.${host.system};
              };
              modules = homeModules name;
            }
          )
        )
        (
          lib.filterAttrs (
            name: host:
            lib.throwIf (
              host.home-manager.embedded && !host.nixos.enable
            ) "hosts.${name}: home-manager.embedded needs nixos.enable" (!host.home-manager.embedded)
          ) (withModule "homeManager")
        );
  };
}
