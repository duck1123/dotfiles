_: {
  flake.types.generic.home-manager-submodule =
    { lib, ... }:
    with lib;
    types.submodule {
      options = {
        enable = mkOption {
          type = types.bool;
          default = false;
          description = "Enable home-manager configuration";
        };

        embedded = mkOption {
          type = types.bool;
          default = false;
          description = ''
            Run the host's home-manager config inside its NixOS config (the
            home-manager NixOS module) instead of standalone, so a NixOS
            switch (`nur switch os`, or a Crystal Forge deploy) activates it
            too. The host then has no `homeConfigurations` entry. Needs
            `nixos.enable`.
          '';
        };
      };
    };
}
