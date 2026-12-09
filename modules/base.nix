_: {
  flake.modules = {
    homeManager.base =
      {
        config,
        inputs,
        lib,
        ...
      }:
      let
        inherit (inputs.self.modules) generic homeManager;
      in
      {
        imports = [
          homeManager.state-version
          homeManager.host-info
          homeManager.emacs-parts
          generic.options
          # Options only; features/dms.nix turns it on.
          inputs.dms.homeModules.dank-material-shell
          # Options only; features/polaris.nix turns it on.
          inputs.polaris.homeModules.polaris
          inputs.stylix.homeModules.stylix
          inputs.zen-browser.homeModules.beta
        ]
        # Every feature registered via `features.<name>` (see modules/flake/features.nix)
        # and environment via `environments.<name>` (see modules/flake/environments.nix)
        ++ builtins.attrValues homeManager.features
        ++ builtins.attrValues homeManager.environments;

        gtk.gtk4.theme = lib.mkDefault config.gtk.theme;
      };

    nixos.base =
      { inputs, ... }:
      let
        inherit (inputs.self.modules) generic nixos;
      in
      {
        imports = [
          nixos.state-version
          nixos.boot
          nixos.i18n
          nixos.nix-attic
          nixos.sddm
          nixos.specialisations
          nixos.users
          generic.options
          # Options only; features/crystal-forge.nix turns it on.
          inputs.crystal-forge.nixosModules.crystal-forge
          inputs.home-manager.nixosModules.home-manager
          # Options only; features/polaris.nix turns it on. It disables
          # nixpkgs' unrelated Polaris music-server module, which uses the
          # same services.polaris name.
          inputs.polaris.nixosModules.polaris
          inputs.sddm-sugar-candy-nix.nixosModules.default
          inputs.sops-nix.nixosModules.sops
          inputs.stylix.nixosModules.stylix
        ]
        ++ builtins.attrValues nixos.features;
      };
  };
}
