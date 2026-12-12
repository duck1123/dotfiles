{

  homeManager =
    { config, pkgs, ... }:
    {
      home.packages = with pkgs; [
        # vcluster
        # virtualbox
      ];
    };

  nixos =
    { config, ... }:
    let
      inherit (config.host.identity) username;
    in
    {
      users = {
        extraGroups.vboxusers.members = [ username ];
        users.${username}.extraGroups = [ "libvirtd" ];
      };

      virtualisation.virtualbox.host = {
        addNetworkInterface = false;
        enable = true;
        enableExtensionPack = true;
        enableKvm = true;
      };
    };
}
