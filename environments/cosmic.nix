{
  description = "COSMIC desktop environment";
  desktopNames = [ "COSMIC" ];

  # The hosts keep their own display manager (sddm), so cosmic-greeter stays off.
  nixos = _: {
    services = {
      desktopManager.cosmic.enable = true;
      displayManager.defaultSession = "cosmic";
    };
  };
}
