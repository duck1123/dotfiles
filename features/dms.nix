{
  description = "Dux Modular Shell (DMS) bar, a drop-in alternative to wayle";

  # https://duxlabs.dev/docs/dms/nixos-flake
  # Swap it in on a host with `wayle.enable = false; dms.enable = true;`.
  # Environments still list wayle, so this only turns on by hand.
  homeManager =
    {
      config,
      inputs,
      lib,
      ...
    }:
    let
      # The environments that want a bar are the ones that pull in wayle; DMS
      # takes that slot, so its service is limited to the same sessions.
      desktops = inputs.self.lib.environments.desktopsFor config.host "wayle";
      batteryEnabled = (config.host.features.battery or { enable = false; }).enable;
    in
    {
      systemd.user.services.dms.Unit.ConditionEnvironment = lib.mkIf (desktops != [ ]) (
        [ "WAYLAND_DISPLAY" ] ++ map (desktop: "|XDG_CURRENT_DESKTOP=${desktop}") desktops
      );

      programs.dank-material-shell = {
        enable = true;
        systemd.enable = true;

        # Written to ~/.config/dms/settings.json, which makes it read-only:
        # changes made in the DMS settings UI won't save. Keys left out fall
        # back to DMS defaults (`dms ipc call settings dump` shows them all).
        settings = {
          clockFormat = "12h";
          showSeconds = true;
          useFahrenheit = false;

          # Mirrors the wayle layout. The control center button stands in for
          # wayle's network, bluetooth, microphone and volume modules. There's
          # no netstat widget, and the Trilium quick-capture button would
          # need a DMS plugin.
          barConfigs = [
            {
              id = "default";
              name = "Main Bar";
              enabled = true;
              position = 0;
              screenPreferences = [ "all" ];
              showOnLastDisplay = true;

              leftWidgets = [
                "launcherButton"
                "workspaceSwitcher"
                "focusedWindow"
              ];

              centerWidgets = [
                "clock"
                "weather"
                "notificationButton"
              ];

              rightWidgets = [
                "music"
                "controlCenterButton"
              ]
              ++ lib.optionals batteryEnabled [ "battery" ]
              ++ [ "systemTray" ];
            }
          ];
        };
      };
    };
}
