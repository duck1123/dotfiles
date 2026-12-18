{ secrets, ... }:
{
  # Trial run beside sonarr/radarr/lidarr/prowlarr: nothing has been
  # cut over to it yet. HolyArrs' importer reads the old apps over their
  # APIs (read-only).
  services.holyarrs = {
    hostAffinity = "edgenix";

    ingressProvider = "traefik-lan";
    ingress.tls.enable = true;
    homepage.group = "Arr";

    # Created at first start, so the first visitor can't claim the owner
    # account. Read the password with `nur secrets edit`.
    owner = {
      name = "duck";
      password = secrets.holyarrs.ownerPassword;
    };

    nfsTarget = "nas";
    nfs.enable = true;
  };
}
