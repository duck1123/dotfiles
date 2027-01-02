{ config, secrets, ... }:
{
  services.sabnzbd = {
    apiKey = secrets.sabnzbd.key;
    hostAffinity = "edgenix";

    homepage.group = "Download";

    ingressProvider = "traefik-lan";
    ingress.tls.enable = true;

    nfs = {
      enable = true;
      server = config.devDefaults.nasHost;
      path = "${config.devDefaults.nasBase}";
    };

    useProbes = false;

    # HolyArrs hands SABnzbd a Prowlarr link to fetch each NZB from (the old
    # arr apps upload the file itself), and the VPN proxy can't reach the LAN.
    vpn.noProxy = [ config.services.prowlarr.ingress.domain ];
  };
}
