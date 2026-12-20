{ config, secrets, ... }:
{
  services.prowlarr = {
    databaseTarget = "postgresql";
    database = {
      enable = true;
      name = "prowlarr-main";
    };

    apiKey = secrets.prowlarr.key;
    hostAffinity = "edgenix";
    image = "linuxserver/prowlarr:3.1.0.5799-ls173";

    ingressProvider = "traefik-lan";
    ingress.tls.enable = true;
    homepage.group = "Arr";

    vpn.enable = false;
  };
}
