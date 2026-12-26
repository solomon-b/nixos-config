{ lib, ... }:

let
  # Each server has two addresses. A client gets the address for the network
  # that its query came from, so names still work when Tailscale is down.
  servers = {
    accompaniment-of-shadows = {
      lan = "192.168.5.105";
      tailscale = "100.123.147.26";
      services = [
        "bazarr"
        "forgejo"
        "grafana"
        "homebox"
        "homepage"
        "lubelogger"
        "paperless"
        "planka"
        "profilarr"
        "prowlarr"
        "qbittorrent"
        "radarr"
        "sabnzbd"
        "sonarr"
        "uptime"
      ];
    };

    sower = {
      lan = "192.168.5.7";
      tailscale = "100.80.98.4";
      services = [
        "home-assistant"
        "immich"
        "jellyfin"
        "jellyseerr"
        "navidrome"
        "soulseek"
        "tubearchivist"
        "zigbee2mqtt"
      ];
    };

    caleuche = {
      lan = "192.168.5.106";
      tailscale = "100.105.77.22";
      services = [ "hermes" ];
    };
  };

  # These names have the same address on both networks. Tailscale clients reach
  # them through the subnet route.
  machines = {
    "sandra-voi.home.arpa" = "192.168.5.6";
    "apollyon" = "192.168.5.104";
  };

  machineRecords = lib.mapAttrsToList (name: address: "${address} ${name}") machines;

  serviceRecords = network:
    lib.concatMap
      (server: map (service: "${server.${network}} ${service}.service.home.arpa") server.services)
      (lib.attrValues servers);

  # The server block for the clients of one network, "lan" or "tailscale".
  serverBlock = network: ''
    .:53 {
        bind ${servers.accompaniment-of-shadows.${network}}

        cache 30
        errors
        log

        forward . 1.1.1.1 1.0.0.1 {
            except home.arpa
        }

        hosts {
            ${lib.concatStringsSep "\n        " (machineRecords ++ serviceRecords network)}

            fallthrough
        }
    }
  '';
in
{
  boot.kernel.sysctl."net.ipv4.ip_forward" = 1;

  systemd.services.coredns = {
    after = [ "tailscaled.service" ];
    wants = [ "tailscaled.service" ];

    # CoreDNS binds the Tailscale IP, which appears some time after tailscaled
    # starts. Retry until the IP exists, with no start limit.
    startLimitIntervalSec = 0;
    serviceConfig.RestartSec = 5;
  };

  services.coredns = {
    enable = true;
    config = lib.concatMapStringsSep "\n" serverBlock [ "tailscale" "lan" ];
  };
}
