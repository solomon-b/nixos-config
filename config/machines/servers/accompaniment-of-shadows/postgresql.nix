# PostgreSQL Service
{ config, pkgs, lib, ... }:

{
  # Mount PostgreSQL data from NFS
  fileSystems."/mnt/postgresql-17" = {
    device = "192.168.5.6:/mnt/tank/postgresql-17";
    fsType = "nfs";
    options = [
      "defaults" # → rw,suid,dev,exec,auto,nouser,async
      "vers=3" # force NFSv3
      "proto=tcp" # use TCP transport
      # Keep the default timeo and retrans. With timeo=30,retrans=3 the mount
      # gave up after 15 s on a slow NAS at boot, and PostgreSQL never started.
      "_netdev" # wait for network before mounting
    ];
  };

  services.postgresql = {
    enable = true;
    dataDir = "/mnt/postgresql-17/data";
    enableTCPIP = true;
    extraPlugins = with pkgs.postgresql_17.pkgs; [ pgvector vectorchord ];
    package = pkgs.postgresql_17;

    settings = {
      shared_preload_libraries = "vchord.so";
    };

    ensureDatabases = [
      "tt_rss"
      "planka"
      "immich"
      "hass"
      "irrigation"
    ];

    ensureUsers = [
      {
        name = "tt_rss";
        ensureDBOwnership = true;
      }
      {
        name = "planka_admin";
      }
      {
        name = "immich";
        ensureDBOwnership = true;
      }
      {
        name = "hass";
        ensureDBOwnership = true;
      }
      {
        name = "irrigation";
        ensureDBOwnership = true;
      }
    ];

    authentication = ''
      # Local connections from accompaniment-of-shadows services
      host tt_rss tt_rss 127.0.0.1/32 md5
      host tt_rss tt_rss localhost md5
      host planka planka_admin 127.0.0.1/32 md5
      host planka planka_admin localhost md5
      host hass hass 127.0.0.1/32 md5
      host hass hass localhost md5

      # Remote connections from sower (Immich, Home Assistant)
      host immich immich 100.80.98.4/32 md5
      host immich immich 192.168.5.7/32 md5
      host immich immich 192.168.1.131/32 md5
      host immich immich sower md5

      host hass hass 100.80.98.4/32 md5
      host hass hass 192.168.5.7/32 md5
      host hass hass sower md5

      host irrigation irrigation 100.80.98.4/32 md5
      host irrigation irrigation 192.168.5.7/32 md5
      host irrigation irrigation sower md5

      # Admin access from personal computers.
      # Tailscale addresses churn, so match on MagicDNS names instead. A bare
      # hostname never matches, because PostgreSQL compares against the full
      # name from the reverse lookup, which is the MagicDNS FQDN.
      host all all nightshade.tail6e646.ts.net md5
      host all all voice-of-evening.tail6e646.ts.net md5
      host all all lorean.tail6e646.ts.net md5
      host all all 192.168.5.7/32 md5
    '';
  };

  # A TrueNAS Cloud Sync task uploads this directory to Backblaze. Upload the
  # dumps, not dataDir. A file copy of a live data directory may not start.
  services.postgresqlBackup = {
    enable = true;
    backupAll = true;
    location = "/mnt/postgresql-17/backup";
    compression = "zstd";
    startAt = "*-*-* 03:30:00";
  };

  networking.firewall.allowedTCPPorts = [ 5432 ];
}
