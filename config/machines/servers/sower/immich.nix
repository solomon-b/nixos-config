{ config, pkgs, lib, inputs, ... }:

let
  dbHostname = "192.168.5.105"; # accompaniment-of-shadows
  dbUsername = "immich";
  dbPassword = "immich";
  dbDatabaseName = "immich";

  redisHostname = "192.168.5.105"; # accompaniment-of-shadows
  redisPassword = "hunter2";
  photosLocation = "/mnt/immich";

  typesenseApiKey = "abcxyz123";
  # The Immich database is at 4.x, and 26.11 has 3.x. Use Immich and its module
  # from unstable. Remove this when the stable channel has Immich 4.x.
  unstable-pkgs = inputs.unstable.legacyPackages.${pkgs.stdenv.hostPlatform.system};
in
{
  disabledModules = [ "services/web-apps/immich.nix" ];
  imports = [ "${inputs.unstable}/nixos/modules/services/web-apps/immich.nix" ];

  fileSystems."/mnt/immich" = {
    device = "192.168.5.6:/mnt/tank/app-data/immich";
    fsType = "nfs";
    options = [
      "defaults" # → rw,suid,dev,exec,auto,nouser,async
      "vers=3" # force NFSv3
      "proto=tcp" # use TCP transport
      "intr" # allow signals (Ctrl-C) to interrupt
      "timeo=30" # initial timeout = 3 s (30 deciseconds)
      "retrans=3" # retry only 3 times (~9 s total)
      "_netdev" # wait for network before mounting
    ];
  };

  services.immich = {
    enable = true;
    package = unstable-pkgs.immich;
    machine-learning.enable = true;

    database = {
      enable = false;
      createDB = false;
      host = dbHostname;
      port = 5432;
      user = dbUsername;
      name = dbDatabaseName;
    };

    redis = {
      # Note: see above WRT to `database.enable`.
      enable = false;
      host = redisHostname;
    };

    secretsFile = config.sops.secrets.immich-postgres-password.path;

    environment = {
      IMMICH_LOG_LEVEL = "log";
      # Redis
      REDIS_HOSTNAME = redisHostname;
      REDIS_PASSWORD = redisPassword;

      # Upload path
      # UPLOAD_LOCATION = photosLocation;
    };

    mediaLocation = photosLocation;
    settings.server.externalDomain = "http://immich.service.home.arpa";
    settings.newVersionCheck.enabled = true;
  };

  systemd.services.immich-server = {
    serviceConfig = {
      SupplementaryGroups = [ "immich-nfs" ];
    };
  };

  users.groups.immich-nfs = {
    gid = 1007;
  };

  services.nginx.virtualHosts."immich.service.home.arpa" = {
    locations."/" = {
      proxyPass = "http://localhost:2283";
      extraConfig = ''
        client_max_body_size 0;
        proxy_max_temp_file_size 96384m;
      '';
    };
  };

  sops.secrets = {
    immich-postgres-password = { };
  };
}
