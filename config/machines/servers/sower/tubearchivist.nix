{ config, mkPin, ... }:

let
  media = "/mnt/tubearchivist/media";
  cache = "/mnt/tubearchivist/cache";
in
{
  fileSystems."/mnt/tubearchivist/media" = {
    device = "192.168.5.6:/mnt/tank/app-data/tube-archivist/media";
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

  fileSystems."/mnt/tubearchivist/cache" = {
    device = "192.168.5.6:/mnt/tank/app-data/tube-archivist/cache";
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

  # The containers reach each other on tubearchivist-br. Do not publish the
  # ES or redis ports. A docker port mapping bypasses the NixOS firewall.
  virtualisation.oci-containers.containers = {
    tubearchivist = mkPin {
      image = "bbilly1/tubearchivist:v0.6.1";
      imageDigest = "sha256:f316baf5263588f47f63343e9145c59c59c1b37489249c2c303f5ea8c430a9e6";
      sha256 = "sha256-h1+ehS4kQxVWVbIhJ+oJ4c2Yq/ngufogCBOfFtcuIYY=";

      # Only nginx on this host uses the port.
      ports = [ "127.0.0.1:8000:8000" ];

      volumes = [
        "${media}:/youtube"
        "${cache}:/cache"
      ];

      environment = {
        ES_URL = "http://archivist-es:9200";
        REDIS_CON = "redis://archivist-redis:6379";
        TA_HOST = "http://tubearchivist.service.home.arpa";
        TA_USERNAME = "solomon";
        TA_PASSWORD = "hunter2";
        ELASTIC_PASSWORD = "hunter2";
        TZ = "America/Los_Angeles";
      };

      # Run as the owner of the TrueNAS media and cache datasets. The files on
      # them already have this owner, so no chown is necessary.
      user = "1004:1006";

      dependsOn = [ "archivist-es" "archivist-redis" ];

      extraOptions = [
        "--network=tubearchivist-br"
      ];
      autoStart = true;
    };

    archivist-es = mkPin {
      image = "bbilly1/tubearchivist-es:9.5.5";
      imageDigest = "sha256:9513a22cd332402cb6fd6ef69844f4f78717190ba9e2e08cb72b3288839d84fa";
      sha256 = "sha256-4lW5/75v01Kz8LlVZ5A60uvC/Nufsr3p5F6fH+K+YJU=";

      environment = {
        ELASTIC_PASSWORD = "hunter2";
        ES_JAVA_OPTS = "-Xms512m -Xmx512m";
        "xpack.security.enabled" = "true";
        "discovery.type" = "single-node";
        "path.repo" = "/usr/share/elasticsearch/data/snapshot";
      };

      volumes = [
        "es:/usr/share/elasticsearch/data"
      ];

      extraOptions = [
        "--network=tubearchivist-br"
      ];

      autoStart = true;
    };

    archivist-redis = mkPin {
      image = "redis:8.10.5";
      imageDigest = "sha256:184618d4c643e37e052b8a9903bf90f183ff31bd0d3e47ca990a33e219362dd0";
      sha256 = "sha256-aZGz1GK+Xgr4nJNjrkpy6EONT3ereQ9uyrKt8FouhKo=";

      volumes = [
        "es:/usr/share/elasticsearch/data"
      ];

      #dependsOn = [ "archivist-es" ];

      extraOptions = [
        "--network=tubearchivist-br"
      ];

      autoStart = true;
    };

  };

  systemd.services.init-tubearchivist-bridge = {
    description = "Create the network bridge for tubearchivist.";
    after = [ "network.target" ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig.Type = "oneshot";
    script =
      let dockercli = "${config.virtualisation.docker.package}/bin/docker";
      in ''
        # Put a true at the end to prevent getting non-zero return code, which will
        # crash the whole service.
        check=$(${dockercli} network ls | grep "tubearchivist-br" || true)
        if [ -z "$check" ]; then
          ${dockercli} network create tubearchivist-br
        else
          echo "tubearchivist-br already exists in docker"
        fi
      '';
  };

  services.nginx.virtualHosts."tubearchivist.service.home.arpa" = {
    locations."/".proxyPass = "http://127.0.0.1:8000";
  };
}
