{ config, pkgs, ... }:

{
  imports = [
    ./beets.nix
    ./hardware.nix
    #./hoogle.nix
    ./home-assistant.nix
    ./immich.nix
    ./jellyfin.nix
    #./podgrab.nix
    ./soulseek.nix
    ./navidrome.nix
    ./tailscale.nix
    ./tubearchivist.nix

    ../../../profiles/physical-machine
  ];

  nix.extraOptions = ''
    experimental-features = nix-command flakes
  '';

  environment.systemPackages = [
    pkgs.libva
    pkgs.postgresql
  ];

  primary-user.name = "solomon";

  networking = {
    hostName = "sower";
    hostId = "960855f8";
    interfaces.eno1.useDHCP = true;
    useDHCP = false;
  };

  services.nginx = {
    enable = true;

    recommendedGzipSettings = true;
    recommendedOptimisation = true;
    recommendedProxySettings = true;
  };

  # 8081 == podgrab
  # 8082 == FreshRSS
  # 8083 == Hoogle
  # 8096 == Jellyfin

  networking.firewall.allowedTCPPorts = [ 80 9002 3000];

  services.prometheus.exporters = {
    node = {
      enable = true;
      enabledCollectors = [ "systemd" ];
      port = 9002;
    };
  };

  services.log-shipper = {
    enable = true;
    lokiUrl = "http://192.168.5.105:3101";
  };

  virtualisation = {
    containers = {
      enable = true;
    };

    docker = {
      enable = true;
      storageDriver = "overlay2";
      daemon.settings.log-driver = "journald";
    };
    oci-containers.backend = "docker";
  };

  primary-user.extraGroups = [ "docker" ];
}
