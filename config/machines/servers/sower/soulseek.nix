{ config, lib, pkgs, ... }:

let
  # Adds each completed download folder to the beets queue (see beets.nix).
  slskd-queue-download = pkgs.writeShellApplication {
    name = "slskd-queue-download";
    runtimeInputs = [ pkgs.jq pkgs.coreutils ];
    text = builtins.readFile ./slskd-queue-download.sh;
  };
in
{
  services.slskd = {
    enable = true;
    settings.shares.directories = [
      "/mnt/media/Music"
    ];

    settings.global.upload = {
      speed_limit = 1000;
      slots = 3;
    };

    settings.directories = {
      downloads = "/mnt/slskd/downloads";
      incomplete = "/mnt/slskd/incomplete";
    };
    settings.integrations.scripts.beets_queue = {
      on = [ "DownloadDirectoryComplete" ];
      run.executable = "${slskd-queue-download}/bin/slskd-queue-download";
    };

    domain = "soulseek.service.home.arpa";
    environmentFile = "/var/lib/slskd/env";
    # Figure out how to use SOPS secrets:
    # environmentFile = config.sops.secrets.slskd.path;
  };

  # Do not start slskd before its NFS directories are mounted.
  systemd.services.slskd.unitConfig.RequiresMountsFor = [ "/mnt/slskd" "/mnt/media" ];

  # slskd runs with ProtectSystem=strict. The event script writes here.
  systemd.services.slskd.serviceConfig.ReadWritePaths = [ "/var/lib/beets-queue" ];

  networking.firewall = {
    enable = true;
    allowedTCPPorts = [ 50300 5030 ];
  };

  fileSystems."/mnt/slskd" = {
    device = "192.168.5.6:/mnt/tank/app-data/slskd";
    fsType = "nfs";
    options = [
      "defaults" # → rw,suid,dev,exec,auto,nouser,async
      "vers=4" # force NFSv3
      "proto=tcp" # use TCP transport
      "intr" # allow signals (Ctrl-C) to interrupt
      "timeo=30" # initial timeout = 3 s (30 deciseconds)
      "retrans=3" # retry only 3 times (~9 s total)
      "_netdev" # wait for network before mounting
    ];
  };

  # sops.secrets = {
  #   slskd = { };
  # };
}
