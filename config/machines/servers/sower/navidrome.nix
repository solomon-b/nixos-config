{ ... }:

{
  services.navidrome = {
    enable = true;
    settings =
      {
        Address = "127.0.0.1";
        Port = 4533;
        MusicFolder = "/mnt/media/Music";
      };
  };

  # The module binds MusicFolder into the service namespace at start.
  # Without this, the bind captures the empty directory under the NFS mount.
  systemd.services.navidrome.unitConfig.RequiresMountsFor = [ "/mnt/media" ];

  services.nginx.virtualHosts."navidrome.service.home.arpa" = {
    locations."/".proxyPass = "http://localhost:4533";
  };
}
