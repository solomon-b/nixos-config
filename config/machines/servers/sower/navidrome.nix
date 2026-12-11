{ ... }:

{
  services.navidrome = {
    enable = true;
    settings =
      {
        # Listen on all interfaces. A tailnet client can then use the port
        # directly, without the home.arpa name. The firewall keeps the port
        # closed on the LAN.
        Address = "0.0.0.0";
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
