{ ... }:

{
  # accompaniment-of-shadows advertises 192.168.5.0/24, and sower is on that
  # subnet. If sower accepts the route, it sends its LAN replies through
  # Tailscale, and connections from other LAN hosts time out.
  services.tailscale.extraSetFlags = [ "--accept-routes=false" ];
}
