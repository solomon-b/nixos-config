{ pkgs, lib, config, ... }:
{
  services.openssh = {
    enable = true;
    settings.PasswordAuthentication = false;
    extraConfig = "PermitUserEnvironment yes";
  };

  programs.ssh.startAgent = true;
  # GNOME Keyring enables this agent by default. Only one SSH agent can run.
  services.gnome.gcr-ssh-agent.enable = false;

  services.sshd.enable = true;

  # Clients must know these keys before the hosts remove their ed25519 host keys.
  programs.ssh.knownHosts = lib.mapAttrs (_: publicKey: { inherit publicKey; }) (import ./host-keys.nix);

  primary-user.openssh.authorizedKeys.keys = import ./public-keys.nix;
  users.users.root.openssh.authorizedKeys.keys = import ./public-keys.nix;
}
