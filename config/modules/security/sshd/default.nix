{ pkgs, lib, config, ... }:
{
  services.openssh = {
    enable = true;
    settings.PasswordAuthentication = false;
    extraConfig = "PermitUserEnvironment yes";
    # The default also has RSA and ed25519 keys, which are not post-quantum.
    hostKeys = [
      { type = "mldsa44-ed25519"; path = "/etc/ssh/ssh_host_mldsa44_ed25519_key"; }
    ];
  };

  programs.ssh.startAgent = true;
  # GNOME Keyring enables this agent by default. Only one SSH agent can run.
  services.gnome.gcr-ssh-agent.enable = false;

  services.sshd.enable = true;

  programs.ssh.knownHosts = lib.mapAttrs (_: publicKey: { inherit publicKey; }) (import ./host-keys.nix);

  primary-user.openssh.authorizedKeys.keys = import ./public-keys.nix;
  users.users.root.openssh.authorizedKeys.keys = import ./public-keys.nix;
}
