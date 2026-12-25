{ config, pkgs, lib, ... }:

{
  imports = [
    ../../../../modules/home-manager/primary-user.nix
    ../../../modules/ui/claude-code/home.nix
    ../../../modules/ui/dmenu/home.nix
    ../../../modules/ui/emacs/home.nix
    ../../../modules/ui/direnv/home.nix
    ../../../modules/ui/dunst/home.nix
    ../../../modules/ui/st/home.nix
    ../../../modules/ui/starship/home.nix
    ../../../modules/ui/zsh/home.nix
    ../../../modules/ui/git/home.nix
    ../../../modules/ui/ipod-sync/home.nix
    ../../../modules/ui/ntfy/home.nix
    ../../../modules/ui/xmonad/home.nix
    ../../../modules/packages/pc-cli-tools.nix
    ../../../modules/packages/gui-applications.nix
    ../../../modules/packages/development.nix
    ./kmonad.nix
  ];

  programs.bash.enable = true;
  targets.genericLinux.enable = true;

  services.ssh-agent.enable = true;

  home.packages = with pkgs; [
    # Machine-specific packages not in the shared modules
    acpi
    curl
    xterm
    eww
    kmonad
    stix-two
    # Ubuntu has OpenSSH 8.9, which has no post-quantum key type.
    # The Ubuntu ssh_config uses a GSSAPI option that plain openssh rejects.
    openssh_gssapi
    (agda.withPackages (p: [ p._1lab p.standard-library ]))
  ];

  home.sessionVariables = {
    EDITOR = "vim";
  };

  xdg.configFile."startup.sh".text = ''
    ${pkgs.feh}/bin/feh --bg-scale ${../../../modules/ui/xserver/wallpapers/Yosemite-Color-Block.png}
  '';
}
