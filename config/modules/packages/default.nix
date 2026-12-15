{ pkgs, ... }:

{
  server-cli-tools = with pkgs; [
    btop
    dysk
    fd
    fzf
    gum
    jq
    ripgrep
    sqlite
    sysz
    tmux
    tree
    unzip
    wget

    # Editors
    vim-full

    # Custom scripts
    (pkgs.writeShellApplication {
      name = "zfs-status";
      runtimeInputs = with pkgs; [ zfs openssh systemd coreutils gum ];
      text = ''
        # Set default environment variables
        export ZFS_STATUS_DEST_HOST=''${ZFS_STATUS_DEST_HOST:-"sandra-voi.home.arpa"}
        export ZFS_STATUS_DEST_USER=''${ZFS_STATUS_DEST_USER:-"solomon"}
        export ZFS_STATUS_DEST_BASE=''${ZFS_STATUS_DEST_BASE:-"tank/system-snapshots"}

        ${builtins.readFile ../../../scripts/zfs-status.sh}
      '';
    })
  ];

  pc-cli-tools = with pkgs; [
    # General
    btop
    dysk
    fd
    fzf
    gum
    ispell
    jq
    nix-search
    postgresql
    ranger
    ripgrep
    sqlite
    sysz
    tmux
    tree
    udiskie
    unzip
    wget

    # AI
    claude-code
    worktrunk

    # Editors
    vim-full

    # File Management
    filezilla

    # Document Processing
    pandoc
    texlive.combined.scheme-full
    poppler-utils

    # Desktop Environment Utilities
    xclip
    xdotool
    xorg.xkill
    brightnessctl
    libnotify
    #xlayoutdisplay
    wmctrl

    # Media Tools
    scrot

    # Desktop Secrets
    pinentry-gtk2
    # TODO: Remove pass when the passage migration is complete.
    # lowPrio lets the passmenu wrapper in ui/dmenu win.
    (lib.lowPrio pass)
    passage
    # age-keygen -pq makes the post-quantum passage identity.
    age

    # Custom scripts
    (pkgs.writeShellApplication {
      name = "zfs-status";
      runtimeInputs = with pkgs; [ zfs openssh systemd coreutils gum ];
      text = ''
        # Set default environment variables
        export ZFS_STATUS_DEST_HOST=''${ZFS_STATUS_DEST_HOST:-"sandra-voi.home.arpa"}
        export ZFS_STATUS_DEST_USER=''${ZFS_STATUS_DEST_USER:-"solomon"}
        export ZFS_STATUS_DEST_BASE=''${ZFS_STATUS_DEST_BASE:-"tank/system-snapshots"}

        ${builtins.readFile ../../../scripts/zfs-status.sh}
      '';
    })
  ];

  gui-applications = with pkgs; [
    # Web Browsers
    firefox
    google-chrome
    # surf

    # Chat/Communication
    discord
    signal-desktop
    slack
    telegram-desktop
    zoom-us

    # Media
    feh
    pavucontrol
    picard
    vlc
    zathura

    # Remote Desktop
    tigervnc

    # Misc Graphical Tools
    zotero

    # Emulation
    wineWowPackages.stable
    winetricks

    # Electronics
        (pkgs.writeShellScriptBin "ltspice" ''
      wine ~/.wine/drive_c/Program\ Files/LTspice/LTspice.exe "$@"
    '')
  ];

  development = with pkgs; [
    # Editors
    vscodium

    # CAD
    kicad
  ];
}
