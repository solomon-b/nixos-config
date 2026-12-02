{ pkgs, ... }:

# beets imports each completed slskd download folder into the music library.
# slskd-queue-download.sh (in soulseek.nix) adds the folder to the queue. The
# path unit below starts the import service when the queue has files.

let
  stateDir = "/var/lib/beets";
  queueDir = "/var/lib/beets-queue";
  statusFile = "/var/lib/beets-status/import-status.tsv";
  downloadsDir = "/mnt/slskd/downloads";

  # A folder with one of these files still has an album in it. The import
  # deletes a folder that has none of them, so a missing format is lost.
  audioExts = "mp3 flac m4a ogg opus wav aac alac aiff aif ape wv wma dsf dff mpc shn tta mka";

  config = (pkgs.formats.yaml { }).generate "beets.yaml" {
    library = "${stateDir}/musiclibrary.db";
    directory = "/mnt/media/Music";

    import = {
      group_multidisc = true;
      move = true;
      write = true;
      incremental = true;
      resume = true;
      # In quiet mode, an album with no strong match stays in the downloads.
      quiet_fallback = "skip";
      # A skipped album stays out of the incremental history, so a later
      # import of it, for example after a Picard fix, is not skipped.
      incremental_skip_later = true;
      log = "${stateDir}/import.log";
    };

    paths = {
      default = "$albumartist/$album ($original_year)%aunique{}/$track $title";
      singleton = "Non-Album/$artist - $title";
      comp = "Compilations/$album ($year)/$track $title";
    };

    # beets 2.x loads MusicBrainz only as a plugin. This list replaces the
    # default, so it must name musicbrainz.
    plugins = "musicbrainz fetchart lastgenre web replaygain duplicates info missing convert unimported";

    fetchart = {
      auto = true;
      sources = [ "filesystem" "coverart" "itunes" "amazon" "albumart" ];
    };

    lastgenre = {
      auto = true;
      source = "artist";
    };

    replaygain = {
      auto = true;
      backend = "ffmpeg";
    };

    convert = {
      auto_keep = true;
      dest = "/mnt/media/IPOD";
    };

    unimported.ignore_extensions = "jpg png cue sfv nfo beets log jpeg m3u";
  };

  # Runs beet with the shared config. The lock lets only one beet process use
  # the DB at a time, for the service and for manual use.
  beets-run = pkgs.writeShellApplication {
    name = "beets-run";
    runtimeInputs = [ pkgs.beets pkgs.ffmpeg pkgs.util-linux ];
    text = ''
      export BEETSDIR=${stateDir}
      exec flock ${stateDir}/lock beet -c ${config} "$@"
    '';
  };

  # The command that solomon runs. It runs beets-run as the beets user, so the
  # DB stays owned by beets.
  beet-cli = pkgs.writeShellScriptBin "beet" ''
    exec sudo -u beets -- ${beets-run}/bin/beets-run "$@"
  '';

  import-queue = pkgs.writeShellApplication {
    name = "beets-import-queue";
    runtimeInputs = [ beets-run pkgs.coreutils pkgs.findutils ];
    text = builtins.readFile ./beets-import-queue.sh;
  };

  # Lists the download folders that still have audio, with their last import
  # result. It reads only world-readable files, so it needs no sudo.
  beets-status = pkgs.writeShellApplication {
    name = "beets-status";
    runtimeInputs = [ pkgs.coreutils pkgs.findutils pkgs.gawk ];
    text = ''
      export BEETS_STATUS_FILE=${statusFile}
      export BEETS_DOWNLOADS_DIR=${downloadsDir}
      export BEETS_AUDIO_EXTS="${audioExts}"
    '' + builtins.readFile ./beets-status.sh;
  };
in
{
  users.users.beets = {
    isSystemUser = true;
    group = "beets";
    home = stateDir;
  };
  users.groups.beets = { };

  systemd.tmpfiles.rules = [
    "d ${stateDir} 0750 beets beets -"
    # slskd writes queue files. The setgid bit gives them the beets group.
    "d ${queueDir} 2770 slskd beets -"
    # The status file holds only folder names. Anyone can read it.
    "d /var/lib/beets-status 0755 beets beets -"
  ];

  systemd.paths.beets-import = {
    wantedBy = [ "paths.target" ];
    pathConfig.DirectoryNotEmpty = queueDir;
  };

  systemd.services.beets-import = {
    description = "Import slskd downloads with beets";
    unitConfig.RequiresMountsFor = [ "/mnt/media" "/mnt/slskd" ];
    environment = {
      BEETS_QUEUE_DIR = queueDir;
      BEETS_DOWNLOADS_DIR = downloadsDir;
      BEETS_STATUS_FILE = statusFile;
      BEETS_AUDIO_EXTS = audioExts;
    };
    serviceConfig = {
      Type = "oneshot";
      User = "beets";
      Group = "beets";
      ExecStart = "${import-queue}/bin/beets-import-queue";
    };
  };

  users.users.solomon.packages = [ beet-cli beets-status ];
}
