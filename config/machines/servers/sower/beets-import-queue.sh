# beets-import.service runs this script when /var/lib/beets-queue has files.
# Each queue file holds one slskd download folder. Other Soulseek users choose
# the folder names, so each path must resolve to a directory under the
# downloads folder before beets sees it.
#
# A queue file is deleted after one try, also when the import fails. A failed
# folder stays in the downloads folder. The script exits 1 if any import
# failed, so the failure shows in the journal.
#
# Each folder gets one line in BEETS_STATUS_FILE: time, result, path. The
# result is one of these:
#   rejected  the path is not a folder under the downloads folder.
#   empty     the folder has no audio. beets does not run.
#   failed    beet import exited with an error.
#   skipped   audio is still in the folder after the import.
#   imported  no audio is left after the import.
# beet import -q exits 0 for an import and for a skip, so the script looks for
# audio to tell them apart. After empty and imported, the script deletes the
# folder and the files left in it. After skipped, it moves the folder to
# _untagged in the downloads folder. After failed, it moves it to _failed. New
# downloads stay at the top level, so each place holds one kind of folder.
set -euo pipefail

queue="${BEETS_QUEUE_DIR:?}"
downloads=$(realpath -e -- "${BEETS_DOWNLOADS_DIR:?}")
status_file="${BEETS_STATUS_FILE:?}"
read -r -a audio_exts <<<"${BEETS_AUDIO_EXTS:?}"
failed=0

record() {
  printf '%s\t%s\t%s\n' "$(date -u +%Y-%m-%dT%H:%M:%SZ)" "$1" "$2" >>"$status_file"
}

has_audio() {
  local args=() ext
  for ext in "${audio_exts[@]}"; do
    args+=(-o -iname "*.$ext")
  done
  # beets can remove the folder after a move. A missing folder has no audio.
  [ -n "$(find "$1" -type f \( "${args[@]:1}" \) -print -quit 2>/dev/null)" ]
}

# Moves folder $1 into $downloads/$2 and prints the new path. A name that is
# already there gets a suffix: Disc 1, then Disc 1.2. A folder that is already
# in $2 stays where it is. If the move fails, prints the old path.
move_to() {
  local dir="$downloads/$2" name dest i=1
  if [ "$(dirname -- "$1")" = "$dir" ]; then
    printf '%s' "$1"
    return
  fi
  name=$(basename -- "$1")
  dest="$dir/$name"
  while [ -e "$dest" ]; do
    i=$((i + 1))
    dest="$dir/$name.$i"
  done
  if mkdir -p -- "$dir" && mv -T -- "$1" "$dest"; then
    printf '%s' "$dest"
  else
    echo "beets-import: cannot move $(printf '%q' "$1") to $2" >&2
    printf '%s' "$1"
  fi
}

for entry in "$queue"/*; do
  [ -f "$entry" ] || continue

  requested=$(head -n 1 -- "$entry")
  path=$(realpath -e -- "$requested" 2>/dev/null || true)

  # The path check makes sure that each rm -rf below gets a folder under the
  # downloads folder, never the downloads folder.
  if [ -z "$path" ] || [ ! -d "$path" ] || [[ "$path" != "$downloads"/* ]]; then
    echo "beets-import: rejected $(printf '%q' "$requested")" >&2
    record rejected "$requested"
  elif ! has_audio "$path"; then
    echo "beets-import: no audio in $(printf '%q' "$path")"
    record empty "$path"
    rm -rf -- "$path"
  else
    echo "beets-import: importing $(printf '%q' "$path")"
    if ! beets-run import -q -- "$path"; then
      echo "beets-import: import failed for $(printf '%q' "$path")" >&2
      [ -d "$path" ] && path=$(move_to "$path" _failed)
      record failed "$path"
      failed=1
    elif has_audio "$path"; then
      record skipped "$(move_to "$path" _untagged)"
    else
      # beets keeps the folder that it imports, with the files that are not
      # audio.
      record imported "$path"
      rm -rf -- "$path"
    fi
  fi

  rm -f -- "$entry"
done

exit "$failed"
