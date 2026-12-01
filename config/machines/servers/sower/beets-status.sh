# Lists each folder under the downloads that still has audio files, with the
# last result from the import status file: time, result, path. A folder with
# no result shows never-tried. A result on a parent folder applies to its disc
# subfolders.
set -euo pipefail

downloads=$(realpath -e -- "${BEETS_DOWNLOADS_DIR:?}")
status_file="${BEETS_STATUS_FILE:?}"
read -r -a audio_exts <<<"${BEETS_AUDIO_EXTS:?}"

args=()
for ext in "${audio_exts[@]}"; do
  args+=(-o -iname "*.$ext")
done

[ -r "$status_file" ] || status_file=/dev/null

find "$downloads" -type f \( "${args[@]:1}" \) -printf '%h\n' |
  LC_ALL=C sort -u |
  awk -F'\t' -v OFS='\t' -v root="$downloads" '
    FILENAME == ARGV[1] { result[$3] = $2; time[$3] = $1; next }
    {
      for (p = $0; p != root && p != ""; sub(/\/[^\/]*$/, "", p)) {
        if (p in result) { print result[p], time[p], $0; next }
      }
      print "never-tried", "-", $0
    }
  ' "$status_file" -
