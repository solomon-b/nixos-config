# beets-import.service runs this script when /var/lib/beets-queue has files.
# Each queue file holds one slskd download folder. Other Soulseek users choose
# the folder names, so each path must resolve to a directory under the
# downloads folder before beets sees it.
#
# A queue file is deleted after one try, also when the import fails. A failed
# folder stays in the downloads folder. The script exits 1 if any import
# failed, so the failure shows in the journal.
set -euo pipefail

queue="${BEETS_QUEUE_DIR:?}"
downloads=$(realpath -e -- "${BEETS_DOWNLOADS_DIR:?}")
failed=0

for entry in "$queue"/*; do
  [ -f "$entry" ] || continue

  requested=$(head -n 1 -- "$entry")
  path=$(realpath -e -- "$requested" 2>/dev/null || true)

  if [ -n "$path" ] && [ -d "$path" ] && [[ "$path" == "$downloads"/* ]]; then
    echo "beets-import: importing $(printf '%q' "$path")"
    if ! beets-run import -q -- "$path"; then
      echo "beets-import: import failed for $(printf '%q' "$path")" >&2
      failed=1
    fi
  else
    echo "beets-import: rejected $(printf '%q' "$requested")" >&2
  fi

  rm -f -- "$entry"
done

exit "$failed"
