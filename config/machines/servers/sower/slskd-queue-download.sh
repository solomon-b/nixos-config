# slskd runs this script on DownloadDirectoryComplete. It only adds the folder
# to the beets queue. beets-import.service checks the path and imports it.
#
# The file is written under a dot name and then renamed, so the import script
# never reads a partial file.
set -euo pipefail

queue="${BEETS_QUEUE_DIR:-/var/lib/beets-queue}"
data="${SLSKD_SCRIPT_DATA:-}"

if ! dir=$(jq -er '.localDirectoryName' <<<"$data"); then
  echo "slskd-queue-download: no localDirectoryName in event: $data" >&2
  exit 1
fi

tmp=$(mktemp "$queue/.tmp.XXXXXX")
# mktemp makes the file 0600. The beets group must read it.
chmod 0640 -- "$tmp"
printf '%s\n' "$dir" >"$tmp"
mv -- "$tmp" "$(mktemp -u "$queue/XXXXXXXX")"
