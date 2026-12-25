# Pick a passage entry with dmenu and copy it to the clipboard.
# With --type, type the first line with xdotool. A port of passmenu from pass.
shopt -s nullglob globstar

typeit=0
if [[ ${1-} == "--type" ]]; then
  typeit=1
  shift
fi

prefix=${PASSAGE_DIR-$HOME/.passage/store}
entries=("$prefix"/**/*.age)
entries=("${entries[@]#"$prefix"/}")
entries=("${entries[@]%.age}")

entry=$(printf '%s\n' "${entries[@]}" | dmenu -l 30 "$@") || exit 0
[[ -n $entry ]] || exit 0

if [[ $typeit -eq 0 ]]; then
  passage show -c "$entry" 2>/dev/null
else
  passage show "$entry" | { IFS= read -r line; printf %s "$line"; } | xdotool type --clearmodifiers --file -
fi
