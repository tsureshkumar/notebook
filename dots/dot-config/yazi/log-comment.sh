#!/usr/bin/env sh
set -u

if [ "$#" -eq 0 ]; then
  printf "log-comment: no files selected or hovered\n" >&2
  exit 1
fi

yazi_dir="$HOME/.yazi"
log_file="$yazi_dir/comments.txt"
hist_file="$yazi_dir/comments-hist.txt"

mkdir -p "$yazi_dir" && touch "$hist_file"

out=$(fzf --print-query \
  --prompt="Comment > " \
  --height=50% \
  --reverse \
  --border \
  --header="Enter: select/new | Alt-Enter: force typed | Esc: cancel" \
  --bind="alt-enter:print-query" < "$hist_file")
rc=$?

# Esc / Ctrl-C cancels
if [ "$rc" -eq 130 ]; then
  exit 0
fi

query=$(printf "%s\n" "$out" | sed -n "1p")
choice=$(printf "%s\n" "$out" | sed -n "2p")
comment="${choice:-$query}"

if [ -z "$comment" ]; then
  exit 0
fi

{
  [ -s "$log_file" ] && printf "\n"
  printf "## %s - %s\n" "$comment" "$(date "+%Y-%m-%d %H:%M:%S")"
  for f in "$@"; do
    printf "%s\n" "$f"
  done
} >> "$log_file"

{
  printf "%s\n" "$comment"
  grep -Fxv -- "$comment" "$hist_file" 2>/dev/null
} | head -n 500 > "$hist_file.tmp" && mv "$hist_file.tmp" "$hist_file"
