#!/usr/bin/env bash
# ~/.config/yabai/focus-fallback.sh
# Focus another window on the current space; do nothing if it's empty.

# Still a focused window? Nothing to do.
yabai -m query --windows --window &> /dev/null && exit 0

# First non-minimized window on the *current* space.
id=$(yabai -m query --windows --space \
  | jq -re 'map(select(."is-minimized" == false)) | .[0].id // empty')

[ -n "$id" ] && yabai -m window --focus "$id"
exit 0
