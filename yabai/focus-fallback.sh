#!/usr/bin/env sh
# After a window closes / app quits, focus something sensible if nothing has focus.
# Skips invisible windows (e.g. the hidden Floating Notes popout sits at opacity 0).
yabai -m query --windows --window >/dev/null 2>&1 && exit 0
m=$(yabai -m query --windows --window mouse 2>/dev/null)
if [ -n "$m" ] && [ "$(printf '%s' "$m" | jq -r '.opacity > 0')" = "true" ]; then
  yabai -m window --focus "$(printf '%s' "$m" | jq -r .id)" && exit 0
fi
id=$(yabai -m query --windows --space | jq -r 'map(select(."is-visible" and .opacity > 0 and ."is-minimized" == false and ."is-hidden" == false)) | sort_by(.level) | .[0].id // empty')
[ -n "$id" ] && yabai -m window --focus "$id"
exit 0
