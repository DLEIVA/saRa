#!/usr/bin/env bash
set -euo pipefail

profile=$1
fixture=$2
display_file=$profile/display
# Xephyr allocates and locks the display atomically with -displayfd.
# The wildcard record is usable for the dynamically chosen local display.
cookie=$(mcookie)
touch "$profile/xauth"
chmod 600 "$profile/xauth"
printf 'ffff 0000 0000 0012 4d49542d4d414749432d434f4f4b49452d31 0010 %s\n' "$cookie" |
    xauth -f "$profile/xauth" nmerge -
Xephyr -displayfd 3 -screen 1440x960 -nolisten tcp -auth "$profile/xauth" \
    -title 'jamovi GUI validation' 3>"$display_file" >"$profile/xephyr.log" 2>&1 &
xephyr=$!
trap 'kill "$xephyr" 2>/dev/null || true' EXIT
for ((attempt=0;attempt<100;attempt++)); do
    kill -0 "$xephyr"
    if [[ -s "$display_file" ]]; then
        export DISPLAY=:$(cat "$display_file") XAUTHORITY=$profile/xauth
        if xwininfo -root >/dev/null 2>&1; then break; fi
    fi
    sleep .1
done
xwininfo -root >/dev/null
flatpak run --command=sh --nosocket=wayland --nofilesystem=home \
    --filesystem="$profile" --env=XDG_CONFIG_HOME="$profile/config" \
    --env=XDG_DATA_HOME="$profile/data" --env=XDG_CACHE_HOME="$profile/cache" \
    org.jamovi.jamovi -c '
        set -eu
        if [ ! -r "$1/$2" ]; then
            echo "Flatpak cannot see the staged fixture. Use a profile outside /tmp." >&2
            exit 1
        fi
        test ! -e "$HOME/.jamovi"
        ln -s "$1/home/.jamovi" "$HOME/.jamovi"
        exec /app/bin/jamovi "$1/$2" --user-data-dir="$1/chromium" \
            --remote-debugging-address=127.0.0.1 --remote-debugging-port=0 --disable-gpu
    ' gui-validation "$profile" "$fixture" >"$profile/jamovi.log" 2>&1
