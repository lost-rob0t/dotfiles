#!/usr/bin/env bash
# Emits K=V observation facts for the mouse-locator expert pack.
# Read-only: xdotool/xrandr/xprop queries only, no root, no mutation.
#
# Coordinates are desktop coordinates across all monitors (X11 RandR
# geometry), monitors ordered left-to-right for monitor_index facts.
set -u
export DISPLAY="${DISPLAY:-:0}"

# --- pointer position ---------------------------------------------------
loc=$(xdotool getmouselocation --shell 2>/dev/null)
PX=$(printf '%s\n' "$loc" | sed -n 's/^X=//p')
PY=$(printf '%s\n' "$loc" | sed -n 's/^Y=//p')
PWIN=$(printf '%s\n' "$loc" | sed -n 's/^WINDOW=//p')
echo "pointer_x=${PX:-0}"
echo "pointer_y=${PY:-0}"

# --- monitor layout (left-to-right) -------------------------------------
mons=$(xrandr --query 2>/dev/null | awk '
    / connected/ {
        for (i = 1; i <= NF; i++)
            if ($i ~ /^[0-9]+x[0-9]+\+[0-9]+\+[0-9]+$/) {
                split($i, a, /[x+]/)
                prim = ($0 ~ / primary/) ? 1 : 0
                print a[3] + 0, a[4] + 0, a[1] + 0, a[2] + 0, prim
            }
    }' | sort -n)
count=$(printf '%s\n' "$mons" | grep -c .)
echo "monitor_count=${count:-0}"

if [ "$count" -ge 1 ]; then
    dw=0; dh=0; pidx=0; midx=0; i=0
    while read -r mx my mw mh prim; do
        [ -z "$mx" ] && continue
        i=$((i + 1))
        [ "$((mx + mw))" -gt "$dw" ] && dw=$((mx + mw))
        [ "$((my + mh))" -gt "$dh" ] && dh=$((my + mh))
        [ "$prim" = "1" ] && pidx=$i
        if [ "$midx" = "0" ] && [ "$PX" -ge "$mx" ] && [ "$PX" -lt $((mx + mw)) ] \
           && [ "$PY" -ge "$my" ] && [ "$PY" -lt $((my + mh)) ]; then
            midx=$i
        fi
    done <<EOF
$mons
EOF
    echo "desktop_w=$dw"
    echo "desktop_h=$dh"
    echo "pointer_monitor_index=$midx"
    echo "primary_monitor_index=$pidx"
    # nearest desktop edge (px) from the pointer position
    d1=$((PX < dw - PX ? PX : dw - PX))
    d2=$((PY < dh - PY ? PY : dh - PY))
    echo "edge_distance=$((d1 < d2 ? d1 : d2))"
else
    echo "desktop_w=0"
    echo "desktop_h=0"
    echo "pointer_monitor_index=0"
    echo "primary_monitor_index=0"
    echo "edge_distance=0"
fi

# --- window under the pointer -------------------------------------------
active=$(xdotool getactivewindow 2>/dev/null || echo 0)
if [ -n "$PWIN" ] && [ "$PWIN" != "0" ]; then
    wm_class=$(xprop -id "$PWIN" -notype WM_CLASS 2>/dev/null | sed 's/.*= *//')
    if [ -z "$wm_class" ]; then
        echo "pointer_over_desktop=yes"
        echo "window_under_pointer=none"
    elif [ "$PWIN" = "$active" ]; then
        echo "pointer_over_desktop=no"
        echo "window_under_pointer=focused"
    else
        echo "pointer_over_desktop=no"
        echo "window_under_pointer=unfocused"
    fi
else
    echo "pointer_over_desktop=yes"
    echo "window_under_pointer=none"
fi

# --- input idle time ----------------------------------------------------
if command -v xprintidle >/dev/null 2>&1; then
    echo "idle_seconds=$(( $(xprintidle 2>/dev/null || echo 0) / 1000 ))"
    echo "idle_known=yes"
else
    echo "idle_seconds=0"
    echo "idle_known=no"
fi

# --- installed pointer locator helpers ----------------------------------
if command -v warpd >/dev/null 2>&1; then
    echo "locate_helper=warpd"
elif command -v xzoom >/dev/null 2>&1; then
    echo "locate_helper=xzoom"
else
    echo "locate_helper=none"
fi

# --- cursor-hiding daemons (unclutter family) ----------------------------
hider=none
for p in unclutter xbanish xhidecursor; do
    if pgrep -x "$p" >/dev/null 2>&1; then
        hider=$p
        break
    fi
done
echo "cursor_hider_process=$hider"

# --- compositor (picom) ---------------------------------------------------
if pgrep -x picom >/dev/null 2>&1; then
    echo "picom_running=yes"
    backend=$(grep -h -oE '^[[:space:]]*backend[[:space:]]*=[[:space:]]*"[a-z]+"' \
        "${XDG_CONFIG_HOME:-$HOME/.config}/picom.conf" \
        "${XDG_CONFIG_HOME:-$HOME/.config}/picom/picom.conf" 2>/dev/null \
        | head -1 | sed 's/.*"\(.*\)"/\1/')
    echo "picom_backend=${backend:-other}"
else
    echo "picom_running=no"
    echo "picom_backend=none"
fi

# --- GPU driver bound to the primary DRM card ----------------------------
gpu=$(grep -h '^DRIVER=' /sys/class/drm/card[0-9]*/device/uevent 2>/dev/null \
      | sed 's/DRIVER=//' | sort -u | head -1)
echo "gpu_driver=${gpu:-unknown}"

# --- Xcursor theme resolution ---------------------------------------------
# Resolves when the configured (env > xrdb > gtk) theme, or the default
# index.theme inherit chain, names an existing theme directory.
theme_dir_exists() {
    for base in "${XDG_DATA_HOME:-$HOME/.local/share}/icons" "$HOME/.icons" /usr/share/icons; do
        [ -d "$base/$1" ] && return 0
    done
    return 1
}
theme=""
[ -n "${XCURSOR_THEME:-}" ] && theme=$XCURSOR_THEME
[ -z "$theme" ] && theme=$(xrdb -query 2>/dev/null | sed -n 's/^Xcursor\.theme:[[:space:]]*//p' | head -1)
[ -z "$theme" ] && theme=$(grep -i '^gtk-cursor-theme-name' \
    "${XDG_CONFIG_HOME:-$HOME/.config}/gtk-3.0/settings.ini" 2>/dev/null | sed 's/.*=//' | tr -d ' ')
if [ -n "$theme" ]; then
    if theme_dir_exists "$theme"; then
        echo "cursor_theme_resolves=yes"
    else
        echo "cursor_theme_resolves=no"
    fi
else
    # unnamed: follow the default index.theme inherit chain
    default_theme=""
    for d in "$HOME/.icons" /usr/share/icons; do
        if [ -f "$d/default/index.theme" ]; then
            first=$(sed -n 's/^Inherits=//p' "$d/default/index.theme" | head -1)
            [ -n "$first" ] && default_theme=$first && break
        fi
    done
    if [ -n "$default_theme" ] && theme_dir_exists "$default_theme"; then
        echo "cursor_theme_resolves=yes"
    else
        echo "cursor_theme_resolves=no"
    fi
fi
