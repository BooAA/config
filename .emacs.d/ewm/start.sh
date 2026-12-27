#!/bin/sh

EMACS="${EMACS:-emacs}"
EWM_DIR="${EWM_DIR:-$HOME/.emacs.d/elpa/ewm}"

if [ -z "${EWM_MODULE_PATH:-}" ]; then
  if [ -f "$EWM_DIR/compositor/target/release/libewm_core.so" ]; then
    EWM_MODULE_PATH="$EWM_DIR/compositor/target/release/libewm_core.so"
  else
    EWM_MODULE_PATH="$EWM_DIR/compositor/target/debug/libewm_core.so"
  fi
fi
export EWM_MODULE_PATH

if [ -z "${PORTAL_GNOME:-}" ]; then
  for candidate in \
    /usr/libexec/xdg-desktop-portal-gnome \
    /usr/lib/xdg-desktop-portal-gnome \
    /usr/lib/xdg-desktop-portal/xdg-desktop-portal-gnome; do
    if [ -x "$candidate" ]; then
      PORTAL_GNOME="$candidate"
      break
    fi
  done
fi

LOG="${XDG_STATE_HOME:-$HOME/.local/state}/ewm-session.log"
mkdir -p "$(dirname "$LOG")"
exec >>"$LOG" 2>&1
echo "=== $(date -Is) ewm-session start ==="

if [ -z "${PORTAL_GNOME:-}" ] || [ ! -x "$PORTAL_GNOME" ]; then
  echo "WARNING: xdg-desktop-portal-gnome not found; screen sharing will be unavailable"
fi

# Clear values a previous session may have left in the activation environment.
systemctl --user unset-environment WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP 2>/dev/null || true

export XCURSOR_THEME=Adwaita
export XCURSOR_SIZE=16

# 1. Start EWM (Emacs owns the compositor).  Your normal init file is loaded.
"$EMACS" --fg-daemon -L "$EWM_DIR/lisp" -l ewm -f ewm-start-module &
EMACS_PID=$!

# 2. Wait until EWM has published its Wayland socket to the activation env.
WL=""
i=0
while [ "$i" -lt 150 ]; do
  WL="$(systemctl --user show-environment 2>/dev/null | sed -n 's/^WAYLAND_DISPLAY=//p')"
  if [ -n "$WL" ] && [ -S "${XDG_RUNTIME_DIR:-}/$WL" ]; then
    break
  fi
  kill -0 "$EMACS_PID" 2>/dev/null || { echo "Emacs/EWM exited early"; exit 1; }
  sleep 0.2
  i=$((i + 1))
done
echo "EWM Wayland socket: ${WL:-<not found>}"

# 3. Portal setup for this session only.
PORTAL_PID=""
if [ -n "$WL" ] && [ -n "${PORTAL_GNOME:-}" ] && [ -x "$PORTAL_GNOME" ]; then
  dbus-update-activation-environment --systemd XDG_CURRENT_DESKTOP=ewm:GNOME || true
  systemctl --user stop xdg-desktop-portal-gnome.service xdg-desktop-portal.service 2>/dev/null || true
  WAYLAND_DISPLAY="$WL" XDG_CURRENT_DESKTOP=ewm:GNOME "$PORTAL_GNOME" &
  PORTAL_PID=$!
  sleep 1
  systemctl --user restart xdg-desktop-portal.service || true
  echo "portal-gnome pid=$PORTAL_PID; xdg-desktop-portal restarted"
fi

# 4. Run until EWM exits, then clean up.
wait "$EMACS_PID"
EMACS_RC=$?
echo "=== $(date -Is) EWM exited (status $EMACS_RC) ==="
if [ -n "$PORTAL_PID" ]; then
  kill "$PORTAL_PID" 2>/dev/null || true
fi
systemctl --user stop xdg-desktop-portal.service 2>/dev/null || true
systemctl --user unset-environment WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP XDG_SESSION_TYPE 2>/dev/null || true
exit "$EMACS_RC"
