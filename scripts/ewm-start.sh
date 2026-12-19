#!/usr/bin/env bash
# Launch EWM (Emacs Wayland Manager) from a TTY.

set -euo pipefail

if [ -n "${WAYLAND_DISPLAY:-}" ] || [ -n "${DISPLAY:-}" ]; then
  echo "ewm must be started from a TTY (not nested inside an existing Wayland/X11 session)." >&2
  echo "Switch to another VT (e.g. Ctrl+Alt+F2), log in, and run 'ewm'." >&2
  exit 1
fi

ewm_dir="${EWM_DIR:-$HOME/opt/ewm}"
module_path="${EWM_MODULE_PATH:-$ewm_dir/compositor/target/release/libewm_core.so}"

if [ ! -f "$module_path" ]; then
  echo "EWM module not found at $module_path" >&2
  echo "Build it with: cargo build --release --manifest-path $ewm_dir/compositor/Cargo.toml" >&2
  exit 1
fi

export MOZ_ENABLE_WAYLAND=1
export QT_QPA_PLATFORM=wayland
export XDG_SESSION_TYPE=wayland
export XDG_CURRENT_DESKTOP=ewm
export EWM_MODULE_PATH="$module_path"
export RUST_LOG="${RUST_LOG:-ewm=info,smithay=warn}"

launch_emacs() {
  pgrep -u "$USER" -x pipewire >/dev/null 2>&1 || pipewire &
  pgrep -u "$USER" -x pipewire-pulse >/dev/null 2>&1 || pipewire-pulse &

  local config_args=()
  if [ -f "$HOME/.config/ewm/config.el" ]; then
    config_args=(-l "$HOME/.config/ewm/config.el")
  else
    config_args=(-l ewm)
  fi

  exec "${EMACS:-emacs}" --fg-daemon \
    -L "$ewm_dir/lisp" \
    --eval '(setq load-prefer-newer t)' \
    "${config_args[@]}" \
    -f ewm-start-module \
    "$@"
}

if [ -z "${DBUS_SESSION_BUS_ADDRESS:-}" ] && command -v dbus-run-session >/dev/null 2>&1; then
  export -f launch_emacs
  export ewm_dir
  exec dbus-run-session bash -c 'launch_emacs "$@"' -- "$@"
else
  launch_emacs "$@"
fi
