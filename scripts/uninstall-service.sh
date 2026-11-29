#!/usr/bin/env bash
set -euo pipefail

OS="$(uname -s)"
if [ "$OS" = "Darwin" ]; then
  PLIST="$HOME/Library/LaunchAgents/com.cocyrus.daemon.plist"
  UID_NUM="$(id -u)"
  launchctl bootout "gui/$UID_NUM" "$PLIST" 2>/dev/null || true
  rm -f "$PLIST"
  echo "Removed macOS LaunchAgent ($PLIST). Your data directory was NOT modified."
elif [ "$OS" = "Linux" ]; then
  UNIT="$HOME/.config/systemd/user/cocyrus.service"
  systemctl --user disable --now cocyrus.service 2>/dev/null || true
  rm -f "$UNIT"
  systemctl --user daemon-reload || true
  echo "Removed Linux systemd user service ($UNIT). Your data directory was NOT modified."
else
  echo "Unsupported OS '$OS'." >&2
  exit 1
fi
