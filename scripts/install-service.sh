#!/usr/bin/env bash
set -euo pipefail

# Generic, machine-independent installer for the cocyrus local Automerge sync daemon.
# Supports macOS (launchd LaunchAgent) and Linux (systemd --user) so cocyrus
# automatically comes back up after every reboot.

NODE_BIN="${COCYRUS_NODE_BIN:-$(command -v node || true)}"
if [ -z "$NODE_BIN" ] || [ ! -x "$NODE_BIN" ]; then
  echo "Error: node not found in PATH. Install Node.js (>= 20) or set COCYRUS_NODE_BIN." >&2
  exit 1
fi
NODE_DIR="$(dirname "$NODE_BIN")"

HOST="${COCYRUS_HOST:-127.0.0.1}"
PORT="${COCYRUS_PORT:-4242}"
DATA_DIR="${COCYRUS_DATA_DIR:-$HOME/cocyrus-data}"
COCYRUS_HOME="${COCYRUS_HOME:-$HOME/.cocyrus}"
APP_DIR="${COCYRUS_APP_DIR:-$COCYRUS_HOME/app}"
DAEMON_DIR="${COCYRUS_DAEMON_DIR:-$COCYRUS_HOME/daemon}"
LOG_DIR="${COCYRUS_LOG_DIR:-$COCYRUS_HOME/logs}"
GIT_COMMIT_SECS="${COCYRUS_GIT_COMMIT_SECS:-300}"
GIT_PUSH_SECS="${COCYRUS_GIT_PUSH_SECS:-900}"

mkdir -p "$DATA_DIR" "$APP_DIR" "$DAEMON_DIR" "$LOG_DIR"

if [ ! -f "$DAEMON_DIR/daemon.bc.js" ] || [ ! -f "$DAEMON_DIR/run_daemon.mjs" ]; then
  echo "Error: $DAEMON_DIR/daemon.bc.js not found. Run 'make deploy-local' first." >&2
  exit 1
fi

OS="$(uname -s)"
SAFE_PATH="$NODE_DIR:/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin"

if [ "$OS" = "Darwin" ]; then
  PLIST_DIR="$HOME/Library/LaunchAgents"
  PLIST="$PLIST_DIR/com.cocyrus.daemon.plist"
  mkdir -p "$PLIST_DIR"

  cat > "$PLIST" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>
  <string>com.cocyrus.daemon</string>
  <key>ProgramArguments</key>
  <array>
    <string>$NODE_BIN</string>
    <string>$DAEMON_DIR/run_daemon.mjs</string>
  </array>
  <key>WorkingDirectory</key>
  <string>$DAEMON_DIR</string>
  <key>EnvironmentVariables</key>
  <dict>
    <key>PATH</key>
    <string>$SAFE_PATH</string>
    <key>HOME</key>
    <string>$HOME</string>
    <key>COCYRUS_HOST</key>
    <string>$HOST</string>
    <key>COCYRUS_PORT</key>
    <string>$PORT</string>
    <key>COCYRUS_DATA_DIR</key>
    <string>$DATA_DIR</string>
    <key>COCYRUS_APP_DIR</key>
    <string>$APP_DIR</string>
    <key>COCYRUS_GIT_COMMIT_SECS</key>
    <string>$GIT_COMMIT_SECS</string>
    <key>COCYRUS_GIT_PUSH_SECS</key>
    <string>$GIT_PUSH_SECS</string>
  </dict>
  <key>RunAtLoad</key>
  <true/>
  <key>KeepAlive</key>
  <true/>
  <key>StandardOutPath</key>
  <string>$LOG_DIR/daemon.log</string>
  <key>StandardErrorPath</key>
  <string>$LOG_DIR/daemon.err.log</string>
</dict>
</plist>
EOF

  UID_NUM="$(id -u)"
  launchctl bootout "gui/$UID_NUM" "$PLIST" 2>/dev/null || true
  launchctl bootstrap "gui/$UID_NUM" "$PLIST"
  launchctl kickstart -k "gui/$UID_NUM/com.cocyrus.daemon" 2>/dev/null || true

  echo "Installed macOS LaunchAgent: $PLIST"

elif [ "$OS" = "Linux" ]; then
  UNIT_DIR="$HOME/.config/systemd/user"
  UNIT="$UNIT_DIR/cocyrus.service"
  mkdir -p "$UNIT_DIR"

  cat > "$UNIT" <<EOF
[Unit]
Description=cocyrus local Automerge sync daemon
After=network.target

[Service]
Type=simple
WorkingDirectory=$DAEMON_DIR
ExecStart=$NODE_BIN $DAEMON_DIR/run_daemon.mjs
Restart=always
RestartSec=2
Environment=PATH=$SAFE_PATH
Environment=HOME=$HOME
Environment=COCYRUS_HOST=$HOST
Environment=COCYRUS_PORT=$PORT
Environment=COCYRUS_DATA_DIR=$DATA_DIR
Environment=COCYRUS_APP_DIR=$APP_DIR
Environment=COCYRUS_GIT_COMMIT_SECS=$GIT_COMMIT_SECS
Environment=COCYRUS_GIT_PUSH_SECS=$GIT_PUSH_SECS
EnvironmentFile=-$COCYRUS_HOME/daemon.env

[Install]
WantedBy=default.target
EOF

  systemctl --user daemon-reload
  systemctl --user enable --now cocyrus.service
  echo "Installed Linux systemd user service: $UNIT"

else
  echo "Unsupported OS '$OS'. Run 'make daemon' manually or configure your OS service manager." >&2
  exit 1
fi

# Verify daemon came up cleanly (200 open or 401 when COCYRUS_AUTH_TOKEN is enabled)
for i in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15; do
  CODE="$(curl -s -o /dev/null -w '%{http_code}' "http://$HOST:$PORT/api/status" 2>/dev/null || true)"
  if [ "$CODE" = "200" ] || [ "$CODE" = "401" ]; then
    echo "cocyrus daemon is live at http://$HOST:$PORT (HTTP $CODE)"
    echo "  Data dir: $DATA_DIR"
    echo "  App dir:  $APP_DIR"
    echo "  Logs:     $LOG_DIR/daemon.log"
    exit 0
  fi
  sleep 0.5
done

echo "Warning: daemon did not respond on http://$HOST:$PORT within 4s. Check $LOG_DIR/daemon.err.log" >&2
exit 1
