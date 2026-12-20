#!/bin/sh
# Renders tools/share.html to site/assets/share.png (1200x630) with headless Chrome.
# Set CHROME to a Chrome or Chromium binary if it is not in the default macOS place.
# share.html draws the workflow tree with the site's own module, which fetches
# site/data/graph.json, so the page is served over http from this repository on
# 127.0.0.1 for the length of the render; the server is stopped by its own pid.
set -eu
CHROME="${CHROME:-/Applications/Google Chrome.app/Contents/MacOS/Google Chrome}"
HERE="$(cd "$(dirname "$0")/.." && pwd)"
PORT="$(python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')"
python3 -m http.server "$PORT" --bind 127.0.0.1 --directory "$HERE" >/dev/null 2>&1 &
SERVER=$!
# A throwaway Chrome profile, so a render never opens anyone's own profile.
PROFILE="$(mktemp -d "${TMPDIR:-/tmp}/make-share.XXXXXX")"
trap 'kill "$SERVER" 2>/dev/null || true; rm -rf "$PROFILE"' EXIT INT TERM
i=0
until python3 -c "import socket; socket.create_connection(('127.0.0.1', $PORT), 1)" 2>/dev/null; do
  i=$((i + 1))
  [ "$i" -lt 50 ] || { echo "make-share: the local server did not start" >&2; exit 1; }
  sleep 0.1
done
"$CHROME" --headless --user-data-dir="$PROFILE" --disable-gpu --hide-scrollbars --force-device-scale-factor=1 \
  --no-first-run --disable-background-networking --disable-component-update --disable-sync \
  --virtual-time-budget=10000 --window-size=1200,630 \
  --screenshot="$HERE/site/assets/share.png" "http://127.0.0.1:$PORT/tools/share.html"
