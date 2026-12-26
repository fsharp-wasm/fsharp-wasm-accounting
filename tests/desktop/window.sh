#!/usr/bin/env bash
# window.sh — the accounting workbench in its native window, under a virtual display (Xvfb with Mesa's software GL), driven by the keyboard and the mouse of X (xdotool): a book is opened from the
# tree, the Budget measure and every row are chosen from the command palette, a cell of the plan is written, and the window is closed by the message that a window manager sends.  What was kept is in
# the files of the directory.  A second start on the same directory must open without writing over them.
# needs: xvfb xdotool imagemagick libglfw3 libgl1-mesa-dri python3-xlib        bash tests/desktop/window.sh
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
HERE="$ROOT/tests/desktop"
OUT="${OUT:-$(mktemp -d)}"
DIR="$OUT/data"
source "$ROOT/build/env.sh"
dotnet build "$ROOT/src/Accounting.Desktop" -c Release --nologo -v q >/dev/null
EXE="$ROOT/src/Accounting.Desktop/bin/Release/net10.0/Accounting.Desktop.dll"
export DISPLAY=:94
Xvfb :94 -screen 0 1400x900x24 +extension GLX +render -noreset >/dev/null 2>&1 &
XPID=$!
trap 'kill $XPID 2>/dev/null || true; kill ${APID:-0} 2>/dev/null || true' EXIT
sleep 2

start() {   # start the program, wait for its window
  dotnet "$EXE" --dir "$DIR" > "$OUT/program-$1.log" 2>&1 &
  APID=$!
  sleep 7
  kill -0 $APID 2>/dev/null || { echo "FAIL: the program is not running 7 s after it was started"; cat "$OUT/program-$1.log"; exit 1; }
  WID=$(xdotool search --onlyvisible --name Accounting | head -1)
  [ -n "$WID" ] || { echo "FAIL: no window"; exit 1; }
}
close() {   # what the close button of a window manager does; the program must end
  python3 "$HERE/wmclose.py" "$WID"
  for _ in $(seq 30); do kill -0 $APID 2>/dev/null || return 0; sleep 0.2; done
  echo "FAIL: the program did not end when its window was closed"; exit 1
}

start first
xdotool windowfocus "$WID"; sleep 0.3
xdotool mousemove --window "$WID" 322 157 click 1; sleep 1.5                                          # Acme Ltd in the tree: its book opens
xdotool key ctrl+k; sleep 0.4; xdotool type --delay 40 "measure budget"; sleep 0.3; xdotool key Return; sleep 0.6
xdotool key ctrl+k; sleep 0.4; xdotool type --delay 40 "open every"; sleep 0.3; xdotool key Return; sleep 0.6
xdotool mousemove --window "$WID" 1000 420 click 1; sleep 0.5                                         # into the ledger
for _ in $(seq 12); do xdotool key Up; done; for _ in $(seq 12); do xdotool key Left; done
for _ in 1 2 3; do xdotool key Down; done; for _ in 1 2 3; do xdotool key Right; done
xdotool type --delay 60 "900"; sleep 0.2; xdotool key Return; sleep 0.3
import -window root "$OUT/after-typing.png"
close
[ -f "$DIR/workbench.doc" ] && [ -f "$DIR/plan%2Fp3.doc" ] || { echo "FAIL: the files are not there: $(ls "$DIR" 2>&1)"; exit 1; }
grep -q '"900"' "$DIR/plan%2Fp3.doc" || { echo "FAIL: the plan was not kept: $(cat "$DIR/plan%2Fp3.doc")"; exit 1; }
grep -q '"p3"' "$DIR/workbench.doc" || { echo "FAIL: the arrangement does not name the open book"; exit 1; }
before=$(cat "$DIR"/*.doc | sha1sum)
echo "ok: written by a window that was driven by the mouse and the keyboard, and closed"

start second
import -window root "$OUT/second-start.png"
close
after=$(cat "$DIR"/*.doc | sha1sum)
[ "$before" = "$after" ] || { echo "FAIL: a second start changed the files"; exit 1; }
echo "ok: a second start opens it and leaves the files as they were (screens in $OUT)"
