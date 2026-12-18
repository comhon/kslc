#!/bin/sh
# Headless render check (Linux, needs lazarus + lcl-gtk2, xvfb, python3 with numpy and Pillow).
# Builds a synthetic Knytt Stories install + level, renders it with TKSRoomView in three modes and
# compares the real widget output with pictures computed independently in numpy.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
WORK=${1:-/tmp/kstest}
python3 -I "$HERE/gen_scene.py" "$WORK"
mkdir -p "$HERE/out"
lazbuild ${LAZBUILD_ARGS} "$HERE/RenderCheck.lpi"
for m in plain neigh blend; do
  xvfb-run -a -s "-screen 0 1024x768x24" "$HERE/out/RenderCheck" "$WORK/KS" "$WORK/Level" $m "$WORK/got_$m.png"
done
python3 -I "$HERE/compare.py" "$WORK"
