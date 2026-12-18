#!/bin/sh
# Merge check (Linux, lazarus + lcl-gtk2, xvfb, python3 with numpy and Pillow):
# merges a synthetic level into another one with asset import, saves, reloads, and verifies that every
# merged room still renders pixel-identically and the target level's own assets are untouched.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
WORK=${1:-/tmp/ksmerge}
rm -rf "$WORK"
python3 -I "$HERE/gen_merge_scene.py" "$WORK"
( cd "$WORK/tgt" && find . -type f | sort | while read f; do echo "$(sha256sum "$f" | cut -d' ' -f1)  $WORK/tgt/${f#./}"; done ) > "$WORK/before_hashes.txt"
mkdir -p "$HERE/out"
lazbuild ${LAZBUILD_ARGS} "$HERE/MergeCheck.lpi"
xvfb-run -a -s "-screen 0 1024x768x24" "$HERE/out/MergeCheck" "$WORK/KS" "$WORK/src" "$WORK/tgt" "$WORK/out"
python3 -I "$HERE/check_merge.py" "$WORK"
