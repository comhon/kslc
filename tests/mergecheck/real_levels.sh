#!/bin/sh
# Merge two REAL levels (copies of them; nothing of the originals is touched) and check that every merged room still
# renders exactly like in its own level, and that the rooms that were in the target before render as before.
# The levels are other people's work and are not part of the repository.
# Linux, lazarus + lcl-gtk2, xvfb, python3 with numpy and Pillow.
#   real_levels.sh <Knytt Stories folder> <level to merge in> <level to merge into> [work folder]
# the levels are folder names under <Knytt Stories folder>/Worlds, e.g.  "Nifflas - Tutorial"
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
KS=$1; SRC=$2; TGT=$3; WORK=${4:-/tmp/ksmergereal}
[ -d "$KS/Worlds/$SRC" ] && [ -d "$KS/Worlds/$TGT" ] || { echo "usage: $0 <KS folder> <source level> <target level> [work]"; exit 2; }
rm -rf "$WORK"
mkdir -p "$WORK/KS/Worlds" "$WORK/out"
ln -s "$KS/Data" "$WORK/KS/Data"
cp -r "$KS/Worlds/$SRC" "$WORK/src"
cp -r "$KS/Worlds/$TGT" "$WORK/tgt"
( cd "$WORK/tgt" && find . -type f | sort | while read f; do echo "$(sha256sum "$f" | cut -d' ' -f1)  $WORK/tgt/${f#./}"; done ) > "$WORK/before_hashes.txt"
mkdir -p "$HERE/out"
lazbuild ${LAZBUILD_ARGS} "$HERE/MergeCheck.lpi"
xvfb-run -a -s "-screen 0 1024x768x24" "$HERE/out/MergeCheck" "$WORK/KS" "$WORK/src" "$WORK/tgt" "$WORK/out" auto > "$WORK/out/stdout.txt"
python3 -I "$HERE/compare_real.py" "$WORK"
