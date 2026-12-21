#!/bin/sh
# GUI check of the level merger (Linux, lazarus + lcl-gtk2, xvfb, ImageMagick "import", python3):
# runs the real KSLCMerge flow on a made up Knytt Stories folder: the level is chosen in the level list, the
# "Duplicate rooms" dialog is shown (with the room preview), and the question about the changed asset numbers
# is answered. Screenshots of every window land in $WORK/out.
#   run.sh [work folder] [confirm | back | noimport]
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
WORK=${1:-/tmp/ksmergegui}
MODE=${2:-confirm}
rm -rf "$WORK"
python3 -I "$HERE/../mergecheck/gen_merge_scene.py" "$WORK" > /dev/null
# the merger looks for levels in <KS>/Worlds/<name>
mkdir -p "$WORK/KS/Worlds"
cp -r "$WORK/src" "$WORK/KS/Worlds/Src"
cp -r "$WORK/tgt" "$WORK/KS/Worlds/Tgt"
mkdir -p "$HERE/out"
printf '[Main]\nKSDir=%s/\n' "$WORK/KS" > "$HERE/out/Settings.ini"
lazbuild ${LAZBUILD_ARGS} "$HERE/MergeGui.lpi"
MERGEGUI_OUT="$WORK/out" MERGEGUI_SRC=Src MERGEGUI_MODE="$MODE" \
	xvfb-run -a -s "-screen 0 1280x800x24" "$HERE/out/MergeGui" "$WORK/KS/Worlds/Tgt"
python3 -I "$HERE/check_gui.py" "$WORK" "$MODE"
