#!/bin/sh
# Map.bin check (Linux, lazarus, python3): loads Map.bin files with TKSLevel.LoadTiles and saves them again
# with SaveTiles.
#   run.sh [folder with real levels: *.gz Map.bin files and / or *.knytt.bin]
# Without the folder only the made up files run: rooms with negative positions, entries that are not rooms,
# rooms that are longer or shorter than 3006 bytes, files that are cut short. The real levels are not part
# of the repository (they are other people's work); they have to come back from the round trip unchanged.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
mkdir -p "$HERE/out"
lazbuild ${LAZBUILD_ARGS} "$HERE/MapRT.lpi"
python3 -I "$HERE/check_maprt.py" "$HERE/out/MapRT" "$@"
