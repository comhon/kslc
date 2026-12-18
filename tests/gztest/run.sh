#!/bin/sh
# gzip check (Linux, fpc, python3): the self tests of uKSFlate / uKSGz, and a comparison with Python's
# zlib on real Map.bin files.
#   run.sh [folder with *.gz Map.bin files and / or *.knytt.bin levels]
# Without the folder only the self tests run.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
OUT=${TMPDIR:-/tmp}/ksgztest
mkdir -p "$OUT"
fpc -Mdelphi -dKS_CHECKS -O2 -FU"$OUT" -FE"$OUT" -Fi"$HERE/../.." -Fu"$HERE/../.." "$HERE/KSGzTest.pas"
"$OUT/KSGzTest"
if [ -n "$1" ]; then
	python3 -I "$HERE/check_gz.py" "$OUT/KSGzTest" "$1"
fi
