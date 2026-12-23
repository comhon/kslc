#!/bin/sh
# Run after editing a form in Lazarus (or Delphi): brings the .dfm files up to date with the .lfm files
# and checks that the two agree. Without arguments all forms, otherwise only the given .lfm files.
#   tools/sync_forms.sh [udlgAbout.lfm ...]
cd "$(dirname "$0")/.." || exit 1
exec python3 tools/lfm2dfm.py --sync "$@"
