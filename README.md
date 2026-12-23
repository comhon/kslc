# KSLC - Knytt Stories Level Composer

KSLC is an editor extension for Knytt Stories, the game by Nifflas. It started as a tool that adds what the
official level editor lacks (checks of a level, copying and duplicating of rooms, navigation along shifts, a
passability view) and grew into an editor of the tile and object layers.

It was written by **xoft** in Delphi between 2007 and 2009. The last release is 0.3.16
(2009-10-01). The original page of the program, with the old downloads and the version history, is
<https://xoft.cz/games/kslc.html>; the original sources are in <https://github.com/madmaxoft/KSLC>.
This repository continues from that code: the history starts with an import of 0.3.16.

**Status.** The Lazarus build works and is tested on Linux (Lazarus 3.0, Free Pascal 3.2.2, GTK2).
The Delphi build (Delphi 6 and newer, Windows) has been prepared, but **nobody has compiled it with a
Delphi compiler yet**; see [BUILD-DELPHI.md](BUILD-DELPHI.md). Please report what breaks.

Plans for an Android version (analysis, options, roadmap; no code yet) are in [docs/android](docs/android/README.md).

## What it does

From the original program (see the page of xoft above):

- opens a level from a folder or from the Knytt Stories installation, edits the tile layers and the
  object layers, saves the level;
- a view of every layer (0-3 tiles, 4-7 objects, the gradient image), per-layer visibility and a
  passability mask;
- **possible wall-swimming**: finds the places where the player walks from one room into a wall of the
  next one, and shows them in a list and in the room;
- lists of all powerups (with keys) and of all shifts, "shifts leading here", following the shift A / B / C;
- duplicating all rooms or the selected ones (with the shifts and warps either adjusted or not) and
  changing a parameter in many rooms at once;
- level start position, test-play of the level in Knytt Stories, a log in a tab.

Two items of the Check menu, **L3 Grass** and **Unassigned Events**, are placeholders that only say
"Not implemented yet". They are that way in the original too.

Added in this repository:

- **Level merger** (`KSLCMerge`): opens two levels side by side and copies rooms from one into the
  other, including the assets the rooms refer to. A room only holds *numbers* of its tilesets, gradient,
  music and ambiance, so the merger decides for each asset whether the number already means the same file
  in the target, whether an identical file exists under another number, or whether the file has to be
  copied and renumbered (`uKSAssetImport.pas`). A new number is the lowest one that is free in both
  levels. Before anything is copied, the dialog lists the numbers that change and asks for a confirmation
  (`udlgAssetPlan.pas`); "Back" leaves both levels as they were. Not handled: custom object banks.
- **Lazarus build** next to the Delphi one; the same `.pas` files compile in both.
- The picture code (`TKSImage` in `uksgraphic.pas`, `uKSPixMap`) works on plain pixel arrays instead of
  Lazarus's slow `TLazIntfImage`; this also removed the blank or garbled rooms of the first Lazarus port
  (issue #7). The map view had a problem of its own under Lazarus (gtk2): a 32 bit bitmap is not drawn at
  all when its width is a multiple of 8, so the map went blank at such window widths.
- **gzip of `Map.bin` in pure Pascal** (`uKSFlate`, `uKSGz`). The original needed `zlib1.dll`; that DLL is
  still usable with the switch `KS_GZ_DLL`.
- A `Map.bin` loader that follows the length of every entry, and `World.ini` room sections with
  negative or long positions (compared with [libks](https://github.com/spindlymist/libks), see below).
- Tests (see below).

## Building

### Lazarus

Needs Lazarus 3.0 or newer with the LCL (tested with the GTK2 widgetset). The editor needs the component
package once registered:

    lazbuild --add-package-link KSLCComponents.lpk
    lazbuild KSLC.lpi          # the editor, bin/<cpu>-<os>/KSLC.exe (the .exe is part of the target name)
    lazbuild KSLCMerge.lpi     # the level merger, KSLCMerge in the project folder

Or open `KSLC.lpi` in the IDE. The editor asks for the folder of Knytt Stories when it does not know it
yet and keeps it in `KSLC.ini` next to the program; the merger has a field for it.

### Delphi

Delphi 6 and newer, Windows: [BUILD-DELPHI.md](BUILD-DELPHI.md). The project files are `KSLC.dpr`,
`KSLCMerge.dpr` and `KSLCComponents.dpk` (`KSLCComponentsOld.dpk` for Delphi 6 - 2007). The `.lfm` files are the master of the forms for Lazarus, each
form has a `.dfm` for Delphi too; `python tools/lfm2dfm.py --check` tells when the two differ.

## Tests

They run on Linux and need Free Pascal and Lazarus (`LAZBUILD_ARGS` may hold options for `lazbuild`,
for example `--pcp=<dir>`), `xvfb`, and Python 3 with numpy and Pillow.

| command | what it checks |
|---|---|
| `tests/gztest/run.sh [levels]` | the gzip code against Python's zlib, on real levels when a folder with `*.gz` Map.bin files or `*.knytt.bin` levels is given |
| `tests/maprt/run.sh [levels]` | loading and saving of `Map.bin`: damaged and foreign entries, negative positions, `World.ini` sections; real levels must come back byte for byte |
| `tests/rendercheck/run.sh` | the room view against pictures computed independently |
| `tests/mergecheck/run.sh` | merging with asset import, saving, reloading, and refusing broken files; which numbers the importer picks and reports |
| `tests/mergecheck/real_levels.sh <KS folder> <level to merge in> <level to merge into>` | the same on copies of two real levels: every merged room must render like in its own level |
| `tests/mergegui/run.sh [work folder] [confirm \| back \| noimport]` | the real `KSLCMerge` under Xvfb: level list, merge dialog with both maps, the question about changed numbers, saving; screenshots of every window are kept |
| `cd tests && fpc -Mdelphi -O2 -dKS_CHECKS -Fu.. -Fi.. KSPixMapTest.pas` and run it | the pixel buffer |

The levels of other authors are not stored in the repository; give the scripts a folder of your own.

## The level format in short

Notes made while comparing KSLC with libks. A level is a folder (or one `.knytt.bin` file) with
`Map.bin`, `World.ini` and the custom `Tilesets`, `Gradients`, `Music`, `Ambiance`, `Custom Objects`.

- `Map.bin` is a gzip file of entries `<name>\0<uint32 length><data>`. A room is named `x<X>y<Y>` (the
  numbers can be negative) and has 3006 bytes: 4 tile layers of 250 bytes, 4 object layers of 250 object
  numbers followed by 250 bank numbers, then 6 bytes of assets (tileset A, B, ambiance A, B, music,
  gradient). When loading, entries of other names and rooms shorter than 3006 bytes are skipped, and the
  extra bytes of a longer room are dropped.
- `World.ini` holds the world's settings and, in sections `[x1000y1000]`, the parameters of each room
  (shifts, warps, ...). Most levels start at x1000y1000.
- A `.knytt.bin` is a sequence of `NF<path>\0<uint32 size><data>`; the first record only names the level's
  folder, its number is not a size, and no data follow it.

## Where things come from

- **xoft** wrote KSLC; it all started from his sources (version 0.3.16, 2009-10-01).
- **comhon** (Jan Stepan) imported them into this repository, began the port to Lazarus, and wrote the first
  version of the level merger (branch `lvlmerge`).
- **Claude** (Anthropic's AI assistant) worked on the repository on comhon's request, in separate
  branches and pull requests: the pixel-buffer rendering, the pure Pascal gzip, finishing the merger with
  the asset import, the Delphi 6+ project files and compatibility code, the `Map.bin` fixes and the tests.
  The changes keep the sources of xoft as they were wherever possible, so that `git blame` still points
  to the original lines.
- [libks](https://github.com/spindlymist/libks) by spindlymist (0BSD), a Rust library for `Map.bin` and
  `.knytt.bin`, served as the reference to check the file handling. No code was taken from it.
- [StoryCrafter](https://github.com/spindlymist-knytt/storycrafter) is another, more detailed editor for
  Knytt Stories. It was looked at for ideas only; none of its code is used here (the repository states no
  licence).
- Knytt Stories is a game by Nifflas.

## Licence

The sources of KSLC that have no licence in their header are in the public domain, under the Unlicense
that xoft put into his repository; the text is in `thirdparty/LICENSE.xoft-unlicense`. The changes made
in this repository are meant for the same terms. Files of other projects keep their own licences, written
in each file (JCL: MPL 1.1; `pngimage`: see its header); see [thirdparty/README.md](thirdparty/README.md).

The `LICENSE` file in the root is the text of the GPL v3 that was added with the import of the sources,
because the About box of version 0.3.16 says the program is under the GPL.
