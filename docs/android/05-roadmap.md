# Roadmap for an Android version

The stages below are ordered so that every stage is useful on its own and ends with a check that can be run.
Effort figures are **estimates in working days for one developer who knows the code**, derived from line
and call-site counts. They are not measurements and not promises; the first real number will come out of
Stage 1.

## Stage 0: a GUI-free core (desktop only)

Goal: the logic compiles and tests without a graphical library, and the desktop builds do not change.

| step | work |
|---|---|
| 0.1 | Move the drawing out of `TKSImage` and `uKSImageIO` into one small unit per flavour (VCL, LCL, FMX); add `KSRGBToPixel`; change the 13 call sites ([03-core-split.md](03-core-split.md)) |
| 0.2 | Split `uSettings` (plain settings / window positions) and `uKSShell`; move the settings files out of the program folder |
| 0.3 | Move the pixmap part of `TKSRoomView` (the `Redraw*` methods, `RecomposeRoomImg`) into a neutral renderer, so a room can be rendered into a `TKSPixMap` without a control |
| 0.4 | A core test target without Xvfb: `maprt`, `gztest`, plan-only merge, and the render comparison of `rendercheck` using the neutral renderer |
| 0.5 | An undo stack on the level model (snapshots of room records), with tests; useful on the desktop too |

Effort: 6 to 10 days (0.1 and 0.2: 3 to 5; 0.3: 2 to 3; 0.4: 1 to 2; 0.5: 2 to 3).
Done when: all existing tests pass on Lazarus 3.0 and 4.8, `uKSAssetImport` and its dependencies compile
with the RTL and fcl-image only, and the GUI-free tests run in one command. Delphi stays *unverified* until you
compile it.

## Stage 1: prove the core on Android (decides the toolchain)

| step | work | who |
|---|---|---|
| 1.1 | Install the FPC 3.2.2 Android cross compiler and the NDK; build the core test program for aarch64-android and x86_64-android | me, if the sandbox can get the NDK; otherwise a script for you |
| 1.2 | Run it on an emulator or a device through `adb push` and `adb shell`: round trip, gzip, plan-only merge | you (device), scripts from me |
| 1.3 | Compile the core units with the Delphi Android64 compiler; run the same checks in a minimal FMX test app that writes the results to the log | you (Delphi) |
| 1.4 | A hello-world FMX app (and, if wanted, a LAMW app) that renders one real room from a pixmap into a bitmap on the screen; measure frame time and memory on a real device | you and me |
| 1.5 | Test LCL-CustomDrawn-Android with a hello-world form (one day, optional) | you or me |

Effort: 5 to 8 days, most of it toolchain setup.
Done when: round trip and gzip pass on a device built by FPC and by Delphi, one real room is drawn on
the screen by FMX, and a written decision about the toolchain exists.

## Stage 2: level merger and viewer on Android

| step | work |
|---|---|
| 2.1 | `.knytt.bin` reader and writer (new, with tests against the real files; compare with the format notes in the README) |
| 2.2 | Import and export through the picker (SAF) and the private level folder ([04-android-platform.md](04-android-platform.md)) |
| 2.3 | Game data setup: pick the `Data` folder once, copy to private storage |
| 2.4 | The room view control and the map overview, read only, with pan and zoom |
| 2.5 | The merger flow: two levels, choose rooms and offset, preview, the question about renumbered assets, save with backup, export |
| 2.6 | Simplified settings and about screen |

Effort: 14 to 23 days.
Done when: on a device, a real level can be imported, rooms of it merged into another level, and the result
exported, opens in the desktop KSLC and renders room for room as before (the checks of `tests/mergecheck/real_levels.sh`
run on the exported result).

## Stage 3: the touch editor

| step | work |
|---|---|
| 3.1 | Paint, erase, pick, fill, select on tile and object layers, crosshair mode, undo button |
| 3.2 | Tile and object palettes as sheets; layer visibility; neighbour display |
| 3.3 | Level map: select, move, copy rooms |
| 3.4 | Room parameters: shifts, warps, powerups, flags (the dialogs that today are windows) |
| 3.5 | Wall swim and reach checks as result lists |
| 3.6 | Usability test on a phone and a tablet with someone who builds levels |

Effort: 35 to 50 days. This is the part where a design decision (phone or tablet first, with or without
a mouse) changes the size most.

## Stage 4: release

Signing, API level 36.1 (Delphi 13.1 or newer for Google Play), store listing or GitHub release, privacy
statement (no data leaves the device). Effort 3 to 5 days.

## Test strategy

| layer | how | can run in the sandbox |
|---|---|---|
| core logic | existing and new console tests on Linux, no GUI | yes |
| core on Android | the same test binaries built by FPC for Android, run by `adb shell` on an emulator or device | build: maybe (NDK needed); run: no, needs your device |
| rendering | compare `TKSPixMap` output with the numpy reference, as `rendercheck` does today | yes, after Stage 0.3 |
| user interface | emulator or device screenshots (`adb exec-out screencap -p`) and scripted taps (`adb shell input tap`), compared to expected screens | no |
| compatibility | exported levels opened by the desktop KSLC and by the game | desktop part yes, game part needs the game |

Each stage keeps the desktop tests green on Lazarus 3.0 and 4.8.

## Branch plan

Same rules as before: separate branches stacked on the existing ones, draft pull requests, nothing merged
by me, only new branches pushed.

    android-docs            this documentation              (base: merger-renumber-confirm)
    android-core-nogui      Stage 0
    android-spike           Stage 1 scripts, build files and the written result
    android-merger          Stage 2
    android-editor          Stage 3

## Risks

| risk | effect | mitigation |
|---|---|---|
| the `KS_FMX` back-end was never compiled | Stage 1 finds errors in `uKSImageIO` | it is the first thing Stage 1 compiles; small unit |
| Delphi 12 cannot target the API level Google Play requires | no Play release with 12 | sideload APK from GitHub, or Delphi 13.1+ (the Community Edition exists; check its terms) |
| touch editing of 24 px tiles on a phone | poor usability | crosshair mode, zoom, tablet first, early usability test (3.6) |
| SAF and JNI complexity | delays in Stage 2 | import a single file first (`ACTION_OPEN_DOCUMENT`), trees later; use the existing JNI wrappers of the toolkit |
| game data licence | cannot bundle the `Data` folder | the user supplies it, see [04-android-platform.md](04-android-platform.md) |
| `.knytt.bin` written by KSLC is not accepted by the game or YKnytt | export is useless | test against real files and the game early (2.1); keep folder export as a second path |
| no Android device in my environment | I cannot test the user interface here | scripts that you run with one command; screenshots and logs come back to me |
| performance of pixel composition on a phone | slow redraw | measure in 1.4; the room view already keeps one picture per layer and recomposes them |

## What I need from you before Stage 1

1. The toolchain decision, or the go-ahead to prototype both.
2. A device or emulator image you can use (Android version and architecture), and whether Delphi 12 or 13 is
   the one to use for the Android build.
3. Which of phone, tablet, and keyboard and mouse matter.
