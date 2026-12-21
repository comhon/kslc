# KSLC on Android: conversion documents

**Status: planning only.** No code was changed for these documents, nothing was built for Android, and
no Android device, emulator or Delphi was available. Everything marked *verified* was run on Linux with
Free Pascal 3.2.2 and the LCL of Lazarus 3.0 and 4.8. Everything else comes from the sources listed in each
document, or is an estimate and says so.

| file | what it holds |
|---|---|
| [README.md](README.md) | this summary, the recommendation, the decisions that are yours |
| [01-options.md](01-options.md) | the ways to get KSLC onto Android, compared |
| [02-code-inventory.md](02-code-inventory.md) | every unit: size, what it needs, what has to change |
| [03-core-split.md](03-core-split.md) | the experiment that separates the GUI-free core, with its result and diff |
| [04-android-platform.md](04-android-platform.md) | storage, permissions, store rules, game data, touch design |
| [05-roadmap.md](05-roadmap.md) | stages, acceptance checks, risks, test strategy, branch plan |

## Summary

1. **About half of the code can be reused unchanged.** Of 17,463 lines of Pascal (without third-party code),
   8,528 lines (49 %) are the *core*: level model, `Map.bin` reading and writing, the pure Pascal gzip, the
   asset import of the merger, room duplication, reach and wall-swim calculation. The remaining lines are
   GUI controls (2,991), forms and dialogs (5,128) and platform code (816).
2. **The core is one small step away from being GUI-free.** All of it depends on one unit
   (`uKSRepresentations`), which only needs `Graphics` because `TKSImage` can draw itself on a canvas.
   After cutting that out of three units (28 changed lines in a scratch copy), ten core units compile with
   the Free Pascal RTL and fcl-image alone, and the `Map.bin` round-trip test passes without the LCL
   (174 checks, 0 failed). *Verified*, details in [03-core-split.md](03-core-split.md).
3. **The user interface has to be rebuilt in any case.** The editor is a desktop program (63 menu and popup
   references and 48 mouse event references in `ufrmMain` alone); a touch version needs its own design.
   The level merger is a much smaller flow (one level list, one dialog, one question) and is the natural
   first Android app.
4. **Toolchain.** Free Pascal 3.2.2 has official Android cross compilers (aarch64 and x86_64 are packaged
   for Linux hosts). Delphi 13 builds 32 and 64 bit ARM Android apps; 13.1 adds the API level 36.1 that
   Google Play requires from August 2026. LAMW (Lazarus Android Module Wizard) is a third-party framework
   for Lazarus. See [01-options.md](01-options.md).

## Recommendation

* **Stage 0 (no Android needed): make the core GUI-free** on the desktop branches. It has value on its own
  (tests without Xvfb, a smaller build) and it is what every Android path needs.
* **Stage 1: prove the core on Android** by cross-compiling it with FPC and running the round-trip test on
  a device or emulator, and by compiling the same units with Delphi for Android. This decides the toolchain
  with facts instead of guesses.
* **Stage 2: an Android level merger and level viewer** (import a level, preview rooms, merge with the
  confirmation of changed asset numbers, export). Small user interface, real value.
* **Stage 3: the touch editor.** Largest part; needs the design work in
  [04-android-platform.md](04-android-platform.md).
* **User interface toolchain:** Delphi FireMonkey is the primary candidate, because the units were already
  written to its rules (`ksdefs.inc`, the `KS_FMX` branch of `uKSImageIO`) and you have Delphi. Lazarus with
  LAMW is the fallback when Delphi is not an option. Decide after Stage 1.

## Decisions that are yours

1. Toolchain for the user interface (Delphi FMX, LAMW, or both prototyped in Stage 1).
2. Target devices: phones, tablets, or both; with or without keyboard and mouse (affects the editor design
   most).
3. Lowest Android version. The platform status page of Delphi 13 lists Android 13 to 16; FPC and LAMW can
   target older ones.
4. How the game data (`Data` folder: tilesets, objects, gradients) gets onto the device. It is Nifflas's
   work and is not to be bundled; see [04-android-platform.md](04-android-platform.md).
5. Distribution: APK from GitHub only, or Google Play (then API level 36.1 and Delphi 13.1 or newer apply).
6. Whether the merger moves into the KSLC menu on the desktop (earlier idea) before or after the Android work.

## What is not known

* Nobody has compiled the Delphi build yet (see `BUILD-DELPHI.md`), and the `KS_FMX` branch was written
  without a compiler. Stage 1 is where this gets tested.
* I could not confirm that LCL-CustomDrawn-Android (still present in the Lazarus 4.8 sources) builds or is
  maintained, and I know LAMW only from its documentation and forum posts.
* The effort figures in [05-roadmap.md](05-roadmap.md) are estimates from line counts, not measurements.
