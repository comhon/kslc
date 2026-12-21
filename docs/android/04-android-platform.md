# Android platform notes for KSLC

What Android changes for a level editor, apart from the toolkit. Facts have a source at the end; the rest is
design proposal.

## 1. Files and storage

A level is a folder with `Map.bin`, `World.ini` and asset folders, or one `.knytt.bin` file (a sequence of
`NF<path>\0<uint32 size><data>` records, see the README). The core reads and writes with plain file names.

Android restricts what an app may do with files outside its own folders (scoped storage). The Storage Access
Framework (SAF) lets the user pick files and folders through the system picker:

* `ACTION_OPEN_DOCUMENT` opens one file, `ACTION_CREATE_DOCUMENT` saves a new one, and
  `ACTION_OPEN_DOCUMENT_TREE` (Android 5.0 and newer) grants access to a whole folder tree. From Android 11
  the root of the internal storage and the Download folder cannot be granted as a tree.
* The result is a content URI, not a path. Pascal file calls cannot use it directly.

**Proposed model: copy in, work on the private copy, copy out.**

1. *Import* a level: the user picks a `.knytt.bin` (or a folder tree). The app unpacks it into its own
   private folder, `files/levels/<name>/`. Plain paths work there, so the core runs unchanged.
2. *Edit or merge* on the private copy. The merger keeps its backups (`MapM0.bin`) next to the level.
3. *Export*: pack back into a `.knytt.bin` and write it through `ACTION_CREATE_DOCUMENT`; or copy the folder
   into a tree the user granted.

New code needed (none exists yet in Pascal, only in the Python tests): a `.knytt.bin` reader and writer
(about 100 lines of record handling) and the SAF calls through JNI (Delphi: `Androidapi.JNI.*` and the
`TJIntent` classes; LAMW has components for it). The folder of the game itself (`Data`: Tilesets, Objects,
Gradients) is needed to render rooms; see section 3.

The settings and the `Settings.ini` of the merger must move out of the program folder (read-only on Android)
to the private folder; see `uSettings` and `ufrmlevelmerger` in [02-code-inventory.md](02-code-inventory.md).

## 2. Build and store rules

* **ABIs:** arm64-v8a is the one that matters. Delphi 13 builds 32 and 64 bit ARM; FPC has Android cross
  compilers for arm, aarch64, i386 and x86_64 (the x86_64 one is for emulators).
* **Page size:** Android 15 supports devices with 16 KB memory pages. Delphi 12.3 sets the maximum page size
  of its 64 bit ARM compiler to 16384 for that reason. For FPC and LAMW I did not check how to get 16 KB
  aligned libraries; it has to be checked in Stage 1.
* **Google Play:** Embarcadero states that API level 36.1 is required for publishing from August 2026
  and that Delphi 13.1 supplies it (12.3 supplied level 35, the requirement of August 2025). An APK
  published on GitHub has no such rule; installing it needs "install unknown apps" on the device.
* **Permissions:** with the copy-in model none beyond the picker is needed. No internet permission: the
  update check (WinInet) is dropped.

## 3. Game data

Rendering a room needs the game's `Data` folder: stock tilesets, objects and gradients. They are Nifflas's
work. They must not be bundled with the app. Options:

* The user picks the `Data` folder of their own Knytt Stories installation once (a tree grant), the app copies
  it into its private folder.
* Or the user picks a `.knytt.bin` and a separate "data pack" file they made themselves.

For playing levels on a phone, there is the open-source reimplementation YKnytt, which has had Android builds;
its Android state is not clear (a comment on its itch.io page says the Android port could not easily be made
to work again; a download site lists a version of May 2026). Whether its level folder layout and the KSLC export fit
together was not checked and is an open question for Stage 2.

## 4. Touch design of the editor (proposal)

Numbers: a room is 25 x 10 tiles of 24 px, 600 x 240 px. Android's recommended touch target is 48 dp. On
a phone in portrait (about 360 dp wide) a full room is shown at 0.6 scale, a tile is about 14 dp: three
tiles fit under one fingertip. So a plain "tap the tile" does not work on a phone; on a 10 inch tablet in
landscape (about 1000 dp wide) a room fits at 1.6 and a tile is about 38 dp, near the limit.

| desktop | touch proposal |
|---|---|
| mouse hover shows tile coordinates | a crosshair with an offset above the finger and a coordinate readout; the tile under the crosshair is edited on release |
| left click paints, right click picks or opens a menu | tools in a bottom bar (paint, erase, pick, select, fill); long press opens the context menu |
| drag paints | one-finger drag paints in paint mode, two fingers pan and pinch-zoom |
| tile and object palettes as separate windows | a sheet that slides up from the bottom, closes on pick |
| menus (63 references in the main form) | an action bar with the few frequent actions, everything else in an overflow menu |
| level map window | a screen of its own: pan, zoom, tap a cell to open the room, long press to select several |
| several windows open at once | one screen at a time on a phone; side by side on a tablet |
| Ctrl+Z | a visible undo button. **The editor has no undo history yet; touch input makes it necessary** (see below) |

**Undo:** misplaced touches are much more frequent than misplaced clicks. An undo stack on the level model
(snapshots of the 3,006-byte room records are cheap) belongs in the core and helps the desktop as well.

## 5. What the desktop Android-mode alternative changes

Android devices used with a keyboard and mouse (tablets with desktop mode, Chromebooks) can keep the desktop
interaction. If these are the targets, the editor needs fewer changes and no crosshair mode.

## Sources

* Storage Access Framework and picker intents: https://developer.android.com/training/data-storage/shared/documents-files
  and https://developer.android.com/guide/topics/providers/document-provider
* Scoped storage (Android 11): https://developer.android.com/about/versions/11/privacy/storage
* Delphi 12.3 (API level 35, 16 KB pages): https://blogs.embarcadero.com/rad-studio-12-3-brings-android-api-level-35-support-for-delphi-developers
* Delphi 13.1 (API level 36.1, Google Play from August 2026):
  https://blogs.embarcadero.com/announcing-the-availability-of-rad-studio-13-florence-update-1/
* Delphi platform status (Android 13 to 16 for Delphi 13): https://docwiki.embarcadero.com/PlatformStatus/e/
* Free Pascal Android target: https://wiki.lazarus.freepascal.org/Android
* YKnytt: https://youkaicountry.itch.io/yknytt (Android port comments: https://itch.io/post/11140674 and
  https://itch.io/post/10347357)
