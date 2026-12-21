# Code inventory: what each unit needs for Android

Line counts (`wc -l`) are those of the `.pas` files on the branch this document was written on (17,463 lines
in total, without `thirdparty/` and without the `.lfm`/`.dfm` form files). "RTL only" means the unit, with everything it
uses, compiled with `fpc -Mdelphi` and no LCL search path (*verified*). "After the cut" means the same after
the three small edits of [03-core-split.md](03-core-split.md) (*verified in a scratch copy*).

| layer | lines | share |
|---|---|---|
| Core: no screen needed | 8,528 | 49 % |
| GUI controls (drawing and mouse) | 2,991 | 17 % |
| Forms and dialogs | 5,128 | 29 % |
| Platform glue | 816 | 5 % |

## Core: reusable as it is

| unit | lines | state | notes for Android |
|---|---|---|---|
| uKSPixMap | 377 | RTL only | the pixel buffer all rendering and merging works on (`$AARRGGBB`, plain memory); nothing to do |
| uKSFlate | 1,387 | RTL only | pure Pascal inflate and deflate; nothing to do |
| uKSGz | 460 | RTL only | gzip over `uKSFlate`; `ZLib1Dll` is used only when `KS_GZ_DLL` is defined; nothing to do |
| uKSFiles | 108 | RTL only | file name helpers; nothing to do |
| uKSObjects | 78 | RTL only | |
| uMultiEvent | 164 | RTL only | event lists; nothing to do |
| uKSLog | 224 | RTL only | `Windows` is used only under `KS_WINDOWS`; uses `SyncObjs`, available on Android |
| uKSImageIO | 256 | after the cut | PNG to pixmap with fcl-image (FPC) or `FMX.Graphics` (Delphi FMX branch, never compiled); the bitmap copy functions must leave this unit |
| uksgraphic | 185 | after the cut | `TKSImage` = a pixmap plus a cached `TBitmap` for drawing; the drawing part must leave this unit |
| uKSRepresentations | 2,140 | after the cut | the level model (`TKSLevel`, rooms, tilesets, objects); the only `Graphics` use was `TKSImage`. Reads and writes with file names and streams: on Android work on a copy in the app's private folder (see [04-android-platform.md](04-android-platform.md)) |
| uKSObjPass | 213 | after the cut | |
| uKSAssetImport | 671 | after the cut | the merger's asset planning and copying, path based |
| uRoomDuplicator | 509 | after the cut | |
| uReachCalc | 1,190 | after the cut | reach and passability calculation |
| uWallSwimChecker | 271 | after the cut | |
| uPassFilterCalc | 60 | after the cut | |
| uPowerupList | 235 | after the cut | |

## GUI controls: to be written again (the logic stays)

| unit | lines | what it is | notes |
|---|---|---|---|
| uKSRoomView | 1,191 | shows one room with layers, neighbours, vectors | the picture is composed in `TKSImage`/`TKSPixMap`; the `Canvas` is used for the final paint and the vector overlay (72 lines mention it). Windows messages (`CMMouseEnter`) are used for enter and leave |
| uKSMapView | 785 | the level overview, rooms as cells | draws cell by cell into a bitmap canvas (23 canvas lines) and has 19 mouse event references, which is the part that needs a touch design (pan, zoom, tap, select) |
| uKSTilesetView | 472 | tileset picker | |
| uKSObjectChooser | 327 | object picker | |
| uVectors | 216 | line, circle and rectangle overlays on the room | `Draw(TCanvas)` per shape |

The four views derive from `TGraphicControl` (no window handle, no keyboard focus; they paint on their
parent). FireMonkey's `TControl` has another paint and mouse model (no `Messages`, other canvas calls). Each
flavour (VCL, LCL, FMX) needs a small unit that copies a `TKSPixMap` into its own bitmap type and draws it;
the shared code already ends at the pixmap.

## Forms and dialogs: new user interface

| unit | lines | role | Android view |
|---|---|---|---|
| ufrmMain | 2,228 (+701 form lines) | the editor: menus, actions, toolbars, 63 menu and popup references, 48 mouse event references | the big redesign, Stage 3 |
| ufrmlevelmerger | 577 | the merger window | Stage 2, main screen |
| udlgDuplicateRooms | 406 | choose rooms and offset, preview, ask about renumbered assets | Stage 2 |
| udlgInstalledLevelList | 405 | list of installed levels | Stage 2, replaced by "import" |
| udlgMultiRoomParam | 337 | edit parameters of several rooms | Stage 3 |
| ufrmWallSwimList | 305 | wall-swim results | Stage 3 |
| ufrmShiftList, ufrmShiftsToHere | 154, 154 | shift lists | Stage 3 |
| ufrmViewPowerups | 138 | powerup overview | Stage 3 |
| udlgSettings, udlgAbout | 141, 116 | settings, about | Stage 2 (simplified) |
| udlgAssetPlan | 114 | the question about renumbered assets | Stage 2 |
| udlgroomview | 53 | room preview window | Stage 2 |

## Platform glue

| unit | lines | problem | Android replacement |
|---|---|---|---|
| uSettings | 424 | `Forms` for window positions; settings file `KSLC.ini` next to the program (`ParamStr(0)`); `Windows` metrics | split the plain settings from the window positions; store in the app's private folder |
| uKSShell | 126 | `ShellExecute` (Delphi/Windows) or `LCLIntf`/`Process` (Lazarus): open a URL, start the game | an `Intent` through JNI (open a URL, start another app) |
| uversioninfo | 59 | reads the version resource of the executable (`Fileinfo`) | a constant or the package version |
| uWebVersionCheckThread | 181 | update check with WinInet, Windows only | leave out; the store or the release page updates the app |
| KSLCComponents | 26 | Lazarus design-time registration of the controls | not needed |

`ufrmlevelmerger` also reads `Settings.ini` next to `Application.ExeName` (4 `TIniFile` uses), which has the
same problem as `uSettings`.

## Third-party code

* `thirdparty/png` (pngimage with a statically linked zlib, Win32 object files): for the Delphi 6/7 VCL builds.
  Free Pascal loads PNG with fcl-image, Delphi 2009 and newer has its own `TPngImage`, FMX uses `FMX.Graphics`.
* `thirdparty/jcl`: Windows exception logging (`KS_JCL`), not used on Android.
* `thirdparty/zlib`: the `zlib1.dll` import unit, used only with `KS_GZ_DLL`.
