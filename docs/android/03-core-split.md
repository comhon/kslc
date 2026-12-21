# Separating the GUI-free core: experiment and result

## Question

Can the logic of KSLC (level model, `Map.bin`, merger, reach and wall-swim calculation) be compiled and run
without any graphical library? That is the precondition for every Android option, and for tests without Xvfb.

## Starting point (verified)

Every unit compiled alone with `fpc -Mdelphi -Fu. -Fi.` and no LCL on the search path:

| compiles with the RTL only | stops at `Graphics` (or another GUI unit) |
|---|---|
| uKSPixMap, uKSFiles, uKSFlate, uKSGz, uKSObjects, uMultiEvent, uKSLog, uWebVersionCheckThread | uKSImageIO, uksgraphic, uKSRepresentations, **and so uKSObjPass, uKSAssetImport, uRoomDuplicator, uReachCalc, uWallSwimChecker, uPassFilterCalc, uPowerupList**; also uVectors (`Graphics`), uSettings (`Forms`), uKSShell (`LCLIntf`) |

All the algorithms stop only because they use `uKSRepresentations`, and that unit stops only at `Graphics`.

## Why `uKSRepresentations` needs `Graphics`

It does not draw. Its only dependency is the type `TKSImage` (tileset sheet, gradient, object image), and
`TKSImage` is a `TKSPixMap` (plain memory) plus two things that need a GUI library:

* a cached `TBitmap` and the methods `Draw` and `DrawOver(TCanvas ...)`;
* `KSColorToPixel(TColor)` in the same unit.

And `uKSImageIO` holds `KSPixMapToBitmap` and `KSBitmapSetSize` next to the PNG loader (which is GUI-free
under Free Pascal: fcl-image, `TFPReaderPNG`).

## The experiment

In a scratch copy of the repository (not in the repository), a switch `KS_NOGUI` removes exactly those
parts. The edits are in [core-split-experiment.diff](core-split-experiment.diff): 28 changed lines in three files
(`uKSImageIO.pas`, `uksgraphic.pas`, `uKSRepresentations.pas`). The files are CRLF; the diff applies to them
with `git apply --ignore-whitespace` (checked with `--check`), but do the edit by hand if line endings matter.

Compile (from the scratch folder):

    fpc -Mdelphi -dKS_NOGUI -Fu. -Fi. -FU/tmp/core-out uKSAssetImport.pas

### Result (verified)

With `-dKS_NOGUI` these compile with nothing but the Free Pascal RTL and fcl-image:

    uKSImageIO  uksgraphic  uKSObjPass  uKSRepresentations  uKSAssetImport
    uRoomDuplicator  uReachCalc  uWallSwimChecker  uPassFilterCalc  uPowerupList

Then the existing round-trip test program `tests/maprt/MapRT.lpr` (it uses only `SysUtils` and
`uKSRepresentations`) was compiled the same way and run by the existing checker:

    fpc -Mdelphi -dKS_NOGUI -Fu. -Fi. -FU/tmp/core-out -o/tmp/core-out/MapRT MapRT.lpr
    python3 -I tests/maprt/check_maprt.py /tmp/core-out/MapRT
    -> 174 checks, 0 failed

The linked program is not a dynamic executable (no libc, no GTK). The level model, the loader that follows
the length of every entry, the pure Pascal gzip and the saving all work without the LCL.

### What this does not show

* Nothing was run on Android or with Delphi. The units follow the Delphi 7 rules of `ksdefs.inc`, but they
  were compiled only by Free Pascal here.
* The room renderer (`uKSRoomView`) and the merger check that renders rooms (`tests/mergecheck`) still need
  the LCL; they would need the pixmap part of the renderer moved out of the control (Stage 0, step 3).
* `uSettings` and `uKSShell` were not touched.

## What the final structure should be

The switch is the fast proof. For the repository itself, a switch inside neutral classes is the wrong
end state, because each GUI flavour needs its own drawing code anyway (VCL and LCL `TCanvas`, FMX
`TCanvas`, none for a pure library). Proposed:

1. **Neutral side:** `TKSImage` keeps only the pixmap and loading (`LoadFromPNGFile`, `Clear`, `AddLayer`,
   `Changed`). Add a neutral `KSRGBToPixel(R, G, B)`.
2. **One small unit per flavour** (for example `uKSImageDraw`, with `.pas` variants chosen by the
   `KS_VCL` / `KS_LCL` / `KS_FMX` defines from `ksdefs.inc`): `KSPixMapToBitmap`, `KSBitmapSetSize`,
   `KSColorToPixel(TColor)` and `procedure KSDrawImage(Image: TKSImage; Canvas: TCanvas; X, Y: Integer;
   Back: TColor)` with the bitmap cache moved into a small helper object.
3. **Callers to change** (all in GUI units, found with `grep`): `ufrmMain` (1 call of `Img.Draw`),
   `uKSObjectChooser` (2), `uKSTilesetView` (1 `Draw`, 2 `KSColorToPixel`, 1 `KSPixMapToBitmap`, 1
   `KSBitmapSetSize`), `uKSRoomView` (3 `KSColorToPixel`, 1 `KSPixMapToBitmap`, 1 `KSBitmapSetSize`).
4. **Then** split `uSettings` (plain settings vs window positions) and `uKSShell` (URL and program start)
   so the core folder has no platform unit left.
5. **A core test target** that builds with no GUI: `tests/maprt` and a new merge test on made-up levels
   (the planning part of `uKSAssetImport` runs without rendering; `tests/mergecheck` already has a plan-only
   phase).

This is a refactor of 13 call sites plus one or two small new units, estimated in
[05-roadmap.md](05-roadmap.md) as Stage 0. Desktop builds (Delphi 6/7/11/12/13 and Lazarus) must stay
unchanged for the user; the existing tests (`maprt`, `rendercheck`, `mergecheck`, `mergegui`) are the proof.
