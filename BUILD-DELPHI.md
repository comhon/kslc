# Building KSLC with Delphi

KSLC builds with Lazarus (`KSLC.lpi`, `KSLCMerge.lpi`) and with Delphi 6 and newer (Windows).
The Delphi project files are `KSLC.dpr`, `KSLCMerge.dpr` and the component package
`KSLCComponents.dpk`.

**Status:** the Delphi build has been prepared without a Delphi compiler. The sources compile with
Free Pascal in Delphi mode, the gzip code and the rendering are tested there, but nothing here has
been through `dcc32` yet. Expect to fix a few compile errors on the first try and please report them.

## What the code needs

| part | Delphi 6 - 2007 | Delphi 2009 - XE | Delphi XE2 and newer |
|---|---|---|---|
| PNG reading | `thirdparty\png` (TPNGObject of the original build) | VCL `pngimage` | VCL `Vcl.Imaging.pngimage` |
| gzip (Map.bin) | built in (`uKSFlate`, `uKSGz`) | same | same |
| crash log with stack trace | old JCL in `thirdparty\jcl`, define `KS_JCL` | JCL 2.x from the JCL installer, define `KS_JCL` (or leave it out) | same |

`zlib1.dll` is **not** needed. If you want the original DLL anyway (it was published as `zlib1.zip`
on the KSLC page of xoft.cz), define `KS_GZ_DLL` and put the DLL next to the exe; the DLL has to have
the same bitness as the exe.

Do not put `thirdparty\png` on the search path of Delphi 2009 or newer, they have their own `pngimage`.

## Delphi 6 / 7 (also 2005 - 2007)

1. Open `KSLCComponents.dpk`, compile and install it (needed to open the forms in the designer, not
   to compile the program).
2. Open `KSLC.dpr` (or the project group `KSLC.bpg`) and build. `KSLC.dof` / `KSLC.cfg` already contain
   the search path `thirdparty\jcl;thirdparty\png;thirdparty\zlib` and the define `KS_JCL`. If you do not
   want the crash log, remove `KS_JCL` in Project / Options / Directories/Conditionals.
3. From the command line: `tools\build_delphi_old.bat "C:\Program Files\Borland\Delphi7\Bin\dcc32.exe"`.

## Delphi 2009 and newer

1. Open `KSLCComponents.dpk` and install it.
2. Open `KSLC.dpr`. The IDE offers to create the `.dproj`. In the project options:
   - Search path: nothing needed (all units are in the project folder).
   - Do not define `KS_JCL` unless JCL 2.x is installed and on the library path.
3. Delphi XE2 and newer: the default unit scope names (`Vcl`, `Vcl.Imaging`, `System`, `Winapi`, ...) are
   what the code expects (`KS_UNITSCOPES` is defined automatically from `CompilerVersion`).

Win64 is expected to work (no inline assembler, no pointer-to-integer casts), but is untested.

## Forms

Each form has two files, `.lfm` for Lazarus and `.dfm` for Delphi, and the two have to say the same.

The `.dfm` of the forms of the original Delphi program are xoft's original files with only the changes
that the `.lfm` has on top of them (`TSpeedButton` instead of `TThinIcoButton`, the controls and event
handlers added since), so the positions are the old Delphi ones and the history of the files is kept.
The `.dfm` of the forms that were written in Lazarus (`udlgroomview`, `ufrmlevelmerger`) are made from the
`.lfm` by a script:

    python tools/lfm2dfm.py            # writes the .dfm that are missing
    python tools/lfm2dfm.py --check     # compares every .lfm with its .dfm, fails when they differ

After changing a form in one IDE make the same change in the other file; `--check` lists what is not the
same (controls, classes, event handlers and values; positions and sizes are not compared, because Lazarus
and Delphi write slightly different numbers for the same layout). Only standard VCL components are used.

## Compiler switches (see `ksdefs.inc`)

`KS_JCL`, `KS_GZ_DLL`, `KS_CHECKS` (keep range and overflow checking on), `KS_FPC_UNICODE`
(Free Pascal in the mode of Delphi 2009+, for checking the neutral units).

## Tests

`tests\gztest` (gzip), `tests\KSPixMapTest.pas` (pixel buffer), `tests\rendercheck`, `tests\mergecheck`:
see the header of each. They build with Free Pascal / Lazarus; `KSGzTest.pas` and `KSPixMapTest.pas` also
compile with Delphi from the command line (`dcc32 -DKS_CHECKS -I..\.. -U..\.. KSGzTest.pas`).
