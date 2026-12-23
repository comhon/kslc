# Building KSLC with Delphi

KSLC builds with Lazarus (`KSLC.lpi`, `KSLCMerge.lpi`) and with Delphi 6 and newer (Windows).
The Delphi project files are `KSLC.dpr`, `KSLCMerge.dpr` and the component package
`KSLCComponents.dpk` (Delphi 2009 and newer) or `KSLCComponentsOld.dpk` (Delphi 6 - 2007).

**Status:** the Delphi build has been prepared without a Delphi compiler. The sources compile with
Free Pascal in Delphi mode, the gzip code and the rendering are tested there, but nothing here has
been through `dcc32` yet. Expect to fix a few compile errors on the first try and please report them.
The first Delphi 11 run found three things, fixed since: the units that got `TPoint` and `TRect` from
`Windows` in the original needed `Types`, the old JCL cannot be built by Delphi 2009+, and the IDE
cannot handle conditional directives in the `contains` list of a package. Nothing past that has been seen yet.

## What the code needs

| part | Delphi 6 - 2007 | Delphi 2009 - XE | Delphi XE2 and newer |
|---|---|---|---|
| PNG reading | `thirdparty\png` (TPNGObject of the original build) | VCL `pngimage` | VCL `Vcl.Imaging.pngimage` |
| gzip (Map.bin) | built in (`uKSFlate`, `uKSGz`) | same | same |
| unhandled exceptions in the Log tab | `uKSCrashLog`: class, message, address (no library) | same | same |
| crash log with stack trace (optional) | old JCL in `thirdparty\jcl`, define `KS_JCL` | JCL 2.x from the JCL installer, define `KS_JCL2` | same |

`zlib1.dll` is **not** needed. If you want the original DLL anyway (it was published as `zlib1.zip`
on the KSLC page of xoft.cz), define `KS_GZ_DLL` and put the DLL next to the exe; the DLL has to have
the same bitness as the exe. The component package does not need it; if you define `KS_GZ_DLL` for the
package too, add `thirdparty\zlib` to its search path.

Do not put `thirdparty\png` on the search path of Delphi 2009 or newer, they have their own `pngimage`.

## Delphi 6 / 7 (also 2005 - 2007)

1. Open `KSLCComponentsOld.dpk` (not `KSLCComponents.dpk`: that one is for Delphi 2009 and newer and has no
   PNG unit), compile and install it (needed to open the forms in the designer, not to compile the program).
2. Open `KSLC.dpr` (or the project group `KSLC.bpg`) and build. `KSLC.dof` / `KSLC.cfg` already contain
   the search path `thirdparty\jcl;thirdparty\png;thirdparty\zlib` and the define `KS_JCL`. If you do not
   want the crash log, remove `KS_JCL` in Project / Options / Directories/Conditionals.
3. From the command line: `tools\build_delphi_old.bat "C:\Program Files\Borland\Delphi7\Bin\dcc32.exe"`.

## Delphi 2009 and newer

1. Open `KSLCComponents.dpk` and install it.
2. Open `KSLC.dpr`. The IDE offers to create the `.dproj`. In the project options:
   - Search path: nothing needed (all units are in the project folder).
   - `KS_JCL` is ignored here (the IDE takes it over from the old `KSLC.dof`, but the JCL in `thirdparty` is
     too old for these versions). Define `KS_JCL2` only if JCL 2.x is installed and on the library path.
   - Remove `thirdparty\jcl;thirdparty\png;thirdparty\zlib` from the search path if the IDE took it over
     from `KSLC.dof` (needed for Delphi 2009 - XE, harmless but useless from XE2 on).
3. Delphi XE2 and newer: the default unit scope names (`Vcl`, `Vcl.Imaging`, `System`, `Winapi`, ...) are
   what the code expects (`KS_UNITSCOPES` is defined automatically from `CompilerVersion`).

Win64 is expected to work (no inline assembler, no pointer-to-integer casts), but is untested.

## Crash log

Exceptions that nobody handled are written to the Log tab by `uKSCrashLog` (class, message, address; in the
Lazarus build also a call stack, with line numbers when it is built with debug info). It needs nothing
extra and is the same in Delphi and in Lazarus. It is installed by `InstallCrashLog` in `KSLC.dpr` and
`KSLC.lpr`; define `KS_NO_CRASHLOG` to leave it out.

A call stack in Delphi comes from an optional tool beside it:

- JCL (`KS_JCL` for Delphi 6 - 2007, `KS_JCL2` for newer ones, see above): the old crash dialog with the link to the
  bug forum and a stack trace in the Log.
- madExcept: enable it in the IDE (Project / madExcept settings). Its settings go to `KSLC.mes`, which belongs in
  the repository. madExcept patches the exe after the build, so a build from the command line has to run
  `madExceptPatch.exe` afterwards. The combination with `uKSCrashLog` has not been tried; if madExcept does not
  show its dialog for an exception, define `KS_NO_CRASHLOG`.

## Forms

Each form has two files, `.lfm` for Lazarus and `.dfm` for Delphi, and the two have to say the same.

The `.dfm` of the forms of the original Delphi program are xoft's original files with only the changes
that the `.lfm` has on top of them (`TSpeedButton` instead of `TThinIcoButton`, the controls and event
handlers added since), so the positions are the old Delphi ones and the history of the files is kept.
The `.dfm` of the forms that were written in Lazarus (`udlgroomview`, `ufrmlevelmerger`) are made from the
`.lfm` by a script:

    python tools/lfm2dfm.py            # writes the .dfm that are missing
    python tools/lfm2dfm.py --check     # compares every .lfm with its .dfm, fails when they differ
    python tools/lfm2dfm.py --sync      # brings the existing .dfm up to date with the .lfm, then checks

After changing a form in Lazarus run `tools/sync_forms.sh` (Windows: `tools\sync_forms.bat`), which is
`--sync`. It copies changed values and event handlers into the `.dfm`, adds the controls that are new in
the `.lfm` (with the position they have there) and removes the ones that are gone, and leaves the
positions and sizes of the other controls as they are, so the history of the files stays readable.
A plain property that is new in the `.lfm` (`Visible = False`) is copied too, except the ones that only
the LCL has (`LCL_ONLY` in the script; add a name there when the Delphi IDE complains about a property
when it loads a form). A property that is only in the `.dfm` stays, because it can be one that only
Delphi has (`BevelKind`); `--verbose` lists them. Nothing is written when the two already agree. After changing a form in Delphi make the same change in
the `.lfm` by hand; `--check` lists what is not the same (controls, classes, event handlers and values;
positions and sizes are not compared, because Lazarus and Delphi write slightly different numbers for
the same layout). Only standard VCL components are used.

## Compiler switches (see `ksdefs.inc`)

`KS_JCL`, `KS_JCL2`, `KS_NO_CRASHLOG`, `KS_GZ_DLL`, `KS_CHECKS` (keep range and overflow checking on), `KS_FPC_UNICODE`
(Free Pascal in the mode of Delphi 2009+, for checking the neutral units).

## Tests

`tests\gztest` (gzip), `tests\KSPixMapTest.pas` (pixel buffer), `tests\rendercheck`, `tests\mergecheck`:
see the header of each. They build with Free Pascal / Lazarus; `KSGzTest.pas` and `KSPixMapTest.pas` also
compile with Delphi from the command line (`dcc32 -DKS_CHECKS -I..\.. -U..\.. KSGzTest.pas`).
