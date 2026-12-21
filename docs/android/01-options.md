# The ways to get KSLC onto Android

All six options share one thing: the core (level model, `Map.bin`, merger logic) is plain Pascal and can
be compiled by Free Pascal and by Delphi. They differ in who draws the screen. The table first, the
reasoning after it. Sources are at the end; "not verified" means I did not try it.

| | A. Delphi + FireMonkey | B. Lazarus + LAMW | C. LCL CustomDrawn-Android | D. Core library + Kotlin UI | E. Browser (pas2js) | F. Desktop build in a Linux container |
|---|---|---|---|---|---|---|
| User interface code | new FMX forms and controls | new LAMW forms and components | the existing `.lfm` forms | new, in Kotlin (Compose or Views) | new, HTML and Pascal-to-JS | the existing one |
| Core | compiled by Delphi (Android64) | compiled by FPC (aarch64-android) | compiled by FPC | compiled by FPC into a `.so` with a C API | would have to run on the pas2js RTL | unchanged |
| Reuse of this repository | core 100 %, `KS_FMX` branch of `uKSImageIO` | core 100 % | core and, if it works, forms | core 100 % | core, with changes | everything |
| Toolchain state | current: Delphi 13.1 (API 36.1) | exists, third party, active in 2024 | in the 4.8 sources; docs are from the 0.9.x era | FPC cross compilers exist | pas2js is maintained by the FPC team | not an Android app |
| Cost | Delphi licence (a free Community Edition exists, check its terms) | free | free | free | free | free |
| Main risk | FMX build was never compiled; three controls to port | one maintainer, JNI layer, own component set | may not build at all (not verified) | two languages, an API layer to design | RTL differences, no direct file access | not a real Android solution |
| My assessment | **primary** | **fallback** | worth a one-day test only | best final UX, most work | later, if at all | stop-gap, not researched |

## A. Delphi with FireMonkey

* Delphi 13 Community Edition builds native 32 and 64 bit ARM Android apps.
* Delphi 13.1 adds Android API level 36.1; Embarcadero states that Google Play requires it from
  August 2026. Delphi 12.3 targeted API level 35. If the app goes to Google Play, you need 13.1 or newer
  (you said you have Delphi 12; for an APK downloaded from GitHub that does not matter).
* The units were written for it: `ksdefs.inc` keeps the neutral units free of generics, `for in`, inline
  variables and pointer-to-integer casts (so they compile on Delphi 7 and on 64 bit Android), and
  `uKSImageIO` has an `KS_FMX` back-end for PNG loading and bitmap copy. **That branch was written without a
  compiler.**
* What has to be written: FMX forms (the `.dfm`/`.lfm` files cannot be reused), and FMX versions of the three
  drawing controls `TKSRoomView`, `TKSMapView`, `TKSTilesetView` (see
  [02-code-inventory.md](02-code-inventory.md)). The picture itself is already composed in `TKSPixMap`, so the
  FMX control only has to copy a pixel buffer into a bitmap and draw it.

## B. Lazarus with LAMW

* LAMW creates a JNI library (`.so`) plus an APK from Lazarus, with native Android widgets (AppCompat and
  Material Design). It supports the arm, aarch64, i386 and x86_64 Android targets.
* Free Pascal 3.2.2 ships Android cross compilers for Linux and Windows hosts. Lazarus is used only as the
  editor.
* Forum posts from 2024 show LAMW 0.8.6.4 working with Lazarus 3.0, a current NDK (r27c) and recent SDK tools.
  I do not know how quickly it follows new Google Play API levels.
* The LAMW components are not LCL components, so no form is reused. The core is.

## C. LCL CustomDrawn-Android

* It is an LCL back-end written in Pascal with a small Java host that talks to the Pascal library over JNI.
  The unit tree is still in the Lazarus 4.8 sources (`lcl/interfaces/customdrawn/android`; verified by listing
  the files).
* The wiki pages describing it are old (their setup uses a Lazarus 0.9.31 virtual machine image). I could
  not confirm that it builds with a current NDK or that anyone maintains it.
* If it worked, it would reuse the most (the forms), and the touch problems would remain. One day of testing
  a hello-world form would settle it. Until then it is not part of the plan.

## D. Core as a native library, user interface in Kotlin

* FPC compiles the core into `libkscore.so`; a thin C API hands out level, room and tileset handles and
  renders a room into a pixel buffer that Kotlin turns into a `Bitmap`.
* Best touch experience and the most standard Android project. Cost: a second language, an API layer, and
  a JNI build step. It is the cleanest end state if the editor becomes a serious Android product, and the
  Stage 0 work of the plan is exactly what it needs.

## E. Browser editor with pas2js

* The Free Pascal team maintains pas2js, a Pascal to JavaScript transpiler. A browser editor would run on
  Android and on every desktop. Not evaluated beyond that: the core uses file streams and fcl-image,
  and files in a browser come only through upload and download.

## F. Desktop build in a Linux environment on the device

* The existing Lazarus build already runs on Linux. On a Chromebook, or on a phone or tablet with a Linux
  environment, it could be used with keyboard and mouse. Not researched and not tested; mentioned only
  because it costs nothing.

## Sources

* Free Pascal Android target and cross compilers: https://wiki.lazarus.freepascal.org/Android and
  https://www.freepascal.org/down/android/android-canada.var
* LAMW: https://wiki.lazarus.freepascal.org/LAMW and https://github.com/jmpessoa/lazandroidmodulewizard;
  forum posts of 2024 with LAMW 0.8.6.4, Lazarus 3.0 and NDK r27c: https://forum.lazarus.freepascal.org/index.php/topic,69647.0.html
* CustomDrawn: https://wiki.lazarus.freepascal.org/Custom_Drawn_Interface and
  https://wiki.lazarus.freepascal.org/Android_Interface
* Delphi 13 Community Edition: https://blogs.embarcadero.com/?p=197321
* Delphi 13.1, API level 36.1: https://docwiki.embarcadero.com/RADStudio/Florence/en/13_Florence_-_Release_1 and
  https://blogs.embarcadero.com/announcing-the-availability-of-rad-studio-13-florence-update-1/
* Delphi 12.3, API level 35: https://blogs.embarcadero.com/rad-studio-12-3-brings-android-api-level-35-support-for-delphi-developers
* pas2js (named in the FreeBSD status report): https://www.freebsd.org/status/report-2024-07-2024-09/fpc-lazarus
