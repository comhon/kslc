// ksdefs.inc - common compiler switches for all KSLC units that must build with
// Delphi 7, Delphi 11 (VCL and FMX / Android) and Free Pascal / Lazarus.
//
// Include it as the FIRST thing after the unit name:   $I ksdefs.inc
// (written as a normal include directive in the unit; not repeated here because
// directives inside comments are easy to get wrong)
//
// Defines it may set:
//   KS_FPC      - Free Pascal / Lazarus
//   KS_INLINE   - compiler supports the inline directive (not Delphi 7)
//   KS_UNICODE  - string = UnicodeString (Delphi 2009 and newer)
//   KS_UNITSCOPES - unit names carry scopes (Delphi XE2+, e.g. Vcl.Graphics)
//   KS_FMX      - FireMonkey build; the project must define it (project options)
//   KS_VCL      - VCL build (default for Delphi when KS_FMX is not defined)
//   KS_LCL      - LCL build (default for FPC when KS_FMX is not defined)
//   KS_WINDOWS  - Windows target (MSWINDOWS on old Delphi, WINDOWS on Free Pascal and Delphi XE2+)
//   KS_UNIX     - Linux / macOS / Android target (UNIX, LINUX or POSIX)
//   KS_FPC_UNICODE - (set by you, Free Pascal only) compile in the mode of Delphi 2009+ (string = UnicodeString),
//                 to check the neutral units for Unicode problems without Delphi
//   KS_CHECKS   - (set by you) keep range and overflow checking on, for tests
//
// Defines you may set in the project options:
//   KS_JCL      - build with the JEDI Code Library for exception logging (KSLC.dpr, Delphi 6 - 2007: the old
//                 copy in thirdparty; ignored by Delphi 2009 and newer, see KS_JCL2)
//   KS_JCL2     - Delphi 2009 and newer: build with the JCL 2.x installed in the IDE
//   KS_GZ_DLL   - read and write Map.bin through zlib1.dll instead of the built-in gzip (uKSGz)
//   KS_NO_CRASHLOG - do not install the exception logger of uKSCrashLog (for example when another tool
//                 takes over the exceptions)
//
// Rules for the "neutral" units (uKSPixMap and friends): no generics, no for-in,
// no inline variable declarations, no NativeInt or PtrUInt, no pointer-to-integer
// casts, no POINTERMATH. That keeps them compiling on Delphi 7 and on 64-bit Android.

{$IFDEF FPC}
  {$IFDEF KS_FPC_UNICODE}
    {$MODE DELPHIUNICODE}
  {$ELSE}
    {$MODE DELPHI}
  {$ENDIF}
  {$DEFINE KS_FPC}
  {$DEFINE KS_INLINE}
  {$IFNDEF KS_FMX}
    {$DEFINE KS_LCL}
  {$ENDIF}
{$ELSE}
  {$IFDEF CONDITIONALEXPRESSIONS}
    {$IF CompilerVersion >= 17.0}
      {$DEFINE KS_INLINE}
    {$IFEND}
    {$IF CompilerVersion >= 20.0}
      {$DEFINE KS_UNICODE}
    {$IFEND}
    {$IF CompilerVersion >= 23.0}
      {$DEFINE KS_UNITSCOPES}
    {$IFEND}
  {$ENDIF}
  {$IFNDEF KS_FMX}
    {$DEFINE KS_VCL}
  {$ENDIF}
{$ENDIF}

{$IFDEF MSWINDOWS}
  {$DEFINE KS_WINDOWS}
{$ENDIF}
{$IFDEF WINDOWS}
  {$DEFINE KS_WINDOWS}
{$ENDIF}
{$IFDEF UNIX}
  {$DEFINE KS_UNIX}
{$ENDIF}
{$IFDEF LINUX}
  {$DEFINE KS_UNIX}
{$ENDIF}
{$IFDEF POSIX}
  {$DEFINE KS_UNIX}
{$ENDIF}

// KS_JCL is also in the old Delphi 7 project options (KSLC.dof), and the IDE of a newer Delphi takes those
// over into its own project file. The JCL 1.x copy in thirdparty is too old for Delphi 2009 and newer,
// so there KS_JCL is dropped, and only KS_JCL2 turns the crash log on (with the JCL of the IDE).
{$IFDEF KS_UNICODE}
  {$UNDEF KS_JCL}
  {$IFDEF KS_JCL2}
    {$DEFINE KS_JCL}
  {$ENDIF}
{$ENDIF}

{$IFNDEF KS_CHECKS}
  {$R-}
  {$Q-}
{$ENDIF}
