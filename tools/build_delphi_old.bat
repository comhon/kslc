@echo off
rem Builds KSLC.exe and KSLCMerge.exe with the command line compiler of Delphi 6 / 7.
rem   build_delphi_old.bat [path to dcc32.exe]
rem The options (search path, define KS_JCL) are in KSLC.cfg and KSLCMerge.cfg.
rem The resource files KSLC.res and KSLCMerge.res are made by the IDE; when they are missing build
rem them from KSLC.rc and KSLCMerge.rc with brcc32 first (done below).
setlocal
set DCC=%1
if "%DCC%"=="" set DCC=dcc32
cd /d "%~dp0.."
where brcc32 >nul 2>nul
if not errorlevel 1 (
	if not exist KSLC.res brcc32 KSLC.rc
	if not exist KSLCMerge.res brcc32 KSLCMerge.rc
)
"%DCC%" -B -Q KSLC.dpr
if errorlevel 1 goto failed
"%DCC%" -B -Q KSLCMerge.dpr
if errorlevel 1 goto failed
echo Done.
goto :eof
:failed
echo Build failed.
exit /b 1
