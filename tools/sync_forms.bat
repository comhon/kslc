@echo off
rem Run after editing a form in Lazarus (or Delphi): brings the .dfm files up to date with the .lfm files
rem and checks that the two agree. Without arguments all forms, otherwise only the given .lfm files.
rem   sync_forms.bat [udlgAbout.lfm ...]
cd /d "%~dp0.."
where py >nul 2>nul
if not errorlevel 1 (
	py -3 tools\lfm2dfm.py --sync %*
) else (
	python tools\lfm2dfm.py --sync %*
)
exit /b %errorlevel%
