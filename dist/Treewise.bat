@echo off
REM Windows launcher. Double-click this file.
REM Rscript is often not on the PATH, so the usual install locations are checked.

cd /d "%~dp0"

set "RSCRIPT="

where Rscript >nul 2>&1
if %errorlevel%==0 set "RSCRIPT=Rscript"

if not defined RSCRIPT (
  for /d %%D in ("%ProgramFiles%\R\R-*") do set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  for /d %%D in ("%ProgramFiles(x86)%\R\R-*") do set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*") do set "RSCRIPT=%%D\bin\Rscript.exe"
)

if not defined RSCRIPT (
  echo.
  echo R was not found on this computer.
  echo Install it from https://cloud.r-project.org and run Treewise again.
  echo.
  pause
  exit /b 1
)

echo Starting Treewise. Leave this window open while you use it.
echo.
"%RSCRIPT%" launch.R

echo.
echo Treewise has stopped.
pause
