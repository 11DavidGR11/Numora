@echo off
rem ---------------------------------------------------------------------------
rem Abrir Numora.bat -- start Numora with a double click, without RStudio.
rem
rem Numora opens in your browser and runs while this window stays open:
rem closing it closes Numora. Each application has its own window, so Numora
rem and BioTracker can be open at the same time.
rem R is looked up in the Windows registry, the PATH and Program Files.
rem If an R package is missing or too old, it asks before downloading it
rem (Y/N): it only downloads it if the answer is yes.
rem ---------------------------------------------------------------------------
setlocal
title Numora
rem The folder icon: Windows only shows it when the folder is read-only and
rem desktop.ini is a system file, and copying or unzipping the folder loses
rem both. Set again on every start; nothing else changes.
attrib +r "%~dp0." >nul 2>&1
if exist "%~dp0desktop.ini" attrib +s +h "%~dp0desktop.ini" >nul 2>&1
set "RSCRIPT="
for %%K in (HKCU HKLM) do if not defined RSCRIPT (
  for /f "tokens=2,*" %%a in ('reg query "%%K\SOFTWARE\R-core\R" /v InstallPath 2^>nul ^| find "InstallPath"') do (
    if exist "%%b\bin\Rscript.exe" set "RSCRIPT=%%b\bin\Rscript.exe"
  )
)
if not defined RSCRIPT for /f "delims=" %%i in ('where Rscript.exe 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%i"
if not defined RSCRIPT for /f "delims=" %%d in ('dir /b /ad /o-n "%ProgramFiles%\R\R-*" 2^>nul') do (
  if not defined RSCRIPT if exist "%ProgramFiles%\R\%%d\bin\Rscript.exe" set "RSCRIPT=%ProgramFiles%\R\%%d\bin\Rscript.exe"
)
if not defined RSCRIPT (
  echo No se encuentra R en este ordenador / R was not found on this computer.
  echo Instala R / Install R: https://cran.r-project.org
  pause
  exit /b 1
)
echo Abriendo Numora en el navegador. Deja esta ventana abierta mientras lo usas:
echo al cerrarla se cierra Numora.
echo Opening Numora in your browser. Keep this window open while you use it:
echo closing it closes Numora.
echo.
"%RSCRIPT%" "%~dp0R\run.R"
if errorlevel 1 pause
