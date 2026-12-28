@echo off
title Lastro Norte Studio - Servidor Local Unificado
cd /d "%~dp0"
set "RSCRIPT_EXE=C:\Program Files\R\R-4.6.2\bin\x64\Rscript.exe"
if not exist "%RSCRIPT_EXE%" (
  for /d %%D in ("C:\Program Files\R\R-*") do (
    if exist "%%~D\bin\x64\Rscript.exe" set "RSCRIPT_EXE=%%~D\bin\x64\Rscript.exe"
  )
)
if not exist "%RSCRIPT_EXE%" set "RSCRIPT_EXE=Rscript"
"%RSCRIPT_EXE%" "%~dp0scripts\portal\iniciar_studio_local.R"
pause
