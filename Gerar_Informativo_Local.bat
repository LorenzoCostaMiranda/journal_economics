@echo off
chcp 65001 > nul
cd /d "%~dp0"
set "RSCRIPT_EXE=C:\Program Files\R\R-4.6.2\bin\x64\Rscript.exe"
if not exist "%RSCRIPT_EXE%" (
  for /d %%D in ("C:\Program Files\R\R-*") do (
    if exist "%%~D\bin\x64\Rscript.exe" set "RSCRIPT_EXE=%%~D\bin\x64\Rscript.exe"
  )
)
if not exist "%RSCRIPT_EXE%" set "RSCRIPT_EXE=Rscript"
echo ============================================================
echo  LASTRO NORTE - GERADOR LOCAL DE PREVISAO (INFORMATIVO DIARIO)
echo ============================================================
echo.
"%RSCRIPT_EXE%" "%~dp0scripts\informativo_diario\gerar_informativo.R" --dry-run --forcar
echo.
echo Pressione qualquer tecla para fechar...
pause > nul
