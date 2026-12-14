@echo off
chcp 65001 > nul
cd /d "D:\Journal"
echo ============================================================
echo  LASTRO NORTE - GERADOR LOCAL DE PREVISAO (INFORMATIVO DIARIO)
echo ============================================================
echo.
"C:\Program Files\R\R-4.4.1\bin\x64\Rscript.exe" "D:\Journal\scripts\informativo_diario\gerar_informativo.R" --dry-run --forcar
echo.
echo Pressione qualquer tecla para fechar...
pause > nul
