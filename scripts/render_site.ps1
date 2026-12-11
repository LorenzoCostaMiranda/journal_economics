# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — SCRIPT DE ATUALIZAÇÃO E RENDERIZAÇÃO
# Arquivo: scripts/render_site.ps1
# Como usar no PowerShell:
#   .\scripts\render_site.ps1
# ==============================================================================

$ErrorActionPreference = "Continue"
Set-Location "D:\Journal"

$Rscript = "C:\Program Files\R\R-4.4.1\bin\Rscript.exe"
$Quarto  = "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe"
$env:R_LIBS_USER = "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4"
$env:QUARTO_R    = "C:\Program Files\R\R-4.4.1\bin"

Write-Host "======================================================================" -ForegroundColor Cyan
Write-Host " 1/2. EXECUTANDO PIPELINE MESTRE DE DADOS, BANCO E BOLETINS (R)" -ForegroundColor Cyan
Write-Host "======================================================================" -ForegroundColor Cyan
& $Rscript "scripts/atualizar_sistema_completo.R"

Write-Host "`n======================================================================" -ForegroundColor Cyan
Write-Host " 2/2. RENDERIZANDO PORTAL HTML (QUARTO: AGRO, FEED, BOLETINS E INÍCIO)" -ForegroundColor Cyan
Write-Host "======================================================================" -ForegroundColor Cyan
& $Quarto render "agro.qmd"
& $Quarto render "news.qmd"
& $Quarto render "boletins.qmd"
& $Quarto render "index.qmd"

Write-Host "`n======================================================================" -ForegroundColor Cyan
Write-Host " 3/3. OTIMIZANDO CACHE DE BIBLIOTECAS COMPARTILHADAS (SHARED LIBS)" -ForegroundColor Cyan
Write-Host "======================================================================" -ForegroundColor Cyan
& $Rscript "scripts/otimizar_build_portal.R"

Write-Host "`n[SUCESSO] Portal JET atualizado e renderizado na íntegra!" -ForegroundColor Green
