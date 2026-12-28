# ==============================================================================
# LASTRO NORTE — SCRIPT DE ATUALIZAÇÃO E RENDERIZAÇÃO
# Arquivo: scripts/portal/render_site.ps1
# Como usar no PowerShell (a partir da raiz do repositório):
#   .\scripts\portal\render_site.ps1
# ==============================================================================

$ErrorActionPreference = "Continue"
$RepoRoot = Split-Path -Parent (Split-Path -Parent $PSScriptRoot)
if (-not (Test-Path (Join-Path $RepoRoot "index.qmd"))) {
  $RepoRoot = "F:\Program Files\journal_economics"
}
Set-Location $RepoRoot

$RscriptCandidates = @(
  "C:\Program Files\R\R-4.6.2\bin\Rscript.exe"
) + (Get-ChildItem "C:\Program Files\R\R-*\bin\Rscript.exe" -ErrorAction SilentlyContinue | Sort-Object FullName -Descending | Select-Object -ExpandProperty FullName)
$Rscript = ($RscriptCandidates | Where-Object { Test-Path $_ } | Select-Object -First 1)
if (-not $Rscript) { $Rscript = "Rscript" }

$QuartoCandidates = @(
  "F:\Rstudio\resources\app\bin\quarto\bin\quarto.exe",
  "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe"
)
$Quarto = ($QuartoCandidates | Where-Object { Test-Path $_ } | Select-Object -First 1)
if (-not $Quarto) { $Quarto = "quarto" }

$RLibCandidates = @(
  "$env:LOCALAPPDATA\R\win-library\4.6",
  "C:\Users\Lorenzo\AppData\Local\R\win-library\4.6",
  "C:\Users\Lorenzo Costa\AppData\Local\R\win-library\4.4"
)
$RLib = ($RLibCandidates | Where-Object { Test-Path $_ } | Select-Object -First 1)
if ($RLib) { $env:R_LIBS_USER = $RLib -replace '\\', '/' }
if (Test-Path $Rscript) { $env:QUARTO_R = Split-Path -Parent $Rscript }

Write-Host "======================================================================" -ForegroundColor Cyan
Write-Host " 1/3. EXECUTANDO PIPELINE MESTRE DE DADOS, BANCO E BOLETINS (R)" -ForegroundColor Cyan
Write-Host "======================================================================" -ForegroundColor Cyan
& $Rscript "scripts/portal/atualizar_sistema_completo.R"

Write-Host "`n======================================================================" -ForegroundColor Cyan
Write-Host " 2/3. RENDERIZANDO PORTAL HTML (QUARTO: AGRO, FEED, BOLETINS E INÍCIO)" -ForegroundColor Cyan
Write-Host "======================================================================" -ForegroundColor Cyan
& $Quarto render "agro.qmd"
& $Quarto render "news.qmd" --to html
& $Quarto render "boletins.qmd" --to html
& $Quarto render "index.qmd"

Write-Host "`n======================================================================" -ForegroundColor Cyan
Write-Host " 3/3. OTIMIZANDO CACHE DE BIBLIOTECAS COMPARTILHADAS (SHARED LIBS)" -ForegroundColor Cyan
Write-Host "======================================================================" -ForegroundColor Cyan
& $Rscript "scripts/portal/otimizar_build_portal.R"

Write-Host "`n[SUCESSO] Portal Lastro Norte atualizado e renderizado na íntegra!" -ForegroundColor Green
