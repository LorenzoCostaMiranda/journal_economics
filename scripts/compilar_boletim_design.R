# ==============================================================================
# LASTRO NORTE — COMPILADOR EDITORIAL DOS PROTÓTIPOS DE BOLETINS (PDF 9:16)
# Gera versões GRATUITAS (com borrões anti-extração) e ASSINANTES (100% abertas)
# via Microsoft Edge Headless (chromote) + Design System HTML/CSS/SVG
# ==============================================================================

.libPaths(c("C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths()))
Sys.setenv(CHROMOTE_CHROME = "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")

suppressPackageStartupMessages({
  library(chromote)
  library(jsonlite)
  library(pdftools)
})

ROOT_DIR <- "D:/Journal"
DS_DIR   <- file.path(ROOT_DIR, "boletins/design_system")
OUT_DIR  <- file.path(ROOT_DIR, "boletins/prototipos")
TMP_DIR  <- file.path(ROOT_DIR, "boletins/build_design_tmp")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TMP_DIR, recursive = TRUE, showWarnings = FALSE)

SUBSCRIBER_URL <- "https://lorenzocostamiranda.github.io/journal_economics/assinantes.html"

build_html_doc <- function(serie, layout_id, mode, builder_fn_name) {
  # Caminhos absolutos file:/// para o Chrome Headless resolver 100% offline/local
  img_prefix  <- paste0("file:///", normalizePath(file.path(ROOT_DIR, "feed/imagens"), "/"), "/")
  blur_prefix <- paste0("file:///", normalizePath(file.path(DS_DIR, "blur_assets"), "/"), "/")
  css_tokens  <- paste0("file:///", normalizePath(file.path(DS_DIR, "ln_boletim_tokens.css"), "/"))
  css_comp    <- paste0("file:///", normalizePath(file.path(DS_DIR, "ln_boletim_components.css"), "/"))
  css_lay30   <- paste0("file:///", normalizePath(file.path(DS_DIR, "ln_boletim_layouts_30.css"), "/"))
  js_engine   <- paste0("file:///", normalizePath(file.path(DS_DIR, "ln_boletim_engine.js"), "/"))

  opts_json <- jsonlite::toJSON(list(
    mode = mode,
    imgPrefix = img_prefix,
    blurPrefix = blur_prefix,
    subUrl = SUBSCRIBER_URL
  ), auto_unbox = TRUE)

  html <- paste0(
'<!DOCTYPE html>
<html lang="pt-BR">
<head>
<meta charset="utf-8" />
<title>Lastro Norte — ', serie, ' (', layout_id, ' · ', toupper(mode), ')</title>
<link rel="stylesheet" href="', css_tokens, '" />
<link rel="stylesheet" href="', css_comp, '" />
<link rel="stylesheet" href="', css_lay30, '" />
<style>
  @media screen {
    body { background: #1e293b; display: flex; flex-direction: column; align-items: center; gap: 18px; padding: 20px; }
    .lnb-page { box-shadow: 0 18px 40px rgba(0,0,0,0.45); }
  }
</style>
</head>
<body>
<div id="doc-root"></div>
<script src="', js_engine, '"></script>
<script>
  (function() {
    var opts = ', opts_json, ';
    document.getElementById("doc-root").innerHTML = window.LN_BOLETIM_ENGINE.', builder_fn_name, '("', layout_id, '", opts);
  })();
</script>
</body>
</html>'
  )

  tmp_html <- file.path(TMP_DIR, paste0(serie, "_", layout_id, "_", mode, ".html"))
  writeLines(enc2utf8(html), tmp_html, useBytes = TRUE)
  tmp_html
}

render_pdf_from_html <- function(session, html_path, pdf_path) {
  p <- session$Page$loadEventFired(wait_ = FALSE)
  session$Page$navigate(paste0("file:///", normalizePath(html_path, "/")), wait_ = FALSE)
  session$wait_for(p)
  # Aguardar fontes Google Fonts (se online) + decodificacao das imagens locais
  session$Runtime$evaluate(
    "new Promise(resolve => {
       Promise.all([
         document.fonts ? document.fonts.ready : Promise.resolve(),
         ...Array.from(document.images).map(img => img.complete ? Promise.resolve() : new Promise(r => { img.onload = r; img.onerror = r; }))
       ]).then(() => setTimeout(resolve, 250));
     })",
    awaitPromise = TRUE
  )
  pdf <- session$Page$printToPDF(
    printBackground = TRUE,
    preferCSSPageSize = TRUE,
    marginTop = 0,
    marginBottom = 0,
    marginLeft = 0,
    marginRight = 0
  )
  writeBin(jsonlite::base64_dec(pdf$data), pdf_path)
}

jobs <- list(
  list(serie = "FLASH",    layout = "F01",  mode = "free", fn = "buildFlashPrototypeHtml",    out = "FLASH_Prototipo_01_GRATUITO.pdf"),
  list(serie = "FLASH",    layout = "F01",  mode = "full", fn = "buildFlashPrototypeHtml",    out = "FLASH_Prototipo_01_ASSINANTE.pdf"),
  list(serie = "ZOOM",     layout = "Z02",  mode = "free", fn = "buildZoomPrototypeHtml",     out = "ZOOM_Prototipo_01_GRATUITO.pdf"),
  list(serie = "ZOOM",     layout = "Z02",  mode = "full", fn = "buildZoomPrototypeHtml",     out = "ZOOM_Prototipo_01_ASSINANTE.pdf"),
  list(serie = "FORECAST", layout = "FC01", mode = "full", fn = "buildForecastPrototypeHtml", out = "FORECAST_ForecasTO_Prototipo_01_ASSINANTE.pdf")
)

cat("Iniciando Edge Headless para compilar 5 prototipos...\n")
session <- ChromoteSession$new()
tryCatch({
  for (jb in jobs) {
    html_p <- build_html_doc(jb$serie, jb$layout, jb$mode, jb$fn)
    out_p  <- file.path(OUT_DIR, jb$out)
    render_pdf_from_html(session, html_p, out_p)
    info <- pdftools::pdf_info(out_p)
    sz   <- round(file.info(out_p)$size / 1024, 1)
    cat(sprintf("  [OK] %-45s | %2d pags | %6.1f KB\n", jb$out, info$pages, sz))
  }
}, finally = {
  session$close()
})

# ==============================================================================
# AUDITORIA ANTI-VAZAMENTO AUTOMÁTICA NOS PDFs GRATUITOS
# ==============================================================================
cat("\nExecutando auditoria de seguranca anti-extracao nos PDFs GRATUITOS...\n")
secret_markers <- list(
  "FLASH_Prototipo_01_GRATUITO.pdf" = c("R$ 8,40", "5,45", "3,68", "4,25"),
  "ZOOM_Prototipo_01_GRATUITO.pdf"  = c("6,8% ao ano", "R$ 1,18 bi", "R$ 0,89 bi", "R$ 0,74 bi", "12,8 mi", "11,4 mi")
)

leaks <- 0L
for (fname in names(secret_markers)) {
  fpath <- file.path(OUT_DIR, fname)
  txt <- paste(pdftools::pdf_text(fpath), collapse = "\n")
  for (needle in secret_markers[[fname]]) {
    # Permitir menção só se NÃO estiver no contexto secreto — aqui escolhemos trechos 100% exclusivos das áreas borradas
    if (grepl(needle, txt, fixed = TRUE)) {
      cat(sprintf("  [ALERTA VAZAMENTO] '%s' encontrado na camada de texto de %s!\n", needle, fname))
      leaks <- leaks + 1L
    }
  }
  # Conferir presença da pílula de cadeado e ausência de texto dummy dos PNGs
  has_lock <- grepl("Exclusivo para assinantes", txt, fixed = TRUE)
  has_lorem <- grepl("Lorem ipsum", txt, fixed = TRUE)
  cat(sprintf("  [AUDITORIA] %-35s | Cadeado no PDF: %s | Lorem vazado: %s\n",
              fname, ifelse(has_lock, "SIM", "NAO"), ifelse(has_lorem, "SIM", "NAO")))
}

if (leaks == 0L) {
  cat("AUDITORIA PASSOU: 0 vazamentos detectados nos arquivos gratuitos.\n")
} else {
  stop("Falha na auditoria de seguranca!")
}

# Limpar HTMLs temporários
unlink(TMP_DIR, recursive = TRUE)
