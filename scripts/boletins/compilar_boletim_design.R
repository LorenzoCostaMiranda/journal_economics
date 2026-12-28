# ==============================================================================
# LASTRO NORTE — COMPILADOR EDITORIAL DOS BOLETINS (PDF 9:16)
# Compila os 7 Boletins FLASH reais (14 PDFs: Gratuito + Assinante) + ZOOM/FORECAST
# via Microsoft Edge Headless (chromote) + Auditoria Anti-Extração & Anti-Overflow
# ==============================================================================

.libPaths(unique(c(
  Sys.getenv("R_LIBS_USER"),
  "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6",
  "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4",
  .libPaths()
)))
Sys.setenv(CHROMOTE_CHROME = "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")

suppressPackageStartupMessages({
  library(chromote)
  library(jsonlite)
  library(pdftools)
})

ROOT_DIR <- getwd()
for (cand in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand, "index.qmd"))) { ROOT_DIR <- cand; break }
}
setwd(ROOT_DIR)

DS_DIR   <- file.path(ROOT_DIR, "boletins/design_system")
OUT_DIR  <- file.path(ROOT_DIR, "boletins/prototipos")
TMP_DIR  <- file.path(ROOT_DIR, "boletins/build_design_tmp")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TMP_DIR, recursive = TRUE, showWarnings = FALSE)

SUBSCRIBER_URL <- "https://lorenzocostamiranda.github.io/journal_economics/assinantes.html"

# Atualiza payloads reais antes de compilar
source(file.path(ROOT_DIR, "scripts/boletins/gerar_payload_flash.R"), encoding = "UTF-8")
payloads_flash <- gerar_todos_payloads_flash(DS_DIR)

build_html_doc <- function(serie, research_id, layout_id, mode, builder_fn_name, payload_obj = NULL) {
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

  call_js <- if (!is.null(payload_obj)) {
    payload_json <- jsonlite::toJSON(payload_obj, auto_unbox = TRUE, null = "null")
    paste0("var payload = ", payload_json, ";\n",
           'document.getElementById("doc-root").innerHTML = window.LN_BOLETIM_ENGINE.buildFlashFromPayload(payload, "', layout_id, '", opts);')
  } else {
    paste0('document.getElementById("doc-root").innerHTML = window.LN_BOLETIM_ENGINE.', builder_fn_name, '("', layout_id, '", opts);')
  }

  html <- paste0(
'<!DOCTYPE html>
<html lang="pt-BR">
<head>
<meta charset="utf-8" />
<title>Lastro Norte — ', serie, ifelse(nzchar(research_id), paste0(" ", research_id), ""), ' (', layout_id, ' · ', toupper(mode), ')</title>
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
    ', call_js, '
  })();
</script>
</body>
</html>'
  )

  fname <- paste0(serie, ifelse(nzchar(research_id), paste0("_", research_id), ""), "_", layout_id, "_", mode, ".html")
  tmp_html <- file.path(TMP_DIR, fname)
  writeLines(enc2utf8(html), tmp_html, useBytes = TRUE)
  tmp_html
}

check_dom_qa <- function(session, html_path) {
  p <- session$Page$loadEventFired(wait_ = FALSE)
  session$Page$navigate(paste0("file:///", normalizePath(html_path, "/")), wait_ = FALSE)
  session$wait_for(p)
  res <- session$Runtime$evaluate(
    "new Promise(resolve => {
       Promise.all([
         document.fonts ? document.fonts.ready : Promise.resolve(),
         ...Array.from(document.images).map(img => img.complete ? Promise.resolve() : new Promise(r => { img.onload = r; img.onerror = r; }))
       ]).then(() => setTimeout(() => {
         var pages = Array.from(document.querySelectorAll('.lnb-page, .lne-page'));
         var overflows = [];
         pages.forEach((pg, idx) => {
           if (pg.scrollHeight > 962) overflows.push({ page: idx + 1, h: pg.scrollHeight });
         });
         var txt = document.body.innerText || '';
         var badStr = [];
         ['NaN', 'undefined'].forEach(w => { if (txt.indexOf(w) >= 0) badStr.push(w); });
         resolve(JSON.stringify({ pages: pages.length, overflows: overflows, badStr: badStr }));
       }, 180));
     })",
    awaitPromise = TRUE
  )
  jsonlite::fromJSON(res$result$value, simplifyVector = FALSE)
}

render_pdf_from_html <- function(session, html_path, pdf_path) {
  qa <- check_dom_qa(session, html_path)
  pdf <- session$Page$printToPDF(
    printBackground = TRUE,
    preferCSSPageSize = TRUE,
    marginTop = 0,
    marginBottom = 0,
    marginLeft = 0,
    marginRight = 0
  )
  bytes <- jsonlite::base64_dec(pdf$data)
  tmp_p <- paste0(pdf_path, ".tmp")
  ok <- FALSE
  for (tentativa in 1:4) {
    res <- tryCatch({
      writeBin(bytes, tmp_p)
      if (file.exists(pdf_path)) unlink(pdf_path)
      if (file.rename(tmp_p, pdf_path)) TRUE else FALSE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (isTRUE(res)) { ok <- TRUE; break }
    Sys.sleep(0.5)
  }
  qa$out_path <- pdf_path
  qa$locked <- FALSE
  if (!ok) {
    alt_p <- sub("\\.pdf$", ".novo.pdf", pdf_path)
    tryCatch({ writeBin(bytes, alt_p); qa$out_path <- alt_p; qa$locked <- TRUE }, error = function(e) stop(e))
    if (file.exists(tmp_p)) unlink(tmp_p)
  }
  qa
}

# Jobs dos 7 Boletins FLASH Reais (cada pesquisa com seu layout editorial permanente) + ZOOM + FORECAST
flash_specs <- list(
  list(id = "LSPA",  layout = "LSPA",  file_tag = "LSPA"),
  list(id = "ABATE", layout = "ABATE", file_tag = "ABATE"),
  list(id = "PTL",   layout = "PTL",   file_tag = "PTL"),
  list(id = "POG",   layout = "POG",   file_tag = "POG"),
  list(id = "CONAB", layout = "CONAB", file_tag = "CONAB"),
  list(id = "COMEX",       layout = "COMEX",       file_tag = "COMEX"),
  list(id = "CNPJ",        layout = "CNPJ",        file_tag = "CNPJS_CAGED"),
  list(id = "ARRECADACAO", layout = "ARRECADACAO", file_tag = "ARRECADACAO"),
  list(id = "IPAR_TO",     layout = "IPAR_TO",     file_tag = "IPAR_TO")
)

jobs <- list()
for (sp in flash_specs) {
  jobs[[length(jobs) + 1L]] <- list(
    serie = "FLASH", rid = sp$id, layout = sp$layout, mode = "free",
    payload = payloads_flash[[sp$id]], fn = "buildFlashFromPayload",
    out = sprintf("FLASH_%s_GRATUITO.pdf", sp$file_tag)
  )
  jobs[[length(jobs) + 1L]] <- list(
    serie = "FLASH", rid = sp$id, layout = sp$layout, mode = "full",
    payload = payloads_flash[[sp$id]], fn = "buildFlashFromPayload",
    out = sprintf("FLASH_%s_ASSINANTE.pdf", sp$file_tag)
  )
}
# Mantém ZOOM e FORECAST protótipos atualizados
jobs[[length(jobs) + 1L]] <- list(serie = "ZOOM",     rid = "", layout = "Z02",  mode = "free", payload = NULL, fn = "buildZoomPrototypeHtml",     out = "ZOOM_Prototipo_01_GRATUITO.pdf")
jobs[[length(jobs) + 1L]] <- list(serie = "ZOOM",     rid = "", layout = "Z02",  mode = "full", payload = NULL, fn = "buildZoomPrototypeHtml",     out = "ZOOM_Prototipo_01_ASSINANTE.pdf")
jobs[[length(jobs) + 1L]] <- list(serie = "FORECAST", rid = "", layout = "FC01", mode = "full", payload = NULL, fn = "buildForecastPrototypeHtml", out = "FORECAST_ForecasTO_Prototipo_01_ASSINANTE.pdf")

cat(sprintf("Iniciando Edge Headless para compilar %d PDFs FLASH + ZOOM/FORECAST...\n", length(flash_specs) * 2L))
session <- ChromoteSession$new()
overflow_alerts <- 0L
tryCatch({
  for (jb in jobs) {
    html_p <- build_html_doc(jb$serie, jb$rid, jb$layout, jb$mode, jb$fn, jb$payload)
    out_p  <- file.path(OUT_DIR, jb$out)
    qa     <- render_pdf_from_html(session, html_p, out_p)
    used_p <- qa$out_path
    info   <- pdftools::pdf_info(used_p)
    sz     <- round(file.info(used_p)$size / 1024, 1)
    ov_txt <- if (length(qa$overflows) > 0) {
      overflow_alerts <<- overflow_alerts + length(qa$overflows)
      paste0(" [OVERFLOW: ", paste(vapply(qa$overflows, function(o) sprintf("p%d=%dpx", o$page, o$h), ""), collapse=","), "]")
    } else " [OK fit]"
    lk_txt <- if (isTRUE(qa$locked)) " [LOCKED->.novo.pdf]" else ""
    cat(sprintf("  [OK] %-44s | %2d pags | %6.1f KB%s%s\n", jb$out, info$pages, sz, ov_txt, lk_txt))
  }

  # QA das combinações permanentes FLASH (pesquisas x modo free e full)
  n_qa_total <- length(flash_specs) * 2L
  cat(sprintf("\nExecutando QA de layout nos %d boletins FLASH permanentes (free + full = %d checagens)...\n",
              length(flash_specs), n_qa_total))
  qa14_errs <- 0L
  for (sp in flash_specs) {
    for (md in c("free", "full")) {
      hp <- build_html_doc("QA", sp$id, sp$layout, md, "buildFlashFromPayload", payloads_flash[[sp$id]])
      qa <- check_dom_qa(session, hp)
      if (length(qa$overflows) > 0 || length(qa$badStr) > 0) {
        qa14_errs <- qa14_errs + 1L
        cat(sprintf("  [QA ALERTA] %-5s (%s) | overflows=%s | badStr=%s\n",
                    sp$id, md,
                    paste(vapply(qa$overflows, function(o) sprintf("p%d:%dpx", o$page, o$h), ""), collapse=","),
                    paste(qa$badStr, collapse=",")))
      }
    }
  }
  cat(sprintf("[QA %d COMBINACOES] %d/%d aprovadas sem overflow nem strings invalidas.\n",
              n_qa_total, n_qa_total - qa14_errs, n_qa_total))
}, finally = {
  session$close()
})

# ==============================================================================
# AUDITORIA ANTI-VAZAMENTO AUTOMÁTICA NOS PDFs GRATUITOS
# ==============================================================================
cat(sprintf("\nExecutando auditoria de seguranca anti-extracao nos %d PDFs FLASH GRATUITOS...\n", length(flash_specs)))
leaks <- 0L
for (sp in flash_specs) {
  fname <- sprintf("FLASH_%s_GRATUITO.pdf", sp$file_tag)
  fpath <- file.path(OUT_DIR, fname)
  alt_p <- sub("\\.pdf$", ".novo.pdf", fpath)
  if (file.exists(alt_p)) fpath <- alt_p
  txt <- paste(pdftools::pdf_text(fpath), collapse = "\n")
  pl  <- payloads_flash[[sp$id]]
  secret_texts <- character(0)
  if (!is.null(pl$analystBox$secretFull) && nzchar(pl$analystBox$secretFull)) {
    secret_texts <- c(secret_texts, pl$analystBox$secretFull)
  }
  if (!is.null(pl$cagedSection$analystBox$secretFull) && nzchar(pl$cagedSection$analystBox$secretFull)) {
    secret_texts <- c(secret_texts, pl$cagedSection$analystBox$secretFull)
  }
  for (fa_nm in c("forecastAnalysis", "forecastoTrabalhoAnalysis")) {
    fa <- pl[[fa_nm]]
    if (!is.null(fa)) {
      if (!is.null(fa$secretFull) && nzchar(fa$secretFull)) {
        secret_texts <- c(secret_texts, fa$secretFull)
      }
      if (!is.null(fa$secretBullets) && length(fa$secretBullets) > 0L) {
        for (b in fa$secretBullets) {
          if (!is.null(b$txt) && nzchar(b$txt)) secret_texts <- c(secret_texts, b$txt)
        }
      }
    }
  }
  sp_leaks <- 0L
  for (sec in secret_texts) {
    mid_start <- max(1L, floor(nchar(sec) * 0.35))
    needle <- substr(sec, mid_start, min(nchar(sec), mid_start + 26L))
    if (nzchar(needle) && grepl(needle, txt, fixed = TRUE)) {
      cat(sprintf("  [ALERTA VAZAMENTO] Trecho secreto encontrado em %s!\n", fname))
      sp_leaks <- sp_leaks + 1L
    }
  }
  has_lock  <- grepl("Exclusivo para assinantes", txt, fixed = TRUE)
  has_lorem <- grepl("Lorem ipsum", txt, fixed = TRUE)
  if (!has_lock || has_lorem) sp_leaks <- sp_leaks + 1L
  leaks <- leaks + sp_leaks
  cat(sprintf("  [AUDITORIA] %-32s | Blocos: %d | Cadeado: %s | Lorem vazado: %s | Segredo protegido: %s\n",
              fname, length(secret_texts), ifelse(has_lock, "SIM", "NAO"), ifelse(has_lorem, "SIM", "NAO"),
              ifelse(sp_leaks == 0L, "SIM", "NAO")))
}

if (leaks == 0L) {
  cat(sprintf("AUDITORIA PASSOU: 0 vazamentos detectados nos %d arquivos FLASH gratuitos.\n", length(flash_specs)))
} else {
  stop("Falha na auditoria de seguranca!")
}

unlink(TMP_DIR, recursive = TRUE)
