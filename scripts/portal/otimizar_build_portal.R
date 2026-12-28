# ==============================================================================
# LASTRO NORTE — OTIMIZADOR PÓS-RENDER QUARTO
# Script: scripts/portal/otimizar_build_portal.R
# Objetivo:
#   1. Consolidar bibliotecas pesadas (Plotly 2.25, Bootstrap, jQuery, HTMLWidgets)
#      em 'assets/shared_libs/' para que todas as páginas compartilhem cache único
#      no navegador do leitor ao navegar entre Início, Painel TO, Agro e Feed.
#   2. Remover versões duplicadas/antigas não referenciadas de *_files/libs/
#      (ex.: plotly-main-2.11.1 de 3.58 MB e bootstrap CSS órfãos), enxugando o repo.
# ==============================================================================

for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.html"))) {
    setwd(cand_dir)
    break
  }
}

html_files <- c("index.html", "agro.html", "news.html", "boletins.html")
html_files <- html_files[file.exists(html_files)]

if (length(html_files) == 0) {
  stop("Nenhum HTML renderizado encontrado para otimizar.")
}

shared_root <- "assets/shared_libs"
dir.create(shared_root, recursive = TRUE, showWarnings = FALSE)

# 1. Coleta todas as referências reais a *_files/libs/... nos HTMLs atuais
pat_ref <- "(?:index|agro|news|boletins)_files/libs/([^\"'\\s<>]+)"
all_matches <- character(0)
html_texts <- list()

for (hf in html_files) {
  txt <- paste(readLines(hf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  html_texts[[hf]] <- txt
  m <- gregexpr(pat_ref, txt, perl = TRUE)
  hits <- regmatches(txt, m)[[1]]
  all_matches <- c(all_matches, hits)
}

all_matches <- unique(all_matches)
cat(sprintf("[OTIMIZADOR] Encontradas %d referências únicas em %d HTMLs.\n", length(all_matches), length(html_files)))

# 2. Copia cada biblioteca referenciada para assets/shared_libs/<lib>/<subpath>
#    + arquivos irmãos necessários no mesmo diretório (ex.: bootstrap-icons.woff)
copied_files <- 0L
for (ref in all_matches) {
  if (!file.exists(ref)) next
  rel_inside_libs <- sub("^(?:index|agro|news|boletins)_files/libs/", "", ref)
  dest <- file.path(shared_root, rel_inside_libs)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(dest) || file.info(ref)$size != file.info(dest)$size || file.info(ref)$mtime > file.info(dest)$mtime) {
    file.copy(ref, dest, overwrite = TRUE)
    copied_files <- copied_files + 1L
  }

  # Copia fontes irmãs referenciadas por CSS no mesmo diretório (woff/woff2/ttf/svg/eot)
  if (grepl("\\.css$", ref, ignore.case = TRUE)) {
    src_dir <- dirname(ref)
    dst_dir <- dirname(dest)
    font_sibs <- list.files(src_dir, pattern = "\\.(woff2?|ttf|eot|svg)$", full.names = TRUE, ignore.case = TRUE)
    for (fs in font_sibs) {
      fdst <- file.path(dst_dir, basename(fs))
      if (!file.exists(fdst) || file.info(fs)$size != file.info(fdst)$size) {
        file.copy(fs, fdst, overwrite = TRUE)
        copied_files <- copied_files + 1L
      }
    }
  }
}
cat(sprintf("[OTIMIZADOR] %d arquivos sincronizados em '%s'.\n", copied_files, shared_root))

# 3. Reescreve os HTMLs para apontar para assets/shared_libs/... (cache único global)
for (hf in html_files) {
  txt <- html_texts[[hf]]
  updated <- gsub("(?:index|agro|news|boletins)_files/libs/", "assets/shared_libs/", txt, perl = TRUE)
  if (!identical(updated, txt)) {
    con <- file(hf, open = "wb")
    writeBin(charToRaw(enc2utf8(updated)), con)
    close(con)
    cat(sprintf("[OK] %s atualizado para cache compartilhado (%s).\n", hf, shared_root))
  }
}

# 4. Remove arquivos obsoletos/não utilizados de *_files/libs/ e de assets/shared_libs/
kept_rel <- unique(sub("^(?:index|agro|news|boletins)_files/libs/", "", all_matches))
kept_extra <- character(0)
for (kr in kept_rel) {
  if (grepl("\\.css$", kr, ignore.case = TRUE)) {
    d <- file.path(shared_root, dirname(kr))
    if (dir.exists(d)) {
      sibs <- list.files(d, pattern = "\\.(woff2?|ttf|eot|svg)$", full.names = FALSE, ignore.case = TRUE)
      if (length(sibs) > 0) kept_extra <- c(kept_extra, file.path(dirname(kr), sibs))
    }
  }
}
valid_shared <- normalizePath(file.path(shared_root, unique(c(kept_rel, kept_extra))), winslash = "/", mustWork = FALSE)

removed_shared <- 0L
for (f in list.files(shared_root, recursive = TRUE, full.names = TRUE)) {
  fn <- normalizePath(f, winslash = "/", mustWork = FALSE)
  if (!(fn %in% valid_shared)) {
    unlink(f)
    removed_shared <- removed_shared + 1L
  }
}

# Remove libs antigas duplicadas em index_files/libs, agro_files/libs, news_files/libs e boletins_files/libs
removed_old <- 0L
for (base_dir in c("index_files", "agro_files", "news_files", "boletins_files")) {
  ld <- file.path(base_dir, "libs")
  if (dir.exists(ld)) {
    old_files <- list.files(ld, recursive = TRUE, full.names = TRUE)
    removed_old <- removed_old + length(old_files)
    unlink(ld, recursive = TRUE, force = TRUE)
  }
  if (dir.exists(base_dir) && length(list.files(base_dir, all.files = TRUE, no.. = TRUE, recursive = TRUE)) == 0L) {
    unlink(base_dir, recursive = TRUE, force = TRUE)
  }
}

sz_shared <- sum(file.info(list.files(shared_root, recursive = TRUE, full.names = TRUE))$size, na.rm = TRUE)
cat(sprintf("[LIMPEZA] Removidos %d arquivos duplicados de *_files/libs e %d órfãos de shared_libs.\n", removed_old, removed_shared))
cat(sprintf("[RESULTADO] Tamanho total de '%s': %.2f MB (compartilhado entre todas as páginas).\n", shared_root, sz_shared / (1024 * 1024)))
