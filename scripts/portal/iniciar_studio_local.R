# ==============================================================================
# LASTRO NORTE STUDIO — SERVIDOR LOCAL UNIFICADO DA REDAÇÃO (R httpuv + GIT SYNC)
# Porta padrão: http://127.0.0.1:4321/studio/
# Diretório único do projeto detectado automaticamente (raiz do repositório)
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
suppressPackageStartupMessages({
  library(httpuv)
  library(jsonlite)
})

JOURNAL_DIR <- NULL
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) {
    JOURNAL_DIR <- normalizePath(cand_dir, winslash = "/")
    break
  }
}
if (is.null(JOURNAL_DIR)) stop("Diretório raiz do projeto Lastro Norte (index.qmd) não encontrado.")
STUDIO_DIR  <- file.path(JOURNAL_DIR, "studio")
FEED_DIR    <- file.path(JOURNAL_DIR, "feed")
IMG_DIR     <- file.path(FEED_DIR, "imagens")
PUB_JSON    <- file.path(FEED_DIR, "publicacoes.json")
DRF_JSON    <- file.path(FEED_DIR, "rascunhos.json")

dir.create(IMG_DIR, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(PUB_JSON)) writeLines("[]", PUB_JSON, useBytes = TRUE)
if (!file.exists(DRF_JSON)) writeLines("[]", DRF_JSON, useBytes = TRUE)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || !nzchar(as.character(a)[1])) b else a

mime_type_ext <- function(path) {
  ext <- tolower(tools::file_ext(path))
  switch(ext,
    html = "text/html; charset=utf-8",
    htm  = "text/html; charset=utf-8",
    css  = "text/css; charset=utf-8",
    js   = "application/javascript; charset=utf-8",
    json = "application/json; charset=utf-8",
    jpg  = "image/jpeg",
    jpeg = "image/jpeg",
    png  = "image/png",
    webp = "image/webp",
    svg  = "image/svg+xml",
    pdf  = "application/pdf",
    "application/octet-stream"
  )
}

json_resp <- function(obj, status = 200L) {
  body <- toJSON(obj, auto_unbox = TRUE, pretty = FALSE)
  list(
    status = status,
    headers = list(
      "Content-Type" = "application/json; charset=utf-8",
      "Cache-Control" = "no-store"
    ),
    body = enc2utf8(body)
  )
}

read_raw_body <- function(req) {
  raw_bytes <- req$rook.input$read()
  rawToChar(raw_bytes)
}

listar_imagens <- function() {
  arqs <- sort(list.files(IMG_DIR, pattern = "\\.(jpg|jpeg|png|webp)$", ignore.case = TRUE), decreasing = TRUE)
  lapply(arqs, function(nm) {
    list(
      name = nm,
      relPath = paste0("feed/imagens/", nm),
      previewUrl = paste0("../feed/imagens/", nm)
    )
  })
}

ler_json_seguro <- function(path) {
  tryCatch({
    txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    if (!nzchar(trimws(txt))) return(list())
    fromJSON(txt, simplifyVector = FALSE)
  }, error = function(e) list())
}

gravar_json_seguro <- function(path, obj) {
  json_txt <- toJSON(obj, auto_unbox = TRUE, pretty = TRUE, null = "null")
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(json_txt)), con)
}

executar_git_sync <- function(msg) {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(JOURNAL_DIR)

  add_out <- system2("git", c("add", "feed/publicacoes.json", "feed/rascunhos.json", "feed/imagens"), stdout = TRUE, stderr = TRUE)
  add_st  <- attr(add_out, "status") %||% 0L

  # Usa arquivo temporário UTF-8 (-F) porque system2 no Windows não escapa aspas/espaços em -m
  msg_clean <- trimws(as.character(msg %||% "feat(feed): atualizacao via Lastro Norte Studio"))
  if (!nzchar(msg_clean)) msg_clean <- "feat(feed): atualizacao via Lastro Norte Studio"
  tmp_msg <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp_msg), add = TRUE)
  writeBin(charToRaw(enc2utf8(msg_clean)), tmp_msg)

  diff_st <- suppressWarnings(system2("git", c("diff", "--cached", "--quiet"), stdout = FALSE, stderr = FALSE))
  commit_ok <- TRUE
  c_out <- character(0)
  if (!identical(as.integer(diff_st), 0L)) {
    # R no Windows define HOME=Documents e o git perde ~/.gitconfig; injeta identidade local segura no commit
    c_out <- system2("git", c("-c", shQuote("user.name=Lastro Norte Studio"), "-c", shQuote("user.email=redacao@lastro-norte.local"), "commit", "-F", shQuote(tmp_msg)), stdout = TRUE, stderr = TRUE)
    c_st <- attr(c_out, "status") %||% 0L
    commit_ok <- identical(as.integer(c_st), 0L)
  }

  rb_out <- system2("git", c("-c", shQuote("user.name=Lastro Norte Studio"), "-c", shQuote("user.email=redacao@lastro-norte.local"), "pull", "--rebase", "--autostash", "origin", "main"), stdout = TRUE, stderr = TRUE)
  rb_st  <- attr(rb_out, "status") %||% 0L

  p_out <- system2("git", c("push", "origin", "main"), stdout = TRUE, stderr = TRUE)
  p_st  <- attr(p_out, "status") %||% 0L
  push_ok <- identical(as.integer(add_st), 0L) && commit_ok && identical(as.integer(rb_st), 0L) && identical(as.integer(p_st), 0L)

  list(
    commit_ok = commit_ok,
    push_ok = push_ok,
    commit = paste(c_out, collapse = "\n"),
    rebase = paste(rb_out, collapse = "\n"),
    push = paste(p_out, collapse = "\n")
  )
}

serve_file_under_root <- function(rel_path, root_dir) {
  rel_clean <- URLdecode(sub("^/+", "", rel_path))
  target <- normalizePath(file.path(root_dir, rel_clean), winslash = "/", mustWork = FALSE)
  rroot  <- normalizePath(root_dir, winslash = "/", mustWork = FALSE)
  if (startsWith(target, rroot) && dir.exists(target)) {
    target <- file.path(target, "index.html")
  }
  if (startsWith(target, rroot) && file.exists(target) && !dir.exists(target)) {
    sz <- file.info(target)$size
    return(list(
      status = 200L,
      headers = list("Content-Type" = mime_type_ext(target), "Cache-Control" = "no-store"),
      body = readBin(target, "raw", n = sz)
    ))
  }
  list(status = 404L, headers = list("Content-Type" = "text/plain; charset=utf-8"), body = "Arquivo não encontrado")
}

app <- list(
  call = function(req) {
    method <- req$REQUEST_METHOD
    path   <- req$PATH_INFO

    if (method == "GET" && path == "/api/health") {
      return(json_resp(list(ok = TRUE, mode = "local", journal = JOURNAL_DIR, studio = STUDIO_DIR)))
    }

    if (method == "GET" && path == "/api/data") {
      return(json_resp(list(
        publicacoes = ler_json_seguro(PUB_JSON),
        rascunhos   = ler_json_seguro(DRF_JSON),
        imagens     = listar_imagens()
      )))
    }

    if (method == "GET" && path == "/api/images") {
      return(json_resp(list(imagens = listar_imagens())))
    }

    if (method == "POST" && path == "/api/upload-image") {
      res <- tryCatch({
        payload <- fromJSON(read_raw_body(req), simplifyVector = TRUE)
        nm <- basename(gsub("[^a-zA-Z0-9._-]", "_", payload$fileName %||% "foto.jpg"))
        raw_img <- base64_dec(payload$base64)
        dest <- file.path(IMG_DIR, nm)
        con <- file(dest, open = "wb")
        on.exit(close(con), add = TRUE)
        writeBin(raw_img, con)
        json_resp(list(ok = TRUE, fileName = nm, relPath = paste0("feed/imagens/", nm)))
      }, error = function(e) json_resp(list(ok = FALSE, error = conditionMessage(e)), 500L))
      return(res)
    }

    if (method == "POST" && path == "/api/save-drafts") {
      res <- tryCatch({
        payload <- fromJSON(read_raw_body(req), simplifyVector = FALSE)
        gravar_json_seguro(DRF_JSON, payload$rascunhos %||% list())
        json_resp(list(ok = TRUE))
      }, error = function(e) json_resp(list(ok = FALSE, error = conditionMessage(e)), 500L))
      return(res)
    }

    if (method == "POST" && path == "/api/save-published") {
      res <- tryCatch({
        payload <- fromJSON(read_raw_body(req), simplifyVector = FALSE)
        gravar_json_seguro(PUB_JSON, payload$publicacoes %||% list())
        git_res <- NULL
        if (isTRUE(payload$gitPush)) {
          git_res <- executar_git_sync(payload$commitMsg %||% "feat(feed): publica materia via Lastro Norte Studio")
        }
        json_resp(list(ok = TRUE, pushed = isTRUE(payload$gitPush), git = git_res))
      }, error = function(e) json_resp(list(ok = FALSE, error = conditionMessage(e)), 500L))
      return(res)
    }

    if (method == "GET" && (path == "/" || path == "" || path == "/studio")) {
      return(list(
        status = 302L,
        headers = list("Location" = "/studio/index.html", "Cache-Control" = "no-store"),
        body = ""
      ))
    }

    if (method == "GET" && startsWith(path, "/site-media/")) {
      return(serve_file_under_root(sub("^/site-media/", "", path), JOURNAL_DIR))
    }

    serve_file_under_root(path, JOURNAL_DIR)
  }
)

args_cmd <- commandArgs(trailingOnly = TRUE)
port_num <- if (length(args_cmd) >= 1 && grepl("^[0-9]+$", args_cmd[1])) as.integer(args_cmd[1]) else 4321L

cat("======================================================================\n")
cat(sprintf(" LASTRO NORTE STUDIO — SERVIDOR LOCAL UNIFICADO INICIADO (%s)\n", JOURNAL_DIR))
cat(sprintf(" Studio Privado: http://127.0.0.1:%d/studio/\n", port_num))
cat(sprintf(" Site Público:   http://127.0.0.1:%d/news.html\n", port_num))
cat(" Pressione Ctrl+C nesta janela apenas quando terminar de publicar.\n")
cat("======================================================================\n")

if (!("--no-browser" %in% args_cmd)) {
  tryCatch(browseURL(sprintf("http://127.0.0.1:%d/studio/", port_num)), error = function(e) NULL)
}

runServer("127.0.0.1", port_num, app)
