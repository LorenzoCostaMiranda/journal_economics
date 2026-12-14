# ==============================================================================
# LASTRO NORTE — MIGRAÇÃO ÚNICA (.txt -> publicacoes.json)
# ==============================================================================
.libPaths(c("C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths()))
if (dir.exists("D:/Journal")) setwd("D:/Journal")
suppressPackageStartupMessages(library(jsonlite))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || all(is.na(a)) || !nzchar(trimws(as.character(a[1])))) b else a

mapear_tema <- function(pesquisa) {
  p <- tolower(trimws(pesquisa %||% ""))
  if (grepl("lavoura|safra|grão|grao", p)) return("Lavouras")
  if (grepl("pecuar|pecuár|proteina|proteína|abate|leite", p)) return("Pecuária")
  if (grepl("florest|pevs|silvicult|extrat", p)) return("Silvicultura e Extração Vegetal")
  if (grepl("comex|comércio|comercio|export", p)) return("Comércio Exterior")
  if (grepl("trabalho|empreg|caged|rais", p)) return("Mercado de Trabalho")
  if (grepl("empres|cnpj", p)) return("Dinâmica Empresarial")
  if (grepl("clima|queimad", p)) return("Clima e Queimadas")
  if (grepl("ipar|icex|proprio|próprio", p)) return("Indicadores Próprios (IPAR / ICEX)")
  "Macroeconomia Tocantins"
}

ler_post_txt <- function(arquivo_txt) {
  linhas <- readLines(arquivo_txt, warn = FALSE, encoding = "UTF-8")
  dados <- list(CAIXA_DESTAQUE_ITENS = character(0))
  chave_atual <- NULL
  for (ln in linhas) {
    ln_trim <- trimws(ln)
    if (!nzchar(ln_trim) || grepl("^#", ln_trim)) next
    if (grepl("^[A-Z0-9_]+\\s*:", ln_trim)) {
      m <- regexpr(":", ln_trim, fixed = TRUE)
      chave <- toupper(trimws(substr(ln_trim, 1, m - 1)))
      valor <- trimws(substr(ln_trim, m + 1, nchar(ln_trim)))
      chave_atual <- chave
      if (chave == "CAIXA_DESTAQUE_ITENS") {
        if (nzchar(valor)) dados$CAIXA_DESTAQUE_ITENS <- c(dados$CAIXA_DESTAQUE_ITENS, sub("^[-*]\\s*", "", valor))
      } else {
        dados[[chave]] <- valor
      }
    } else if (!is.null(chave_atual)) {
      if (chave_atual == "CAIXA_DESTAQUE_ITENS") {
        item <- sub("^[-*]\\s*", "", ln_trim)
        if (nzchar(item)) dados$CAIXA_DESTAQUE_ITENS <- c(dados$CAIXA_DESTAQUE_ITENS, item)
      } else {
        dados[[chave_atual]] <- trimws(paste(dados[[chave_atual]] %||% "", ln_trim))
      }
    }
  }
  dados$ID <- tolower(gsub("[^a-zA-Z0-9_-]", "-", tools::file_path_sans_ext(basename(arquivo_txt))))
  dados
}

mk_blk <- function(id, tipo, colSpan, dados, minHeight = NULL, isLead = FALSE) {
  out <- list(id = id, tipo = tipo, colSpan = as.integer(colSpan), dados = dados)
  if (!is.null(minHeight)) out$minHeight <- as.integer(minHeight)
  if (isTRUE(isLead)) out$isLead <- TRUE
  out
}

arquivos <- sort(list.files("feed/postagens", pattern = "\\.txt$", full.names = TRUE))
publicacoes <- list()

for (idx in seq_along(arquivos)) {
  d <- ler_post_txt(arquivos[idx])
  lid <- sprintf("%02d", as.integer(d$LAYOUT %||% "1"))
  tema <- mapear_tema(d$PESQUISA)
  slug <- d$ID
  itens_ul <- paste0("<ul>", paste0(sprintf("<li>%s</li>", d$CAIXA_DESTAQUE_ITENS), collapse = ""), "</ul>")

  b_img1 <- mk_blk(paste0(slug, "_b1"), "imagem", if (lid %in% c("01","02")) 7 else 8,
                   list(src = d$IMAGEM_PRINCIPAL %||% "", overlayTitulo = d$TITULO_IMAGEM_PRINCIPAL %||% "",
                        usarOverlay = (lid %in% c("01","03","05")), legenda = d$LEGENDA_IMAGEM_PRINCIPAL %||% "", fonte = "Acervo Lastro Norte"),
                   minHeight = 290)
  b_txt1 <- mk_blk(paste0(slug, "_b2"), "texto", if (lid %in% c("01","02")) 5 else 6,
                   list(html = paste0("<p><strong>", d$SUBTITULO_1 %||% "", "</strong></p><p>", d$PARAGRAFO_1 %||% "", "</p><p>", d$PARAGRAFO_2 %||% "", "</p>")),
                   isLead = TRUE)
  b_txt2 <- mk_blk(paste0(slug, "_b3"), "texto", 6,
                   list(html = paste0("<p><strong>", d$SUBTITULO_2 %||% "", "</strong></p><p>", d$PARAGRAFO_3 %||% "", "</p><p>", d$PARAGRAFO_4 %||% "", "</p>")))
  b_img2 <- mk_blk(paste0(slug, "_b4"), "imagem", 4,
                   list(src = d$IMAGEM_SECUNDARIA %||% "", overlayTitulo = "", usarOverlay = FALSE,
                        legenda = d$LEGENDA_IMAGEM_SECUNDARIA %||% "", fonte = "Acervo Lastro Norte"),
                   minHeight = 220)
  b_caixa <- mk_blk(paste0(slug, "_b5"), "caixa", 4,
                    list(titulo = d$CAIXA_DESTAQUE_TITULO %||% "Destaques", html = itens_ul,
                         estilo = if (lid %in% c("02","03","06")) "azul" else "dourado"))
  b_kpi <- mk_blk(paste0(slug, "_b6"), "kpi", 4,
                  list(valor = d$INDICADOR_DESTAQUE_VALOR %||% "", rotulo = d$INDICADOR_DESTAQUE_ROTULO %||% "",
                       detalhe = d$EDITORIA %||% "", tema = if (lid %in% c("03","06")) "dourado" else "azul"))
  b_quote <- mk_blk(paste0(slug, "_b7"), "citacao", 8,
                    list(texto = d$CITACAO_DESTAQUE %||% "", autor = d$AUTOR %||% ""))
  b_cta <- mk_blk(paste0(slug, "_b8"), "cta", 12,
                  list(texto = d$LINK_TEXTO %||% "Explorar Painel →", url = d$LINK_URL %||% "agro.html"))

  blocos <- if (lid == "01") {
    b_img1$colSpan <- 7L; b_txt1$colSpan <- 5L; b_txt2$colSpan <- 4L; b_img2$colSpan <- 4L; b_caixa$colSpan <- 4L
    list(b_img1, b_txt1, b_txt2, b_img2, b_caixa, b_quote, b_kpi, b_cta)
  } else if (lid == "03") {
    b_img1$colSpan <- 8L; b_kpi$colSpan <- 4L; b_txt1$colSpan <- 6L; b_caixa$colSpan <- 6L; b_img2$colSpan <- 5L; b_txt2$colSpan <- 7L
    list(b_img1, b_kpi, b_txt1, b_caixa, b_img2, b_txt2, b_cta)
  } else if (lid == "02") {
    b_img1$colSpan <- 7L; b_kpi$colSpan <- 5L; b_txt1$colSpan <- 4L; b_txt2$colSpan <- 4L; b_caixa$colSpan <- 4L; b_img2$colSpan <- 12L
    list(b_img1, b_kpi, b_txt1, b_txt2, b_caixa, b_img2, b_cta)
  } else if (lid == "06") {
    b_caixa$colSpan <- 4L; b_img1$colSpan <- 8L; b_kpi$colSpan <- 4L; b_txt1$colSpan <- 8L; b_img2$colSpan <- 5L; b_txt2$colSpan <- 7L
    list(b_caixa, b_img1, b_kpi, b_txt1, b_img2, b_txt2, b_cta)
  } else {
    b_txt1$colSpan <- 7L; b_img1$colSpan <- 5L; b_kpi$colSpan <- 6L; b_caixa$colSpan <- 6L; b_img2$colSpan <- 5L; b_txt2$colSpan <- 7L
    list(b_txt1, b_img1, b_kpi, b_caixa, b_img2, b_txt2, b_cta)
  }

  publicacoes[[length(publicacoes) + 1]] <- list(
    id = slug,
    status = "published",
    tema = tema,
    data_iso = d$DATA_ISO %||% as.character(Sys.Date()),
    data_extenso = d$DATA %||% "",
    autor = d$AUTOR %||% "Equipe Econômica Lastro Norte",
    cargo_autor = d$CARGO_AUTOR %||% "Economistas Lastro Norte",
    titulo = d$TITULO %||% "",
    subtitulo = d$SUBTITULO %||% "",
    capa_url = d$IMAGEM_PRINCIPAL %||% "",
    tags = unname(c(tema, "Tocantins", d$PESQUISA %||% "Conjuntura")),
    layout_base = lid,
    layout_customizado = FALSE,
    criado_em = paste0(d$DATA_ISO %||% as.character(Sys.Date()), "T12:00:00Z"),
    atualizado_em = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    blocos = blocos
  )
}

# Ordena da mais recente para a mais antiga
ord <- order(sapply(publicacoes, function(x) x$data_iso), decreasing = TRUE)
publicacoes <- publicacoes[ord]

write_json(publicacoes, "feed/publicacoes.json", auto_unbox = TRUE, pretty = TRUE)
if (!file.exists("feed/rascunhos.json")) {
  writeLines("[]", "feed/rascunhos.json", useBytes = TRUE)
}
cat(sprintf("[OK] Migradas %d matérias para 'feed/publicacoes.json'.\n", length(publicacoes)))
