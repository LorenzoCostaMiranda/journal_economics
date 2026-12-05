# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — COMPILADOR DO FEED EDITORIAL (10 LAYOUTS)
# Script: scripts/compilar_feed_jet.R
# Objetivo:
#   1. Ler todas as matérias escritas em texto simples em feed/postagens/*.txt
#   2. Aplicar um dos 10 layouts estilo revista/newsletter web (01..10 ou aleatorio)
#   3. Gerar o catálogo visual e os 10 exemplos individuais em feed/layouts_exemplos/
#   4. Gerar news.qmd (Aba Feed com menu lateral esquerdo de matérias clicáveis)
#   5. Gerar boletins.qmd (Aba Boletins dedicada aos PDFs FLASH, ZOOM e FORECAST)
# ==============================================================================

.libPaths(c("C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths()))
if (dir.exists("D:/Journal")) {
  setwd("D:/Journal")
}

suppressPackageStartupMessages({
  library(jsonlite)
})

dir.create("feed/imagens", recursive = TRUE, showWarnings = FALSE)
dir.create("feed/postagens", recursive = TRUE, showWarnings = FALSE)
dir.create("feed/layouts_exemplos", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. UTILITÁRIOS DE TEXTO, HTML E PARSER DE ARQUIVOS .TXT DO REDATOR
# ------------------------------------------------------------------------------
esc_html <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("")
  s <- as.character(x[1])
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  s <- gsub(">", "&gt;", s, fixed = TRUE)
  s <- gsub('"', "&quot;", s, fixed = TRUE)
  s
}

# Permite destaque simples estilo Markdown (**negrito** e *itálico*) dentro do .txt
fmt_rich_txt <- function(x) {
  s <- esc_html(x)
  s <- gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", s, perl = TRUE)
  s <- gsub("\\*([^*]+)\\*", "<em>\\1</em>", s, perl = TRUE)
  s
}

resolver_img_src <- function(caminho, prefixo = "") {
  p <- trimws(as.character(caminho %||% ""))
  if (!nzchar(p)) return("")
  if (grepl("^https?://", p, ignore.case = TRUE) || grepl("^data:", p)) return(p)
  p <- gsub("\\\\", "/", p)
  p <- sub("^\\./", "", p)
  if (nzchar(prefixo) && prefixo == "../") {
    # Quando HTML está em feed/layouts_exemplos/, 'feed/imagens/x.jpg' vira '../imagens/x.jpg'
    if (grepl("^feed/", p)) return(sub("^feed/", "../", p))
    return(paste0("../../", p))
  }
  p
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || all(is.na(a)) || !nzchar(trimws(as.character(a[1])))) b else a

ler_post_feed <- function(arquivo_txt) {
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
        if (nzchar(valor)) {
          valor <- sub("^[-*]\\s*", "", valor)
          dados$CAIXA_DESTAQUE_ITENS <- c(dados$CAIXA_DESTAQUE_ITENS, valor)
        }
      } else {
        dados[[chave]] <- valor
      }
    } else if (!is.null(chave_atual)) {
      if (chave_atual == "CAIXA_DESTAQUE_ITENS") {
        item <- sub("^[-*]\\s*", "", ln_trim)
        if (nzchar(item)) dados$CAIXA_DESTAQUE_ITENS <- c(dados$CAIXA_DESTAQUE_ITENS, item)
      } else {
        prev <- dados[[chave_atual]] %||% ""
        dados[[chave_atual]] <- trimws(paste(prev, ln_trim))
      }
    }
  }

  slug <- gsub("[^a-zA-Z0-9_-]", "-", tools::file_path_sans_ext(basename(arquivo_txt)))
  dados$ID <- tolower(slug)
  dados$ARQUIVO <- basename(arquivo_txt)
  dados$DATA <- dados$DATA %||% format(Sys.Date(), "%d de %B de %Y")
  dados$DATA_ISO <- dados$DATA_ISO %||% as.character(Sys.Date())
  dados$EDITORIA <- dados$EDITORIA %||% "ANÁLISE ECONÔMICA • JET"
  dados$PESQUISA <- dados$PESQUISA %||% "Conjuntura Agro"
  dados$AUTOR <- dados$AUTOR %||% "Equipe Econômica JET"
  dados$CARGO_AUTOR <- dados$CARGO_AUTOR %||% "Economistas JET"
  dados$TITULO <- dados$TITULO %||% "Nota Técnica do Jornal Econômico do Tocantins"
  dados$SUBTITULO <- dados$SUBTITULO %||% ""
  dados$IMAGEM_PRINCIPAL <- dados$IMAGEM_PRINCIPAL %||% "feed/imagens/soja_colheita_to.jpg"
  dados$TITULO_IMAGEM_PRINCIPAL <- dados$TITULO_IMAGEM_PRINCIPAL %||% dados$TITULO
  dados$LEGENDA_IMAGEM_PRINCIPAL <- dados$LEGENDA_IMAGEM_PRINCIPAL %||% ""
  dados$IMAGEM_SECUNDARIA <- dados$IMAGEM_SECUNDARIA %||% dados$IMAGEM_PRINCIPAL
  dados$LEGENDA_IMAGEM_SECUNDARIA <- dados$LEGENDA_IMAGEM_SECUNDARIA %||% ""
  dados$INDICADOR_DESTAQUE_VALOR <- dados$INDICADOR_DESTAQUE_VALOR %||% "Tocantins"
  dados$INDICADOR_DESTAQUE_ROTULO <- dados$INDICADOR_DESTAQUE_ROTULO %||% dados$PESQUISA
  dados$CITACAO_DESTAQUE <- dados$CITACAO_DESTAQUE %||% dados$SUBTITULO
  dados$SUBTITULO_1 <- dados$SUBTITULO_1 %||% "Leitura Conjuntural"
  dados$PARAGRAFO_1 <- dados$PARAGRAFO_1 %||% ""
  dados$PARAGRAFO_2 <- dados$PARAGRAFO_2 %||% ""
  dados$SUBTITULO_2 <- dados$SUBTITULO_2 %||% "Desdobramentos Regionais"
  dados$PARAGRAFO_3 <- dados$PARAGRAFO_3 %||% ""
  dados$PARAGRAFO_4 <- dados$PARAGRAFO_4 %||% ""
  dados$CAIXA_DESTAQUE_TITULO <- dados$CAIXA_DESTAQUE_TITULO %||% "Destaques da Edição"
  if (length(dados$CAIXA_DESTAQUE_ITENS) == 0 && nzchar(dados$SUBTITULO)) {
    dados$CAIXA_DESTAQUE_ITENS <- c(dados$SUBTITULO)
  }
  dados$LINK_TEXTO <- dados$LINK_TEXTO %||% "Explorar Painel Agropecuário →"
  dados$LINK_URL <- dados$LINK_URL %||% "agro.html"
  dados$LAYOUT_RAW <- tolower(trimws(dados$LAYOUT %||% "aleatorio"))
  dados
}

atribuir_layouts <- function(posts) {
  todos <- sprintf("%02d", 1:10)
  ultimo_usado <- ""
  for (i in seq_along(posts)) {
    raw <- posts[[i]]$LAYOUT_RAW
    if (grepl("^[0-9]+$", raw)) {
      num <- sprintf("%02d", pmin(10L, pmax(1L, as.integer(raw))))
    } else {
      # Seleção determinística variada (evita repetir o layout imediatamente anterior)
      seed_val <- sum(utf8ToInt(paste0(posts[[i]]$ID, posts[[i]]$TITULO))) + i * 7L
      candidatos <- setdiff(todos, ultimo_usado)
      num <- candidatos[((seed_val - 1L) %% length(candidatos)) + 1L]
    }
    posts[[i]]$LAYOUT_ID <- num
    ultimo_usado <- num
  }
  posts
}

NOMES_LAYOUTS <- c(
  "01" = "Newsletter Clássica & Caixa Dourada",
  "02" = "Manchete Empilhada & Destaques Numerados",
  "03" = "Banner Panorâmico & Coluna Azul-Marinho",
  "04" = "Capa de Revista & Painel de Indicadores",
  "05" = "Mosaico Cruzado em Z (Duas Fotos)",
  "06" = "Dossiê com Sidebar Azul-Petróleo à Esquerda",
  "07" = "Faixa Fotográfica & Colunas com Capitular",
  "08" = "Foto Ilha Central & Fluxo em 3 Colunas",
  "09" = "Coluna Fotográfica Vertical & Dupla Caixa",
  "10" = "Caderno Executivo Modular (Grid 2×2)"
)

DESCRICOES_LAYOUTS <- c(
  "01" = "Inspirado na Imagem 1: foto principal com título sobreposto à esquerda, introdução à direita e 3 colunas na base com foto central vertical e caixa dourada.",
  "02" = "Inspirado na Imagem 2: faixa colorida no topo, foto grande à esquerda, manchete empilhada à direita e 3 colunas abaixo com destaques numerados.",
  "03" = "Inspirado na Imagem 3: banner panorâmico no topo com título à esquerda e KPI flutuante, seguido por coluna clara à esquerda e bloco inteiro Azul-Marinho com foto à direita.",
  "04" = "Cabeçalho editorial centralizado com filete duplo e corpo em 3 colunas: narrativa com citação em destaque, duas fotos empilhadas ao centro e painel KPI lateral.",
  "05" = "Diagramação dinâmica em Z: manchete à esquerda e foto com legenda sobreposta à direita no topo; foto secundária à esquerda e prosa em 2 subcolunas na base.",
  "06" = "Painel vertical contínuo Azul-Petróleo à esquerda (KPI, foto emoldurada e destaques) combinado com manchete ampla, foto e texto em 2 colunas à direita.",
  "07" = "Faixa visual de duas fotografias e cartão dourado de KPI no topo, abrindo para 3 colunas de revista com letra capitular clássica.",
  "08" = "Manchete panorâmica e 3 colunas onde a fotografia alta e a caixa dourada ocupam a ilha central cercada pelas duas colunas de análise.",
  "09" = "Prosa em duas subcolunas e duas caixas comparativas (Azul-Marinho e Dourada) à esquerda, emolduradas por fotografia vertical de ponta a ponta à direita.",
  "10" = "Coluna fixa de manchete, citação e autoria à esquerda ao lado de um mosaico modular 2×2 combinando fotos legendadas e blocos analíticos à direita."
)

# ------------------------------------------------------------------------------
# 2. CSS COMPARTILHADO DOS 10 LAYOUTS DE REVISTA/NEWSLETTER WEB
# ------------------------------------------------------------------------------
CSS_REVISTA_LAYOUTS <- '
/* Folha da Matéria no Palco (Aparência Web + Revista) */
.jet-mag-sheet {
  background: #ffffff;
  border: 1px solid #cbd5e1;
  border-radius: 6px;
  box-shadow: 0 10px 28px rgba(15, 37, 55, 0.06);
  overflow: hidden;
  color: #1e293b;
  font-family: "Plus Jakarta Sans", -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, Arial, sans-serif;
}
.jet-mag-topbar {
  display: flex;
  align-items: center;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 10px;
  padding: 13px 28px;
  background: #ffffff;
  border-bottom: 1.5px solid #e2e8f0;
  font-size: 0.74rem;
  font-weight: 700;
  letter-spacing: 0.06em;
  text-transform: uppercase;
  color: #475569;
}
.jet-mag-topbar-brand {
  display: inline-flex;
  align-items: center;
  gap: 9px;
  color: #0f2537;
  font-weight: 800;
}
.jet-mag-mini-badge {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  background: #0f2537;
  color: #c8942b;
  border: 1px solid #c8942b;
  border-radius: 3px;
  padding: 2px 6px;
  font-family: "Newsreader", Georgia, serif;
  font-size: 0.72rem;
  font-weight: 800;
}
.jet-mag-body {
  padding: 26px 30px 28px 30px;
}
.jet-mag-kicker {
  display: inline-block;
  font-size: 0.71rem;
  font-weight: 800;
  letter-spacing: 0.1em;
  text-transform: uppercase;
  color: #9a6c11;
  margin-bottom: 6px;
}
.jet-mag-h1 {
  font-family: "Newsreader", Georgia, serif;
  font-weight: 800;
  color: #0f2537;
  line-height: 1.13;
  letter-spacing: -0.02em;
  margin: 0 0 12px 0;
}
.jet-mag-sub {
  font-size: 0.98rem;
  color: #475569;
  line-height: 1.56;
  margin: 0 0 16px 0;
  font-weight: 500;
}
.jet-mag-h3 {
  font-family: "Newsreader", Georgia, serif;
  font-size: 1.18rem;
  font-weight: 800;
  color: #0f2537;
  margin: 0 0 8px 0;
  line-height: 1.24;
}
.jet-mag-p {
  font-size: 0.91rem;
  line-height: 1.66;
  color: #334155;
  margin: 0 0 13px 0;
}
.jet-mag-p:last-child {
  margin-bottom: 0;
}
.jet-mag-photo-frame {
  position: relative;
  overflow: hidden;
  border-radius: 4px;
  background: #0f2537;
}
.jet-mag-photo-frame img {
  width: 100%;
  height: 100%;
  object-fit: cover;
  display: block;
}
.jet-mag-caption {
  font-size: 0.75rem;
  color: #475569;
  line-height: 1.44;
  margin-top: 7px;
  font-style: italic;
}
.jet-mag-gold-box {
  background: linear-gradient(155deg, #f3be4c 0%, #e0a629 100%);
  color: #0f2537;
  border-radius: 5px;
  padding: 18px 18px 16px 18px;
}
.jet-mag-gold-box h4 {
  font-family: "Newsreader", Georgia, serif;
  font-size: 1.12rem;
  font-weight: 800;
  margin: 0 0 8px 0;
  color: #0f2537;
}
.jet-mag-gold-box ul,
.jet-mag-list {
  margin: 0;
  padding-left: 17px;
  font-size: 0.83rem;
  line-height: 1.5;
}
.jet-mag-gold-box li,
.jet-mag-list li {
  margin-bottom: 6px;
}
.jet-mag-kpi-big {
  font-family: "Newsreader", Georgia, serif;
  font-size: 2.05rem;
  font-weight: 800;
  line-height: 1.05;
  color: #0f2537;
  margin-bottom: 3px;
}
.jet-mag-kpi-lbl {
  font-size: 0.74rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  opacity: 0.85;
}
.jet-mag-navy-box {
  background: #0f2537;
  color: #f8fafc;
  border-radius: 5px;
  padding: 22px 22px 18px 22px;
}
.jet-mag-navy-box h3,
.jet-mag-navy-box h4 {
  color: #ffffff;
  font-family: "Newsreader", Georgia, serif;
}
.jet-mag-navy-box .jet-mag-kpi-big {
  color: #f3be4c;
}
.jet-mag-quote {
  border-left: 3.5px solid #c8942b;
  background: #faf8f5;
  padding: 12px 16px;
  margin: 14px 0;
  font-family: "Newsreader", Georgia, serif;
  font-size: 1.03rem;
  font-style: italic;
  color: #0f2537;
  line-height: 1.48;
}
.jet-mag-footer {
  display: flex;
  align-items: center;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 12px;
  padding: 14px 30px;
  background: #faf8f5;
  border-top: 1px solid #e2e8f0;
  font-size: 0.80rem;
  color: #475569;
}
.jet-mag-cta {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  padding: 7px 14px;
  border-radius: 4px;
  background: #0f2537;
  color: #ffffff !important;
  font-weight: 700;
  font-size: 0.78rem;
  text-decoration: none !important;
  transition: background 0.16s ease;
}
.jet-mag-cta:hover {
  background: #1a3a54;
}

/* --- LAYOUT 01 (Inspiração Imagem 1: Smart Investments) --- */
.l01-ribbon {
  display: grid;
  grid-template-columns: auto 1fr;
  align-items: center;
  gap: 14px;
  margin-bottom: 18px;
}
.l01-ribbon-tag {
  border-left: 6px solid #e0a629;
  padding-left: 10px;
  font-weight: 800;
  font-size: 0.82rem;
  color: #0f2537;
  text-transform: uppercase;
  letter-spacing: 0.06em;
}
.l01-ribbon-bar {
  height: 18px;
  background: #e0a629;
  border-radius: 2px;
}
.l01-top-grid {
  display: grid;
  grid-template-columns: 1.45fr 1fr;
  gap: 24px;
  align-items: stretch;
  margin-bottom: 24px;
}
.l01-hero-overlay {
  position: relative;
  min-height: 315px;
  border-radius: 4px;
  overflow: hidden;
  border-bottom: 5px solid #e0a629;
  display: flex;
  flex-direction: column;
}
.l01-hero-overlay img {
  position: absolute;
  inset: 0;
  width: 100%;
  height: 100%;
  object-fit: cover;
}
.l01-hero-scrim {
  position: relative;
  z-index: 2;
  flex: 1 1 auto;
  min-height: 315px;
  display: flex;
  flex-direction: column;
  justify-content: flex-end;
  padding: 24px 24px 22px 24px;
  box-sizing: border-box;
  background: linear-gradient(180deg, rgba(15,37,55,0.12) 0%, rgba(15,37,55,0.86) 100%);
  color: #ffffff;
}
.l01-hero-scrim h2 {
  font-family: "Newsreader", Georgia, serif;
  font-size: clamp(1.36rem, 1.85vw, 1.82rem);
  font-weight: 800;
  line-height: 1.18;
  margin: 0;
  color: #ffffff;
  text-shadow: 0 2px 10px rgba(0,0,0,0.45);
}
.l01-bot-grid {
  display: grid;
  grid-template-columns: 1fr 0.95fr 1fr;
  gap: 22px;
  align-items: start;
}

/* --- LAYOUT 02 (Inspiração Imagem 2: TaxMasters) --- */
.l02-color-bar {
  background: linear-gradient(90deg, #9a6c11 0%, #c8942b 100%);
  color: #ffffff;
  padding: 7px 30px;
  font-size: 0.78rem;
  font-weight: 700;
  letter-spacing: 0.06em;
  text-transform: uppercase;
}
.l02-top-grid {
  display: grid;
  grid-template-columns: 1.35fr 1fr;
  gap: 24px;
  align-items: start;
  margin-bottom: 22px;
}
.l02-title-underline {
  border-bottom: 3.5px solid #9a6c11;
  padding-bottom: 12px;
  margin-bottom: 14px;
}
.l02-bot-grid {
  display: grid;
  grid-template-columns: repeat(3, minmax(0, 1fr));
  gap: 22px;
  padding-top: 18px;
  border-top: 1.5px solid #cbd5e1;
}
.l02-col + .l02-col {
  border-left: 1px solid #e2e8f0;
  padding-left: 20px;
}

/* --- LAYOUT 03 (Inspiração Imagem 3: Finovate) --- */
.l03-banner {
  position: relative;
  min-height: 300px;
  border-radius: 4px;
  overflow: hidden;
  margin-bottom: 24px;
}
.l03-banner img {
  position: absolute;
  inset: 0;
  width: 100%;
  height: 100%;
  object-fit: cover;
}
.l03-banner-inner {
  position: relative;
  z-index: 2;
  min-height: 300px;
  box-sizing: border-box;
  display: flex;
  align-items: flex-end;
  justify-content: space-between;
  gap: 20px;
  padding: 26px 28px;
  background: linear-gradient(95deg, rgba(15,37,55,0.88) 0%, rgba(15,37,55,0.52) 55%, rgba(15,37,55,0.18) 100%);
}
.l03-banner-title {
  max-width: 660px;
  color: #ffffff;
}
.l03-banner-title h2 {
  font-family: "Newsreader", Georgia, serif;
  font-size: clamp(1.7rem, 2.5vw, 2.35rem);
  font-weight: 800;
  line-height: 1.08;
  margin: 6px 0 0 0;
  color: #ffffff;
}
.l03-kpi-card {
  background: #ffffff;
  border-radius: 5px;
  padding: 14px 18px;
  min-width: 185px;
  max-width: 240px;
  box-shadow: 0 8px 20px rgba(0,0,0,0.22);
  border-top: 4px solid #c8942b;
}
.l03-bot-grid {
  display: grid;
  grid-template-columns: 1.05fr 0.95fr;
  gap: 26px;
  align-items: stretch;
}
.l03-gold-heading {
  font-family: "Newsreader", Georgia, serif;
  font-size: 1.15rem;
  font-weight: 800;
  color: #9a6c11;
  margin: 14px 0 6px 0;
}

/* --- LAYOUT 04 (Capa + 3 Colunas + Fotos Empilhadas) --- */
.l04-masthead {
  text-align: center;
  border-top: 3px solid #0f2537;
  border-bottom: 1.5px solid #0f2537;
  padding: 18px 16px;
  margin-bottom: 22px;
}
.l04-cols {
  display: grid;
  grid-template-columns: 1.05fr 1.15fr 0.95fr;
  gap: 22px;
  align-items: start;
}

/* --- LAYOUT 05 (Mosaico em Z) --- */
.l05-row-a {
  display: grid;
  grid-template-columns: 0.9fr 1.2fr;
  gap: 24px;
  margin-bottom: 22px;
  align-items: stretch;
}
.l05-row-b {
  display: grid;
  grid-template-columns: 0.85fr 1.25fr;
  gap: 24px;
  align-items: start;
}
.l05-prose-2col {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 18px;
}

/* --- LAYOUT 06 (Sidebar Azul-Petróleo à Esquerda + Revista Direita) --- */
.l06-wrap {
  display: grid;
  grid-template-columns: 320px minmax(0, 1fr);
}
.l06-sidebar {
  background: #0b3948;
  color: #f1f5f9;
  padding: 26px 22px;
  display: flex;
  flex-direction: column;
  gap: 16px;
}
.l06-main {
  padding: 26px 30px;
}
.l06-2col {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 20px;
  margin-top: 16px;
}

/* --- LAYOUT 07 (Tríptico Visual + Capitular em 3 Colunas) --- */
.l07-strip {
  display: grid;
  grid-template-columns: 1.35fr 0.95fr 0.65fr;
  gap: 14px;
  margin-bottom: 22px;
  align-items: stretch;
}
.l07-cols-3 {
  display: grid;
  grid-template-columns: repeat(3, minmax(0, 1fr));
  gap: 22px;
}
.l07-dropcap::first-letter {
  font-family: "Newsreader", Georgia, serif;
  font-size: 3.1rem;
  font-weight: 800;
  float: left;
  line-height: 0.85;
  padding-right: 8px;
  padding-top: 4px;
  color: #0f2537;
}

/* --- LAYOUT 08 (Ilha Central Fotográfica) --- */
.l08-grid {
  display: grid;
  grid-template-columns: 1fr 1.15fr 1fr;
  gap: 22px;
  align-items: start;
}

/* --- LAYOUT 09 (Coluna Vertical Direita + Dupla Caixa) --- */
.l09-wrap {
  display: grid;
  grid-template-columns: 1.35fr 0.95fr;
  gap: 24px;
  align-items: stretch;
}
.l09-twin-boxes {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 14px;
  margin-top: 16px;
}
.l09-tall-photo {
  position: relative;
  min-height: 520px;
  border-radius: 5px;
  overflow: hidden;
}
.l09-tall-photo img.bg {
  position: absolute;
  inset: 0;
  width: 100%;
  height: 100%;
  object-fit: cover;
}
.l09-tall-overlay {
  position: relative;
  z-index: 2;
  height: 100%;
  min-height: 520px;
  padding: 20px;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  background: linear-gradient(180deg, rgba(15,37,55,0.68) 0%, rgba(15,37,55,0.18) 50%, rgba(15,37,55,0.88) 100%);
  color: #ffffff;
}

/* --- LAYOUT 10 (Coluna Fixa Esquerda + Grid Modular 2x2) --- */
.l10-wrap {
  display: grid;
  grid-template-columns: 0.72fr 1.28fr;
  gap: 24px;
  align-items: start;
}
.l10-mod-grid {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 18px;
}
.l10-tile {
  background: #faf8f5;
  border: 1px solid #e2e8f0;
  border-radius: 5px;
  padding: 16px;
}

@media (max-width: 1120px) {
  .l06-wrap, .l09-wrap, .l10-wrap { grid-template-columns: 1fr; }
  .l07-strip, .l07-cols-3, .l08-grid, .l04-cols, .l01-bot-grid, .l02-bot-grid { grid-template-columns: 1fr; }
  .l02-col + .l02-col { border-left: none; padding-left: 0; border-top: 1px solid #e2e8f0; padding-top: 14px; }
}
@media (max-width: 820px) {
  .l01-top-grid, .l02-top-grid, .l03-bot-grid, .l05-row-a, .l05-row-b, .l05-prose-2col, .l06-2col, .l09-twin-boxes, .l10-mod-grid {
    grid-template-columns: 1fr;
  }
  .l03-banner-inner { flex-direction: column; align-items: flex-start; }
  .jet-mag-body { padding: 18px 16px; }
  .jet-mag-topbar, .jet-mag-footer { padding: 12px 16px; }
}
'

# ------------------------------------------------------------------------------
# 3. RENDERIZADOR DOS 10 LAYOUTS MODULARES
# ------------------------------------------------------------------------------
gerar_ul_itens <- function(itens, cls = "jet-mag-list") {
  lis <- paste0("<li>", vapply(itens, fmt_rich_txt, character(1)), "</li>", collapse = "")
  sprintf('<ul class="%s">%s</ul>', cls, lis)
}

renderizar_layout_revista <- function(post, layout_id = post$LAYOUT_ID, img_prefix = "", eh_exemplo = FALSE) {
  lid <- sprintf("%02d", as.integer(layout_id))
  img1 <- resolver_img_src(post$IMAGEM_PRINCIPAL, img_prefix)
  img2 <- resolver_img_src(post$IMAGEM_SECUNDARIA, img_prefix)
  titulo <- esc_html(post$TITULO)
  sub <- fmt_rich_txt(post$SUBTITULO)
  ed <- esc_html(post$EDITORIA)
  dt <- esc_html(post$DATA)
  pesq <- esc_html(post$PESQUISA)
  t_img1 <- esc_html(post$TITULO_IMAGEM_PRINCIPAL)
  leg1 <- esc_html(post$LEGENDA_IMAGEM_PRINCIPAL)
  leg2 <- esc_html(post$LEGENDA_IMAGEM_SECUNDARIA)
  kpi_v <- esc_html(post$INDICADOR_DESTAQUE_VALOR)
  kpi_r <- esc_html(post$INDICADOR_DESTAQUE_ROTULO)
  cit <- fmt_rich_txt(post$CITACAO_DESTAQUE)
  s1 <- esc_html(post$SUBTITULO_1)
  p1 <- fmt_rich_txt(post$PARAGRAFO_1)
  p2 <- fmt_rich_txt(post$PARAGRAFO_2)
  s2 <- esc_html(post$SUBTITULO_2)
  p3 <- fmt_rich_txt(post$PARAGRAFO_3)
  p4 <- fmt_rich_txt(post$PARAGRAFO_4)
  cx_t <- esc_html(post$CAIXA_DESTAQUE_TITULO)
  cx_ul <- gerar_ul_itens(post$CAIXA_DESTAQUE_ITENS)
  autor <- esc_html(post$AUTOR)
  cargo <- esc_html(post$CARGO_AUTOR)
  lnk_t <- esc_html(post$LINK_TEXTO)
  lnk_u <- esc_html(if (nzchar(img_prefix)) paste0("../../", post$LINK_URL) else post$LINK_URL)

  badge_layout <- if (eh_exemplo) {
    sprintf('<span style="background:#f3be4c;color:#0f2537;padding:2px 8px;border-radius:3px;font-weight:800;">Layout %s • %s</span>', lid, esc_html(NOMES_LAYOUTS[lid]))
  } else {
    sprintf('<span>%s &nbsp;·&nbsp; %s</span>', pesq, dt)
  }

  topbar <- sprintf('
    <div class="jet-mag-topbar">
      <span class="jet-mag-topbar-brand"><span class="jet-mag-mini-badge">JET</span> %s</span>
      %s
    </div>', ed, badge_layout)

  footer <- sprintf('
    <div class="jet-mag-footer">
      <div>Por <strong>%s</strong> • %s &nbsp;|&nbsp; <span style="color:#64748b;">%s (Layout %s)</span></div>
      <a href="%s" class="jet-mag-cta">%s</a>
    </div>', autor, cargo, dt, lid, lnk_u, lnk_t)

  corpo <- switch(lid,
    "01" = sprintf('
      <div class="jet-mag-body">
        <div class="l01-ribbon">
          <div class="l01-ribbon-tag">Edição Analítica • %s</div>
          <div class="l01-ribbon-bar"></div>
        </div>
        <div class="l01-top-grid">
          <div class="l01-hero-overlay">
            <img src="%s" alt="%s" />
            <div class="l01-hero-scrim">
              <h2>%s</h2>
            </div>
          </div>
          <div style="display:flex;flex-direction:column;justify-content:center;">
            <span class="jet-mag-kicker">%s</span>
            <p class="jet-mag-sub" style="color:#0f2537;font-weight:600;">%s</p>
            <p class="jet-mag-p">%s</p>
          </div>
        </div>
        <div class="l01-bot-grid">
          <div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <div class="jet-mag-quote">“%s”</div>
          </div>
          <div>
            <div class="jet-mag-photo-frame" style="height:210px;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
            <h3 class="jet-mag-h3" style="margin-top:12px;">%s</h3>
            <p class="jet-mag-p">%s</p>
          </div>
          <div style="display:flex;flex-direction:column;gap:14px;">
            <p class="jet-mag-p">%s</p>
            <div class="jet-mag-gold-box">
              <div class="jet-mag-kpi-big">%s</div>
              <div class="jet-mag-kpi-lbl" style="margin-bottom:10px;">%s</div>
              <h4>%s</h4>
              %s
            </div>
          </div>
        </div>
      </div>', pesq, img1, t_img1, titulo, ed, sub, p1, s1, p2, cit, img2, leg2, leg2, s2, p3, p4, kpi_v, kpi_r, cx_t, cx_ul),

    "02" = sprintf('
      <div class="l02-color-bar">%s &nbsp;•&nbsp; %s</div>
      <div class="jet-mag-body">
        <div class="l02-top-grid">
          <div>
            <div class="jet-mag-photo-frame" style="height:310px;border:1px solid #cbd5e1;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
          </div>
          <div>
            <h2 class="jet-mag-h1 l02-title-underline" style="font-size:clamp(1.65rem,2.4vw,2.2rem);">%s</h2>
            <p class="jet-mag-sub">%s</p>
            <p class="jet-mag-p">%s</p>
          </div>
        </div>
        <div class="l02-bot-grid">
          <div class="l02-col">
            <h3 class="jet-mag-h3">%s</h3>
            %s
            <div style="margin-top:16px;padding-top:12px;border-top:2px solid #9a6c11;">
              <div class="jet-mag-kpi-big">%s</div>
              <div class="jet-mag-kpi-lbl">%s</div>
            </div>
          </div>
          <div class="l02-col">
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <h3 class="jet-mag-h3" style="margin-top:14px;">%s</h3>
            <p class="jet-mag-p">%s</p>
          </div>
          <div class="l02-col">
            <h3 class="jet-mag-h3">Síntese &amp; Leitura Regional</h3>
            <p class="jet-mag-p">%s</p>
            <div class="jet-mag-photo-frame" style="height:135px;margin-top:12px;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
          </div>
        </div>
      </div>', ed, dt, img1, t_img1, leg1, titulo, sub, p1, cx_t, cx_ul, kpi_v, kpi_r, s1, p2, s2, p3, p4, img2, leg2, leg2),

    "03" = sprintf('
      <div class="jet-mag-body">
        <div class="l03-banner">
          <img src="%s" alt="%s" />
          <div class="l03-banner-inner">
            <div class="l03-banner-title">
              <span style="display:inline-block;background:#c8942b;color:#0f2537;padding:3px 9px;border-radius:3px;font-size:0.70rem;font-weight:800;letter-spacing:0.08em;text-transform:uppercase;">%s</span>
              <h2>%s</h2>
            </div>
            <div class="l03-kpi-card">
              <div class="jet-mag-kpi-big" style="font-size:1.85rem;">%s</div>
              <div class="jet-mag-kpi-lbl" style="color:#475569;">%s</div>
            </div>
          </div>
        </div>
        <div class="l03-bot-grid">
          <div>
            <p class="jet-mag-sub" style="color:#0f2537;font-weight:600;">%s</p>
            <h3 class="l03-gold-heading">%s</h3>
            <p class="jet-mag-p">%s</p>
            <p class="jet-mag-p">%s</p>
            <h3 class="l03-gold-heading">%s</h3>
            <p class="jet-mag-p">%s</p>
          </div>
          <div class="jet-mag-navy-box" style="display:flex;flex-direction:column;justify-content:space-between;gap:14px;">
            <div>
              <span class="jet-mag-kicker" style="color:#f3be4c;">Em Foco • %s</span>
              <h3 style="margin:2px 0 10px 0;font-size:1.28rem;">%s</h3>
              <p class="jet-mag-p" style="color:#e2e8f0;">%s</p>
              <div style="margin-top:10px;color:#f1f5f9;">%s</div>
            </div>
            <div>
              <div class="jet-mag-photo-frame" style="height:175px;border:1px solid rgba(255,255,255,0.2);">
                <img src="%s" alt="%s" />
              </div>
              <p class="jet-mag-caption" style="color:#cbd5e1;margin-bottom:0;">%s</p>
            </div>
          </div>
        </div>
      </div>', img1, t_img1, pesq, titulo, kpi_v, kpi_r, sub, s1, p1, p2, s2, p3, pesq, cx_t, p4, cx_ul, img2, leg2, leg2),

    "04" = sprintf('
      <div class="jet-mag-body">
        <div class="l04-masthead">
          <span class="jet-mag-kicker">%s &nbsp;•&nbsp; %s</span>
          <h2 class="jet-mag-h1" style="font-size:clamp(1.65rem,2.4vw,2.2rem);margin-bottom:8px;">%s</h2>
          <p class="jet-mag-sub" style="max-width:860px;margin:0 auto;">%s</p>
        </div>
        <div class="l04-cols">
          <div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <div class="jet-mag-quote">“%s”</div>
            <p class="jet-mag-p">%s</p>
          </div>
          <div>
            <div class="jet-mag-photo-frame" style="height:190px;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
            <div class="jet-mag-photo-frame" style="height:170px;margin-top:14px;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
          </div>
          <div style="display:flex;flex-direction:column;gap:14px;">
            <div class="jet-mag-navy-box">
              <div class="jet-mag-kpi-big">%s</div>
              <div class="jet-mag-kpi-lbl" style="color:#cbd5e1;">%s</div>
            </div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <p class="jet-mag-p">%s</p>
            <div style="background:#faf8f5;border:1px solid #cbd5e1;border-top:3px solid #c8942b;padding:12px 14px;border-radius:4px;">
              <h4 style="font-family:\'Newsreader\',serif;font-size:0.98rem;font-weight:800;color:#0f2537;margin:0 0 6px 0;">%s</h4>
              %s
            </div>
          </div>
        </div>
      </div>', ed, dt, titulo, sub, s1, p1, cit, p2, img1, t_img1, leg1, img2, leg2, leg2, kpi_v, kpi_r, s2, p3, p4, cx_t, cx_ul),

    "05" = sprintf('
      <div class="jet-mag-body">
        <div class="l05-row-a">
          <div style="display:flex;flex-direction:column;justify-content:space-between;gap:12px;">
            <div>
              <span class="jet-mag-kicker">%s</span>
              <h2 class="jet-mag-h1" style="font-size:clamp(1.5rem,2.1vw,1.95rem);">%s</h2>
              <p class="jet-mag-sub">%s</p>
            </div>
            <div class="jet-mag-gold-box" style="padding:14px 16px;">
              <div style="display:flex;align-items:baseline;gap:12px;margin-bottom:6px;">
                <span class="jet-mag-kpi-big" style="font-size:1.7rem;">%s</span>
                <span class="jet-mag-kpi-lbl">%s</span>
              </div>
              <div style="font-size:0.82rem;font-weight:600;">“%s”</div>
            </div>
          </div>
          <div class="l01-hero-overlay" style="min-height:285px;border-bottom:4px solid #0f2537;">
            <img src="%s" alt="%s" />
            <div class="l01-hero-scrim" style="min-height:285px;">
              <span style="font-size:0.70rem;font-weight:800;letter-spacing:0.08em;text-transform:uppercase;color:#f3be4c;margin-bottom:4px;">%s</span>
              <h2 style="font-size:1.35rem;">%s</h2>
              <p style="margin:6px 0 0 0;font-size:0.77rem;color:#e2e8f0;">%s</p>
            </div>
          </div>
        </div>
        <div class="l05-row-b">
          <div>
            <div class="jet-mag-photo-frame" style="height:220px;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
            <div style="background:#f8fafc;border:1px solid #e2e8f0;padding:12px 14px;border-radius:4px;margin-top:10px;">
              <h4 style="font-family:\'Newsreader\',serif;font-size:0.98rem;font-weight:800;color:#0f2537;margin:0 0 6px 0;">%s</h4>
              %s
            </div>
          </div>
          <div class="l05-prose-2col">
            <div>
              <h3 class="jet-mag-h3">%s</h3>
              <p class="jet-mag-p">%s</p>
              <p class="jet-mag-p">%s</p>
            </div>
            <div>
              <h3 class="jet-mag-h3">%s</h3>
              <p class="jet-mag-p">%s</p>
              <p class="jet-mag-p">%s</p>
            </div>
          </div>
        </div>
      </div>', ed, titulo, sub, kpi_v, kpi_r, cit, img1, t_img1, pesq, t_img1, leg1, img2, leg2, leg2, cx_t, cx_ul, s1, p1, p2, s2, p3, p4),

    "06" = sprintf('
      <div class="l06-wrap">
        <div class="l06-sidebar">
          <div>
            <span style="display:inline-block;background:#c8942b;color:#0f2537;padding:3px 9px;border-radius:3px;font-size:0.68rem;font-weight:800;letter-spacing:0.08em;text-transform:uppercase;">%s</span>
            <div class="jet-mag-kpi-big" style="color:#f3be4c;margin-top:12px;">%s</div>
            <div class="jet-mag-kpi-lbl" style="color:#cbd5e1;">%s</div>
          </div>
          <div class="jet-mag-photo-frame" style="height:170px;border:1.5px solid rgba(255,255,255,0.22);">
            <img src="%s" alt="%s" />
          </div>
          <p class="jet-mag-caption" style="color:#cbd5e1;margin-top:-8px;">%s</p>
          <div style="border-top:1px solid rgba(255,255,255,0.18);padding-top:12px;">
            <h4 style="font-family:\'Newsreader\',serif;font-size:1.06rem;font-weight:800;color:#ffffff;margin:0 0 8px 0;">%s</h4>
            %s
          </div>
          <div style="margin-top:auto;font-size:0.80rem;font-style:italic;color:#fde68a;border-left:2px solid #c8942b;padding-left:10px;">
            “%s”
          </div>
        </div>
        <div class="l06-main">
          <span class="jet-mag-kicker">%s &nbsp;•&nbsp; %s</span>
          <h2 class="jet-mag-h1" style="font-size:clamp(1.6rem,2.3vw,2.15rem);">%s</h2>
          <p class="jet-mag-sub">%s</p>
          <div class="jet-mag-photo-frame" style="height:245px;">
            <img src="%s" alt="%s" />
          </div>
          <p class="jet-mag-caption">%s</p>
          <div class="l06-2col">
            <div>
              <h3 class="jet-mag-h3">%s</h3>
              <p class="jet-mag-p">%s</p>
              <p class="jet-mag-p">%s</p>
            </div>
            <div>
              <h3 class="jet-mag-h3">%s</h3>
              <p class="jet-mag-p">%s</p>
              <p class="jet-mag-p">%s</p>
            </div>
          </div>
        </div>
      </div>', pesq, kpi_v, kpi_r, img2, leg2, leg2, cx_t, cx_ul, cit, ed, dt, titulo, sub, img1, t_img1, leg1, s1, p1, p2, s2, p3, p4),

    "07" = sprintf('
      <div class="jet-mag-body">
        <span class="jet-mag-kicker">%s &nbsp;•&nbsp; %s</span>
        <h2 class="jet-mag-h1" style="font-size:clamp(1.65rem,2.35vw,2.2rem);">%s</h2>
        <p class="jet-mag-sub" style="border-bottom:1.5px solid #e2e8f0;padding-bottom:14px;">%s</p>
        <div class="l07-strip">
          <div class="l01-hero-overlay" style="min-height:225px;border-bottom:3px solid #c8942b;">
            <img src="%s" alt="%s" />
            <div class="l01-hero-scrim" style="min-height:225px;padding:16px;">
              <h2 style="font-size:1.18rem;">%s</h2>
            </div>
          </div>
          <div class="jet-mag-photo-frame" style="min-height:225px;">
            <img src="%s" alt="%s" />
          </div>
          <div class="jet-mag-gold-box" style="display:flex;flex-direction:column;justify-content:center;text-align:center;">
            <div class="jet-mag-kpi-big">%s</div>
            <div class="jet-mag-kpi-lbl">%s</div>
          </div>
        </div>
        <div class="l07-cols-3">
          <div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p l07-dropcap">%s</p>
            <p class="jet-mag-p">%s</p>
          </div>
          <div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <p class="jet-mag-p">%s</p>
          </div>
          <div>
            <div style="background:#faf8f5;border:1px solid #cbd5e1;border-top:3.5px solid #0f2537;padding:16px;border-radius:4px;">
              <h4 style="font-family:\'Newsreader\',serif;font-size:1.05rem;font-weight:800;color:#0f2537;margin:0 0 8px 0;">%s</h4>
              %s
            </div>
            <div class="jet-mag-quote" style="margin-top:14px;">“%s”</div>
          </div>
        </div>
      </div>', ed, dt, titulo, sub, img1, t_img1, t_img1, img2, leg2, kpi_v, kpi_r, s1, p1, p2, s2, p3, p4, cx_t, cx_ul, cit),

    "08" = sprintf('
      <div class="jet-mag-body">
        <div style="border-bottom:2px solid #0f2537;padding-bottom:14px;margin-bottom:22px;">
          <span class="jet-mag-kicker">%s &nbsp;•&nbsp; %s</span>
          <h2 class="jet-mag-h1" style="font-size:clamp(1.6rem,2.3vw,2.15rem);">%s</h2>
          <p class="jet-mag-sub" style="margin-bottom:0;">%s</p>
        </div>
        <div class="l08-grid">
          <div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <p class="jet-mag-p">%s</p>
            <div class="jet-mag-quote">“%s”</div>
          </div>
          <div>
            <div class="jet-mag-photo-frame" style="height:260px;border-radius:5px 5px 0 0;">
              <img src="%s" alt="%s" />
            </div>
            <div class="jet-mag-gold-box" style="border-radius:0 0 5px 5px;">
              <div class="jet-mag-kpi-big">%s</div>
              <div class="jet-mag-kpi-lbl" style="margin-bottom:8px;">%s</div>
              <h4 style="margin-top:6px;">%s</h4>
              %s
            </div>
          </div>
          <div>
            <h3 class="jet-mag-h3">%s</h3>
            <p class="jet-mag-p">%s</p>
            <p class="jet-mag-p">%s</p>
            <div class="jet-mag-photo-frame" style="height:145px;margin-top:10px;">
              <img src="%s" alt="%s" />
            </div>
            <p class="jet-mag-caption">%s</p>
          </div>
        </div>
      </div>', ed, dt, titulo, sub, s1, p1, p2, cit, img1, t_img1, kpi_v, kpi_r, cx_t, cx_ul, s2, p3, p4, img2, leg2, leg2),

    "09" = sprintf('
      <div class="jet-mag-body">
        <div class="l09-wrap">
          <div style="display:flex;flex-direction:column;justify-content:space-between;">
            <div>
              <span class="jet-mag-kicker">%s &nbsp;•&nbsp; %s</span>
              <h2 class="jet-mag-h1" style="font-size:clamp(1.55rem,2.2vw,2.05rem);">%s</h2>
              <p class="jet-mag-sub">%s</p>
              <div class="l05-prose-2col" style="margin-top:12px;">
                <div>
                  <h3 class="jet-mag-h3">%s</h3>
                  <p class="jet-mag-p">%s</p>
                  <p class="jet-mag-p">%s</p>
                </div>
                <div>
                  <h3 class="jet-mag-h3">%s</h3>
                  <p class="jet-mag-p">%s</p>
                  <p class="jet-mag-p">%s</p>
                </div>
              </div>
            </div>
            <div class="l09-twin-boxes">
              <div class="jet-mag-navy-box">
                <div class="jet-mag-kpi-big">%s</div>
                <div class="jet-mag-kpi-lbl" style="color:#cbd5e1;margin-bottom:8px;">%s</div>
                <div style="font-size:0.80rem;font-style:italic;color:#e2e8f0;">“%s”</div>
              </div>
              <div class="jet-mag-gold-box">
                <h4>%s</h4>
                %s
              </div>
            </div>
          </div>
          <div class="l09-tall-photo">
            <img class="bg" src="%s" alt="%s" />
            <div class="l09-tall-overlay">
              <div>
                <span style="display:inline-block;background:#c8942b;color:#0f2537;padding:3px 9px;border-radius:3px;font-size:0.68rem;font-weight:800;text-transform:uppercase;">%s</span>
                <h3 style="font-family:\'Newsreader\',serif;font-size:1.35rem;font-weight:800;color:#ffffff;margin:10px 0 0 0;">%s</h3>
              </div>
              <div style="background:rgba(15,37,55,0.86);border:1px solid rgba(255,255,255,0.2);border-radius:4px;padding:10px;">
                <div class="jet-mag-photo-frame" style="height:105px;margin-bottom:6px;">
                  <img src="%s" alt="%s" />
                </div>
                <div style="font-size:0.75rem;color:#e2e8f0;line-height:1.4;">%s</div>
              </div>
            </div>
          </div>
        </div>
      </div>', ed, dt, titulo, sub, s1, p1, p2, s2, p3, p4, kpi_v, kpi_r, cit, cx_t, cx_ul, img1, t_img1, pesq, t_img1, img2, leg2, leg2),

    "10" = sprintf('
      <div class="jet-mag-body">
        <div class="l10-wrap">
          <div style="border-right:1.5px solid #e2e8f0;padding-right:20px;">
            <span class="jet-mag-kicker">%s &nbsp;•&nbsp; %s</span>
            <h2 class="jet-mag-h1" style="font-size:clamp(1.6rem,2.1vw,2.05rem);">%s</h2>
            <p class="jet-mag-sub">%s</p>
            <div class="jet-mag-quote">“%s”</div>
            <div class="jet-mag-navy-box" style="margin-top:14px;">
              <div class="jet-mag-kpi-big">%s</div>
              <div class="jet-mag-kpi-lbl" style="color:#cbd5e1;">%s</div>
            </div>
          </div>
          <div class="l10-mod-grid">
            <div class="l10-tile" style="padding:10px;">
              <div class="jet-mag-photo-frame" style="height:190px;">
                <img src="%s" alt="%s" />
              </div>
              <p class="jet-mag-caption" style="margin-bottom:0;">%s</p>
            </div>
            <div class="l10-tile">
              <h3 class="jet-mag-h3">%s</h3>
              <p class="jet-mag-p">%s</p>
              <p class="jet-mag-p">%s</p>
            </div>
            <div class="l10-tile">
              <h3 class="jet-mag-h3">%s</h3>
              <p class="jet-mag-p">%s</p>
              <p class="jet-mag-p">%s</p>
            </div>
            <div class="l10-tile" style="padding:10px;display:flex;flex-direction:column;gap:10px;">
              <div class="jet-mag-photo-frame" style="height:130px;">
                <img src="%s" alt="%s" />
              </div>
              <div class="jet-mag-gold-box" style="padding:12px 14px;">
                <h4 style="font-size:0.98rem;">%s</h4>
                %s
              </div>
            </div>
          </div>
        </div>
      </div>', ed, dt, titulo, sub, cit, kpi_v, kpi_r, img1, t_img1, leg1, s1, p1, p2, s2, p3, p4, img2, leg2, cx_t, cx_ul)
  )

  sprintf('<article class="jet-mag-sheet" data-layout="%s">%s%s%s</article>', lid, topbar, corpo, footer)
}

# ------------------------------------------------------------------------------
# 4. BARRA GLOBAL DE NAVEGAÇÃO (COM FEED E BOLETINS SEPARADOS)
# ------------------------------------------------------------------------------
gerar_topbar_html <- function(aba_ativa = c("feed", "boletins")) {
  aba_ativa <- match.arg(aba_ativa)
  cls_feed <- if (aba_ativa == "feed") "jet-eco-tab active" else "jet-eco-tab"
  cls_bol  <- if (aba_ativa == "boletins") "jet-eco-tab active" else "jet-eco-tab"
  sprintf('
<header class="jet-eco-topbar">
  <div class="jet-eco-topbar-inner">
    <a href="index.html" class="jet-eco-brand">
      <span class="jet-monogram-badge" aria-hidden="true">JET</span>
      <div class="jet-eco-brand-txt">
        <strong>Jornal Econômico do Tocantins</strong>
        <span>Inteligência Agropecuária &amp; Econômica</span>
      </div>
    </a>
    <nav class="jet-eco-nav" aria-label="Navegação Principal JET">
      <a href="index.html" class="jet-eco-tab">Início</a>
      <a href="news.html" class="%s">Feed</a>
      <a href="boletins.html" class="%s">Boletins</a>
      <a href="index.html#banco-de-dados" class="jet-eco-tab">Banco de Dados</a>
      <a href="agro.html" class="jet-eco-tab">
        <svg class="jet-panel-svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
          <path d="M12 22V10"></path>
          <path d="M12 14c-4 0-7-3-7-7 4 0 7 3 7 7z"></path>
          <path d="M12 11c4 0 7-3 7-7-4 0-7 3-7 7z"></path>
        </svg>
        <span>Painel Agropecuário</span>
      </a>
      <a href="index.html#painel" class="jet-eco-tab">
        <svg class="jet-panel-svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
          <rect x="3" y="3" width="18" height="18" rx="3"></rect>
          <line x1="8" y1="16" x2="8" y2="11"></line>
          <line x1="12" y1="16" x2="12" y2="7"></line>
          <line x1="16" y1="16" x2="16" y2="13"></line>
        </svg>
        <span>Painel Tocantins</span>
      </a>
    </nav>
  </div>
</header>', cls_feed, cls_bol)
}

CSS_TOPBAR_COMUM <- '
:root {
  --jet-navy: #0f2537;
  --jet-teal: #0b3948;
  --jet-navy-soft: #244b6b;
  --jet-gold: #c8942b;
  --jet-gold-deep: #9a6c11;
  --jet-paper: #faf8f5;
  --jet-surface: #ffffff;
  --jet-rule: #cbd5e1;
  --jet-rule-soft: #e2e8f0;
  --jet-text: #1e293b;
  --jet-muted: #475569;
  --jet-serif: "Newsreader", Georgia, "Times New Roman", serif;
  --jet-sans: "Plus Jakarta Sans", -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, Arial, sans-serif;
}
html, body {
  background-color: var(--jet-paper);
  color: var(--jet-text);
  font-family: var(--jet-sans);
  margin: 0;
  padding: 0;
  max-width: 100%;
  overflow-x: hidden;
  -webkit-font-smoothing: antialiased;
}
.quarto-title-banner, #title-block-header, #quarto-header { display: none !important; }
.jet-eco-topbar {
  position: sticky;
  top: 0;
  z-index: 1100;
  background: rgba(255, 255, 255, 0.97);
  backdrop-filter: blur(8px);
  border-bottom: 1.5px solid var(--jet-navy);
  width: 100vw;
  margin-left: calc(50% - 50vw);
}
.jet-eco-topbar-inner {
  max-width: 1560px;
  width: 95vw;
  margin: 0 auto;
  padding: 9px 12px;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 14px;
  flex-wrap: wrap;
}
.jet-eco-brand {
  display: inline-flex;
  align-items: center;
  gap: 11px;
  text-decoration: none !important;
  color: var(--jet-navy) !important;
}
.jet-monogram-badge {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  width: 34px;
  height: 34px;
  border-radius: 4px;
  background: var(--jet-navy);
  color: var(--jet-gold);
  font-family: var(--jet-serif);
  font-weight: 800;
  font-size: 0.88rem;
  letter-spacing: 0.04em;
  border: 1px solid var(--jet-gold);
  flex-shrink: 0;
}
.jet-eco-brand-txt { display: flex; flex-direction: column; line-height: 1.15; }
.jet-eco-brand-txt strong { font-family: var(--jet-serif); font-size: 0.98rem; font-weight: 800; color: var(--jet-navy); }
.jet-eco-brand-txt span { font-size: 0.67rem; color: #64748b; letter-spacing: 0.08em; text-transform: uppercase; font-weight: 600; }
.jet-eco-nav { display: flex; align-items: center; gap: 6px; flex-wrap: wrap; }
.jet-eco-tab {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  gap: 7px;
  padding: 8px 14px;
  border-radius: 4px;
  font-size: 0.82rem;
  font-weight: 700;
  text-decoration: none !important;
  color: var(--jet-navy) !important;
  background: #ffffff;
  border: 1px solid var(--jet-rule);
  transition: background 0.18s ease, color 0.18s ease, border-color 0.18s ease;
  white-space: nowrap;
}
.jet-eco-tab:hover { background: var(--jet-paper); border-color: var(--jet-navy); }
.jet-eco-tab.active {
  background: var(--jet-navy);
  color: #ffffff !important;
  border-color: var(--jet-navy);
  box-shadow: inset 0 -2.5px 0 var(--jet-gold);
}
.jet-panel-svg { width: 15px; height: 15px; flex-shrink: 0; }
'

# ------------------------------------------------------------------------------
# 5. CARREGA publicacoes.json (SE AUSENTE, MIGRA .txt -> publicacoes.json)
#    E GERA OS 11 EXEMPLOS VISUAIS EM feed/layouts_exemplos/
# ------------------------------------------------------------------------------
if (!file.exists("feed/publicacoes.json") && file.exists("scripts/migrar_feed_para_json.R")) {
  source("scripts/migrar_feed_para_json.R", local = TRUE)
}
pub_json_raw <- paste(readLines("feed/publicacoes.json", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
css_feed_shared <- paste(readLines("feed/jet_feed_styles.css", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
js_feed_renderer <- paste(readLines("feed/jet_feed_renderer.js", warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Garante catálogo de 11 layouts (01..10 + 11 Padrão Jornal) em feed/layouts_exemplos/
for (i_lay in 1:11) {
  lid <- sprintf("%02d", i_lay)
  doc_ind <- paste0('<!DOCTYPE html>
<html lang="pt-BR">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>Layout ', lid, ' | Catálogo Feed JET</title>
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=Newsreader:ital,opsz,wght@0,6..72,500;0,6..72,700;0,6..72,800;1,6..72,400;1,6..72,600&family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap" rel="stylesheet">
<script src="https://cdn.jsdelivr.net/npm/chart.js@4.4.4/dist/chart.umd.min.js"></script>
<style>
  body { margin: 0; padding: 24px 32px 48px 32px; background: #faf8f5; font-family: "Plus Jakarta Sans", Arial, sans-serif; color: #1e293b; }
  .cat-bar { max-width: 1320px; margin: 0 auto 18px auto; background: #0f2537; color: #fff; padding: 12px 18px; border-radius: 6px; display: flex; justify-content: space-between; align-items: center; gap: 12px; flex-wrap: wrap; }
  .cat-bar a { color: #f3be4c; font-weight: 700; text-decoration: none; font-size: 0.84rem; }
  .cat-stage { max-width: 1320px; margin: 0 auto; }
  ', css_feed_shared, '
</style>
</head>
<body>
  <div class="cat-bar">
    <div><strong id="lay-title">LAYOUT ', lid, ' DE 11</strong> <span style="opacity:0.85;font-size:0.82rem;" id="lay-desc"></span></div>
    <div><a href="CATALOGO_11_LAYOUTS.html">← Ver Todos os 11 Layouts no Catálogo</a></div>
  </div>
  <div class="cat-stage" id="cat-stage"></div>
  <script>', js_feed_renderer, '</script>
  <script>
    (function() {
      const posts = ', pub_json_raw, ';
      const basePost = JSON.parse(JSON.stringify(posts[(', i_lay, ' - 1) % posts.length]));
      const info = window.JETFeedRenderer.LAYOUTS["', lid, '"];
      document.getElementById("lay-title").textContent = "LAYOUT ', lid, ' DE 11 — " + info.nome;
      document.getElementById("lay-desc").textContent = " • " + info.descricao;
      window.JETFeedRenderer.applyLayoutPresetToPost(basePost, "', lid, '");
      window.JETFeedRenderer.renderPost(document.getElementById("cat-stage"), basePost, { imgPrefix: "../" });
    })();
  </script>
</body>
</html>')
  writeLines(doc_ind, sprintf("feed/layouts_exemplos/layout_%s_exemplo.html", lid), useBytes = TRUE)
}

doc_catalogo <- paste0('<!DOCTYPE html>
<html lang="pt-BR">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>Catálogo Oficial dos 11 Layouts do Feed | JET</title>
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=Newsreader:ital,opsz,wght@0,6..72,500;0,6..72,700;0,6..72,800;1,6..72,400;1,6..72,600&family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap" rel="stylesheet">
<script src="https://cdn.jsdelivr.net/npm/chart.js@4.4.4/dist/chart.umd.min.js"></script>
<style>
  body { margin: 0; background: #faf8f5; font-family: "Plus Jakarta Sans", Arial, sans-serif; color: #1e293b; }
  .cat-header { background: #0f2537; color: #ffffff; padding: 18px 28px; border-bottom: 3px solid #c8942b; }
  .cat-header-inner { max-width: 1520px; margin: 0 auto; display: flex; justify-content: space-between; align-items: center; gap: 16px; flex-wrap: wrap; }
  .cat-header h1 { font-family: "Newsreader", Georgia, serif; margin: 0 0 4px 0; font-size: 1.55rem; }
  .cat-header p { margin: 0; font-size: 0.86rem; color: #cbd5e1; }
  .cat-wrap { max-width: 1520px; width: 95vw; margin: 22px auto 50px auto; display: grid; grid-template-columns: 310px minmax(0, 1fr); gap: 24px; align-items: start; }
  .cat-nav { background: #ffffff; border: 1px solid #cbd5e1; border-radius: 6px; padding: 12px; position: sticky; top: 18px; display: flex; flex-direction: column; gap: 7px; }
  .cat-btn { text-align: left; border: 1px solid #e2e8f0; background: #ffffff; padding: 9px 12px; border-radius: 5px; cursor: pointer; display: flex; flex-direction: column; gap: 2px; transition: all 0.15s ease; }
  .cat-btn strong { font-size: 0.76rem; color: #9a6c11; text-transform: uppercase; letter-spacing: 0.06em; }
  .cat-btn span { font-size: 0.84rem; font-weight: 700; color: #0f2537; }
  .cat-btn:hover { border-color: #0f2537; background: #faf8f5; }
  .cat-btn.active { background: #0f2537; border-color: #0f2537; box-shadow: inset 3.5px 0 0 #c8942b; }
  .cat-btn.active strong { color: #f3be4c; }
  .cat-btn.active span { color: #ffffff; }
  .cat-desc { background: #ffffff; border: 1px solid #cbd5e1; border-left: 4px solid #c8942b; border-radius: 5px; padding: 14px 18px; margin-bottom: 16px; display: flex; justify-content: space-between; align-items: center; gap: 16px; flex-wrap: wrap; }
  .cat-desc h2 { font-family: "Newsreader", Georgia, serif; margin: 2px 0 4px 0; font-size: 1.25rem; color: #0f2537; }
  .cat-desc p { margin: 0; font-size: 0.85rem; color: #475569; }
  .cat-open-link { background: #0f2537; color: #fff; padding: 8px 14px; border-radius: 4px; text-decoration: none; font-size: 0.78rem; font-weight: 700; white-space: nowrap; }
  ', css_feed_shared, '
  @media (max-width: 960px) { .cat-wrap { grid-template-columns: 1fr; } .cat-nav { position: static; } }
</style>
</head>
<body>
  <header class="cat-header">
    <div class="cat-header-inner">
      <div>
        <h1>Catálogo Visual dos 11 Layouts do Feed JET</h1>
        <p>Modelos editáveis no <strong>JET Feed Studio</strong> (01–10 revista/newsletter + 11 Padrão Jornal horizontalizado).</p>
      </div>
      <a href="../../news.html" style="background:#c8942b;color:#0f2537;padding:8px 15px;border-radius:4px;font-weight:800;font-size:0.82rem;text-decoration:none;">Ir para a Aba Feed →</a>
    </div>
  </header>
  <main class="cat-wrap">
    <aside class="cat-nav" id="cat-nav" aria-label="Escolher Layout"></aside>
    <div>
      <div class="cat-desc">
        <div>
          <h2 id="cat-desc-title"></h2>
          <p id="cat-desc-text"></p>
        </div>
        <a id="cat-desc-link" href="#" target="_blank" class="cat-open-link">Abrir em aba isolada ↗</a>
      </div>
      <div id="cat-stage"></div>
    </div>
  </main>
  <script>', js_feed_renderer, '</script>
  <script>
    (function() {
      const posts = ', pub_json_raw, ';
      const nav = document.getElementById("cat-nav");
      const stage = document.getElementById("cat-stage");
      const layouts = window.JETFeedRenderer.LAYOUTS;
      const ids = Object.keys(layouts).sort();
      function showLayout(lid, idx) {
        nav.querySelectorAll(".cat-btn").forEach(b => b.classList.toggle("active", b.getAttribute("data-lid") === lid));
        const info = layouts[lid];
        document.getElementById("cat-desc-title").textContent = "Layout " + lid + " — " + info.nome;
        document.getElementById("cat-desc-text").textContent = info.descricao;
        document.getElementById("cat-desc-link").href = "layout_" + lid + "_exemplo.html";
        const clone = JSON.parse(JSON.stringify(posts[idx % posts.length]));
        window.JETFeedRenderer.applyLayoutPresetToPost(clone, lid);
        window.JETFeedRenderer.renderPost(stage, clone, { imgPrefix: "../" });
      }
      ids.forEach((lid, idx) => {
        const btn = document.createElement("button");
        btn.type = "button";
        btn.className = "cat-btn" + (idx === 0 ? " active" : "");
        btn.setAttribute("data-lid", lid);
        btn.innerHTML = `<strong>Layout ${lid}</strong><span>${layouts[lid].nome}</span>`;
        btn.addEventListener("click", () => showLayout(lid, idx));
        nav.appendChild(btn);
      });
      showLayout(ids[0], 0);
    })();
  </script>
</body>
</html>')
writeLines(doc_catalogo, "feed/layouts_exemplos/CATALOGO_11_LAYOUTS.html", useBytes = TRUE)
writeLines(doc_catalogo, "feed/layouts_exemplos/CATALOGO_10_LAYOUTS.html", useBytes = TRUE)
cat("[OK] 11 exemplos de layouts + CATALOGO_11_LAYOUTS.html gravados em D:/Journal/feed/layouts_exemplos/\n")

# ------------------------------------------------------------------------------
# 6. GERA news.qmd (ABA FEED DINÂMICA LENDO feed/publicacoes.json + FALLBACK)
# ------------------------------------------------------------------------------
news_qmd <- paste0('---
title: "Feed | Jornal Econômico do Tocantins"
lang: pt-BR
format:
  html:
    theme: cosmo
    page-layout: full
    toc: false
    smooth-scroll: true
    embed-resources: true
execute:
  echo: false
  warning: false
  message: false
---

```{=html}
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=Newsreader:ital,opsz,wght@0,6..72,500;0,6..72,700;0,6..72,800;1,6..72,400;1,6..72,600&family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap" rel="stylesheet">
<script src="https://cdn.jsdelivr.net/npm/chart.js@4.4.4/dist/chart.umd.min.js"></script>

<style>
', CSS_TOPBAR_COMUM, '
#quarto-content,
#quarto-content.page-columns,
#quarto-content.page-columns.page-full,
main.content,
main#quarto-document-content.content {
  display: block !important;
  grid-template-columns: none !important;
  max-width: 1560px !important;
  width: 95vw !important;
  margin: 0 auto !important;
  padding: 0 12px 54px 12px !important;
  box-sizing: border-box !important;
}
.jet-feed-head {
  padding: 18px 0 14px 0;
  margin-bottom: 20px;
  border-bottom: 2px solid var(--jet-navy);
  display: flex;
  align-items: flex-end;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 14px;
}
.jet-feed-head small {
  display: block;
  font-size: 0.70rem;
  font-weight: 800;
  letter-spacing: 0.1em;
  text-transform: uppercase;
  color: var(--jet-gold-deep);
  margin-bottom: 4px;
}
.jet-feed-head h1 {
  font-family: var(--jet-serif);
  font-size: clamp(1.75rem, 2.7vw, 2.3rem);
  font-weight: 800;
  color: var(--jet-navy);
  margin: 0;
  line-height: 1.1;
}
.jet-feed-head-right {
  display: flex;
  align-items: center;
  gap: 10px;
  flex-wrap: wrap;
}
.jet-feed-pager-btn {
  border: 1px solid var(--jet-rule);
  background: #ffffff;
  color: var(--jet-navy);
  font-size: 0.78rem;
  font-weight: 700;
  padding: 7px 12px;
  border-radius: 4px;
  cursor: pointer;
}
.jet-feed-pager-btn:hover {
  border-color: var(--jet-navy);
  background: #f1f5f9;
}
.jet-feed-workspace {
  display: grid !important;
  grid-template-columns: 335px minmax(0, 1fr) !important;
  gap: 24px;
  align-items: start;
  width: 100%;
}
.jet-news-rail {
  background: #ffffff;
  border: 1px solid var(--jet-rule);
  border-top: 3.5px solid var(--jet-navy);
  border-radius: 6px;
  padding: 16px;
  position: sticky;
  top: 70px;
  max-height: calc(100vh - 92px);
  display: flex;
  flex-direction: column;
  gap: 11px;
  box-shadow: 0 6px 18px rgba(15, 37, 55, 0.04);
  box-sizing: border-box;
  min-width: 0;
}
.jet-rail-title {
  font-family: var(--jet-serif);
  font-size: 1.08rem;
  font-weight: 800;
  color: var(--jet-navy);
  margin: 0;
}
.jet-rail-search,
.jet-rail-tema-select {
  width: 100%;
  border: 1px solid var(--jet-rule);
  border-radius: 4px;
  padding: 7px 10px;
  font-size: 0.80rem;
  font-family: var(--jet-sans);
  box-sizing: border-box;
  background: #ffffff;
  color: var(--jet-navy);
}
.jet-rail-tema-select { font-weight: 700; cursor: pointer; }
.jet-rail-search:focus,
.jet-rail-tema-select:focus {
  outline: none;
  border-color: var(--jet-navy);
}
.jet-topic-pills {
  display: flex;
  flex-wrap: wrap;
  gap: 5px;
}
.jet-topic-pill {
  border: 1px solid var(--jet-rule);
  background: #ffffff;
  color: var(--jet-navy);
  font-size: 0.69rem;
  font-weight: 700;
  padding: 4px 8px;
  border-radius: 14px;
  cursor: pointer;
}
.jet-topic-pill.active {
  background: var(--jet-navy);
  color: #ffffff;
  border-color: var(--jet-navy);
}
.jet-news-nav-list {
  display: flex;
  flex-direction: column;
  gap: 9px;
  overflow-y: auto;
  overflow-x: hidden;
  padding-right: 4px;
}
.jet-news-nav-item {
  position: relative;
  text-align: left;
  width: 100%;
  box-sizing: border-box;
  border: 1px solid #e2e8f0;
  background: #faf8f5;
  border-radius: 5px;
  padding: 10px 24px 10px 10px;
  display: grid;
  grid-template-columns: 74px minmax(0, 1fr);
  gap: 10px;
  align-items: center;
  cursor: pointer;
  transition: all 0.16s ease;
}
.jet-news-nav-item:hover {
  border-color: var(--jet-navy);
  background: #ffffff;
}
.jet-news-nav-item.active {
  background: var(--jet-navy);
  border-color: var(--jet-navy);
  color: #ffffff;
  box-shadow: inset 3.5px 0 0 var(--jet-gold);
}
.jet-news-new-dot {
  position: absolute;
  top: 7px;
  right: 7px;
  width: 17px;
  height: 17px;
  border-radius: 50%;
  background: #c8942b;
  color: #0f2537;
  font-size: 0.70rem;
  font-weight: 900;
  display: inline-flex;
  align-items: center;
  justify-content: center;
}
.jet-news-nav-thumb {
  width: 74px;
  height: 62px;
  object-fit: cover;
  border-radius: 3px;
  background: #e2e8f0;
  display: block;
}
.jet-news-nav-meta {
  display: flex;
  flex-direction: column;
  gap: 3px;
  min-width: 0;
}
.jet-news-nav-tag {
  font-size: 0.64rem;
  font-weight: 800;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: var(--jet-gold-deep);
}
.jet-news-nav-item.active .jet-news-nav-tag { color: #f3be4c; }
.jet-news-nav-title {
  font-family: var(--jet-serif);
  font-size: 0.85rem;
  font-weight: 700;
  line-height: 1.24;
  color: var(--jet-navy);
  display: -webkit-box;
  -webkit-line-clamp: 2;
  -webkit-box-orient: vertical;
  overflow: hidden;
}
.jet-news-nav-item.active .jet-news-nav-title { color: #ffffff; }
.jet-news-nav-date { font-size: 0.68rem; color: #64748b; }
.jet-news-nav-item.active .jet-news-nav-date { color: #cbd5e1; }
.jet-feed-stage { min-width: 0; animation: jetMagFade 0.22s ease-out; }
.jet-feed-empty-state {
  background: #ffffff;
  border: 1px solid var(--jet-rule);
  border-radius: 6px;
  padding: 40px 24px;
  text-align: center;
  color: #64748b;
}
@keyframes jetMagFade {
  from { opacity: 0; transform: translateY(5px); }
  to { opacity: 1; transform: translateY(0); }
}

', css_feed_shared, '

@media (max-width: 1020px) {
  .jet-feed-workspace { grid-template-columns: 1fr !important; }
  .jet-news-rail { position: static; max-height: none; }
  .jet-news-nav-list { max-height: 290px; }
}
</style>

', gerar_topbar_html("feed"), '

<section class="jet-feed-head">
  <div>
    <small>Jornal Econômico do Tocantins &nbsp;·&nbsp; Caderno Editorial em Formato Revista Digital</small>
    <h1>Feed Analítico JET</h1>
  </div>
  <div class="jet-feed-head-right">
    <button type="button" class="jet-feed-pager-btn" id="btn-feed-prev">← Anterior</button>
    <button type="button" class="jet-feed-pager-btn" id="btn-feed-next">Próxima →</button>
    <a href="boletins.html" class="jet-mag-cta" style="background:#c8942b;color:#0f2537 !important;">Ver Boletins PDF 16:9 →</a>
  </div>
</section>

<div class="jet-feed-workspace">
  <div class="jet-news-rail" role="navigation" aria-label="Lista de notícias do Feed">
    <div>
      <h2 class="jet-rail-title">Outras Notícias do Feed</h2>
      <span style="font-size:0.74rem;color:#64748b;">Filtre por tema ou clique para alternar a matéria</span>
    </div>
    <input type="search" id="feed-busca-input" class="jet-rail-search" placeholder="Buscar por título, autor ou assunto..." aria-label="Buscar notícias do Feed" />
    <select id="feed-tema-select" class="jet-rail-tema-select" aria-label="Filtrar por Tema">
      <option value="ALL">Todos os temas</option>
    </select>
    <div class="jet-topic-pills" id="feed-topic-pills"></div>
    <div class="jet-news-nav-list" id="feed-nav-list"></div>
  </div>

  <div class="jet-feed-stage" id="feed-stage"></div>
</div>

<script id="jet-feed-fallback-json" type="application/json">
', pub_json_raw, '
</script>
<script>
', js_feed_renderer, '
</script>
<script>
(function() {
  const R = window.JETFeedRenderer;
  const navListEl = document.getElementById("feed-nav-list");
  const pillsEl = document.getElementById("feed-topic-pills");
  const temaSelEl = document.getElementById("feed-tema-select");
  const searchEl = document.getElementById("feed-busca-input");
  const stageEl = document.getElementById("feed-stage");

  let allPosts = [];
  let filteredPosts = [];
  let activeTopic = "ALL";
  let activePostId = null;

  function parseFallback() {
    try {
      const txt = (document.getElementById("jet-feed-fallback-json") || {}).textContent || "[]";
      return JSON.parse(txt);
    } catch (_) { return []; }
  }

  function ehRecente7d(iso) {
    if (!iso) return false;
    const d = new Date(iso + "T12:00:00");
    if (isNaN(d.getTime())) return false;
    const diff = (Date.now() - d.getTime()) / (1000 * 3600 * 24);
    return diff >= -1.5 && diff <= 7.5;
  }

  function ativarPost(postId, updateHash) {
    const post = allPosts.find(p => p.id === postId) || filteredPosts[0] || allPosts[0];
    if (!post) {
      stageEl.innerHTML = \'<div class="jet-feed-empty-state">Nenhuma matéria encontrada para os filtros selecionados.</div>\';
      return;
    }
    activePostId = post.id;
    Array.from(navListEl.querySelectorAll(".jet-news-nav-item")).forEach(btn => {
      btn.classList.toggle("active", btn.getAttribute("data-post-id") === post.id);
    });
    R.renderPost(stageEl, post, { imgPrefix: "" });
    if (updateHash) {
      try { history.replaceState(null, "", "#artigo-" + post.id); } catch (_) {}
    }
    if (window.innerWidth <= 1020 && updateHash) {
      stageEl.scrollIntoView({ behavior: "smooth", block: "start" });
    }
  }

  function renderSidebarItems() {
    const q = (searchEl && searchEl.value || "").trim().toLowerCase();
    filteredPosts = allPosts.filter(p => {
      const okTopic = activeTopic === "ALL" || p.tema === activeTopic;
      const haystack = [p.titulo, p.subtitulo, p.tema, p.autor, (p.tags || []).join(" ")].join(" ").toLowerCase();
      const okText = !q || haystack.includes(q);
      return okTopic && okText;
    });

    if (!filteredPosts.length) {
      navListEl.innerHTML = \'<div style="padding:14px;font-size:0.8rem;color:#64748b;text-align:center;">Nenhuma publicação neste filtro.</div>\';
      return;
    }

    navListEl.innerHTML = filteredPosts.map(p => {
      const cls = p.id === activePostId ? "jet-news-nav-item active" : "jet-news-nav-item";
      const thumb = p.capa_url ? R.resolveImgUrl(p.capa_url, "") : "feed/imagens/soja_colheita_to.jpg";
      const dot = ehRecente7d(p.data_iso) ? \'<span class="jet-news-new-dot" title="Publicado nos últimos 7 dias">!</span>\' : "";
      const dt = p.data_extenso || R.formatDatePt(p.data_iso) || p.data_iso;
      return `
        <button type="button" class="${cls}" data-post-id="${R.escHtml(p.id)}">
          ${dot}
          <img src="${R.escHtml(thumb)}" alt="${R.escHtml(p.titulo)}" class="jet-news-nav-thumb" />
          <div class="jet-news-nav-meta">
            <span class="jet-news-nav-tag">${R.escHtml(p.tema || "Geral")}</span>
            <strong class="jet-news-nav-title">${R.escHtml(p.titulo)}</strong>
            <span class="jet-news-nav-date">${R.escHtml(dt)} &nbsp;·&nbsp; Layout ${R.escHtml(p.layout_base || "01")}</span>
          </div>
        </button>`;
    }).join("");

    Array.from(navListEl.querySelectorAll(".jet-news-nav-item")).forEach(btn => {
      btn.addEventListener("click", () => ativarPost(btn.getAttribute("data-post-id"), true));
    });
  }

  function renderThemeFilters() {
    const temasPresentes = R.THEMES.filter(t => allPosts.some(p => p.tema === t));
    const temasExtras = Array.from(new Set(allPosts.map(p => p.tema).filter(Boolean)))
      .filter(t => !R.THEMES.includes(t));
    const lista = [...temasPresentes, ...temasExtras];

    temaSelEl.innerHTML = \'<option value="ALL">Todos os temas (\' + allPosts.length + \')</option>\' +
      R.THEMES.map(t => {
        const cnt = allPosts.filter(p => p.tema === t).length;
        return `<option value="${R.escHtml(t)}">${R.escHtml(t)} (${cnt})</option>`;
      }).join("");
    temaSelEl.value = activeTopic;

    pillsEl.innerHTML = `<button type="button" class="jet-topic-pill ${activeTopic === "ALL" ? "active" : ""}" data-topic="ALL">Todas</button>` +
      lista.map(t => `<button type="button" class="jet-topic-pill ${activeTopic === t ? "active" : ""}" data-topic="${R.escHtml(t)}">${R.escHtml(t)}</button>`).join("");

    Array.from(pillsEl.querySelectorAll(".jet-topic-pill")).forEach(pill => {
      pill.addEventListener("click", () => {
        activeTopic = pill.getAttribute("data-topic") || "ALL";
        renderThemeFilters();
        renderSidebarItems();
        if (filteredPosts.length && !filteredPosts.some(p => p.id === activePostId)) {
          ativarPost(filteredPosts[0].id, true);
        }
      });
    });
  }

  temaSelEl.addEventListener("change", () => {
    activeTopic = temaSelEl.value || "ALL";
    renderThemeFilters();
    renderSidebarItems();
    if (filteredPosts.length && !filteredPosts.some(p => p.id === activePostId)) {
      ativarPost(filteredPosts[0].id, true);
    }
  });
  if (searchEl) searchEl.addEventListener("input", renderSidebarItems);

  function navegarOffset(delta) {
    if (!filteredPosts.length) return;
    const idx = Math.max(0, filteredPosts.findIndex(p => p.id === activePostId));
    const prox = (idx + delta + filteredPosts.length) % filteredPosts.length;
    ativarPost(filteredPosts[prox].id, true);
  }
  const prevBtn = document.getElementById("btn-feed-prev");
  const nextBtn = document.getElementById("btn-feed-next");
  if (prevBtn) prevBtn.addEventListener("click", () => navegarOffset(-1));
  if (nextBtn) nextBtn.addEventListener("click", () => navegarOffset(1));

  function bootstrap(postsList) {
    allPosts = (Array.isArray(postsList) ? postsList : [])
      .filter(p => !p.status || p.status === "published")
      .sort((a, b) => String(b.data_iso || "").localeCompare(String(a.data_iso || "")));
    const hash = (window.location.hash || "").replace(/^#artigo-/, "");
    const initialPost = (hash && allPosts.find(p => p.id === hash)) || allPosts[0];
    activePostId = initialPost ? initialPost.id : null;
    renderThemeFilters();
    renderSidebarItems();
    if (activePostId) ativarPost(activePostId, false);
  }

  // Inicia rápido com fallback embutido e busca imediatamente a versão ao vivo de feed/publicacoes.json
  bootstrap(parseFallback());
  fetch("feed/publicacoes.json?v=" + Date.now(), { cache: "no-store" })
    .then(r => r.ok ? r.json() : null)
    .then(liveData => {
      if (Array.isArray(liveData)) bootstrap(liveData);
    })
    .catch(() => {});
})();
</script>
```
')
writeLines(news_qmd, "news.qmd", useBytes = TRUE)
cat("[OK] news.qmd (Feed dinâmico conectado a publicacoes.json + 9 temas + 11 layouts) gerado!\n")

# ------------------------------------------------------------------------------
# 7. GERA boletins.qmd (ABA DEDICADA AOS BOLETINS FLASH, ZOOM E FORECAST)
# ------------------------------------------------------------------------------
cat_bol <- tryCatch(jsonlite::fromJSON("dados/catalogo_boletins_jet.json", simplifyDataFrame = FALSE), error = function(e) list())
cards_bol_html <- paste0(sapply(cat_bol, function(b) {
  tags_html <- paste0(sapply(b$pesquisas, function(tg) sprintf('<span class="jet-boletim-tag">%s</span>', esc_html(tg))), collapse = "")
  dest_html <- paste0(sapply(b$destaques, function(ds) sprintf('<li>%s</li>', fmt_rich_txt(ds))), collapse = "")
  sprintf('
    <article class="jet-boletim-card" data-tipo="%s">
      <div>
        <div class="jet-boletim-toprow">
          <span class="jet-boletim-badge">BOLETIM %s</span>
          <span class="jet-boletim-meta">%s Páginas • 16:9 • %s</span>
        </div>
        <h3>%s</h3>
        <p class="jet-boletim-sub">%s</p>
        <div class="jet-boletim-tags">%s</div>
        <div class="jet-boletim-highlights">
          <strong>Mensagens Principais da Edição</strong>
          <ul>%s</ul>
        </div>
      </div>
      <div class="jet-boletim-actions">
        <span class="jet-boletim-size">PDF Widescreen 16:9 • %s</span>
        <div class="jet-btn-group">
          <a href="%s" target="_blank" class="jet-btn-pdf outline">Ler PDF ↗</a>
          <a href="%s" download class="jet-btn-pdf solid">Baixar ↓</a>
        </div>
      </div>
    </article>',
    esc_html(b$tipo), esc_html(b$tipo), esc_html(b$paginas), esc_html(b$edicao),
    esc_html(b$titulo), esc_html(b$subtitulo), tags_html, dest_html,
    esc_html(b$tamanho), esc_html(b$url_pdf), esc_html(b$url_pdf))
}), collapse = "\n")

boletins_qmd <- paste0('---
title: "Boletins | Jornal Econômico do Tocantins"
lang: pt-BR
format:
  html:
    theme: cosmo
    page-layout: full
    toc: false
    smooth-scroll: true
    embed-resources: true
execute:
  echo: false
  warning: false
  message: false
---

```{=html}
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=Newsreader:ital,opsz,wght@0,6..72,500;0,6..72,700;0,6..72,800;1,6..72,400;1,6..72,600&family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap" rel="stylesheet">

<style>
', CSS_TOPBAR_COMUM, '
#quarto-content,
#quarto-content.page-columns,
#quarto-content.page-columns.page-full,
main.content,
main#quarto-document-content.content {
  display: block !important;
  grid-template-columns: none !important;
  max-width: 1460px !important;
  width: 94vw !important;
  margin: 0 auto !important;
  padding: 0 16px 60px 16px !important;
  box-sizing: border-box !important;
}
.jet-bol-masthead {
  padding: 24px 0 18px 0;
  margin-bottom: 24px;
  border-bottom: 2px solid var(--jet-navy);
}
.jet-bol-masthead-top {
  display: flex;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 10px;
  font-size: 0.72rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.1em;
  color: #64748b;
  padding-bottom: 10px;
  margin-bottom: 12px;
  border-bottom: 1px solid var(--jet-rule-soft);
}
.jet-bol-masthead h1 {
  font-family: var(--jet-serif);
  font-size: clamp(1.9rem, 3vw, 2.45rem);
  font-weight: 800;
  color: var(--jet-navy);
  margin: 0 0 6px 0;
}
.jet-bol-masthead p {
  margin: 0;
  font-size: 0.96rem;
  color: var(--jet-muted);
  max-width: 880px;
  line-height: 1.55;
}
.jet-sec-header {
  display: flex;
  align-items: flex-end;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 14px;
  margin-bottom: 18px;
}
.jet-sec-header small {
  display: block;
  font-size: 0.70rem;
  font-weight: 800;
  letter-spacing: 0.11em;
  text-transform: uppercase;
  color: var(--jet-gold-deep);
  margin-bottom: 3px;
}
.jet-sec-header h2 {
  font-family: var(--jet-serif);
  font-size: 1.52rem;
  font-weight: 800;
  color: var(--jet-navy);
  margin: 0;
}
.jet-filter-pills { display: inline-flex; gap: 6px; flex-wrap: wrap; }
.jet-filter-btn {
  border: 1px solid var(--jet-rule);
  background: #ffffff;
  color: var(--jet-navy);
  font-size: 0.76rem;
  font-weight: 700;
  padding: 6px 13px;
  border-radius: 20px;
  cursor: pointer;
}
.jet-filter-btn.active {
  background: var(--jet-navy);
  color: #ffffff;
  border-color: var(--jet-navy);
  box-shadow: inset 0 -2px 0 var(--jet-gold);
}
.jet-boletins-grid {
  display: grid;
  grid-template-columns: repeat(3, minmax(0, 1fr));
  gap: 20px;
  margin-bottom: 30px;
}
.jet-boletim-card {
  background: var(--jet-surface);
  border: 1px solid var(--jet-rule);
  border-top: 4px solid var(--jet-navy);
  border-radius: 6px;
  padding: 22px;
  display: flex;
  flex-direction: column;
  justify-content: space-between;
  box-shadow: 0 4px 14px rgba(15, 37, 55, 0.04);
}
.jet-boletim-card[data-tipo="FLASH"] { border-top-color: #0b3948; }
.jet-boletim-card[data-tipo="ZOOM"] { border-top-color: #0f2537; }
.jet-boletim-card[data-tipo="FORECAST"] { border-top-color: #c8942b; }
.jet-boletim-toprow { display: flex; justify-content: space-between; align-items: center; gap: 8px; margin-bottom: 11px; }
.jet-boletim-badge {
  padding: 3px 10px;
  border-radius: 4px;
  font-size: 0.72rem;
  font-weight: 800;
  letter-spacing: 0.07em;
  color: #ffffff;
  background: var(--jet-navy);
}
.jet-boletim-card[data-tipo="FLASH"] .jet-boletim-badge { background: #0b3948; }
.jet-boletim-card[data-tipo="FORECAST"] .jet-boletim-badge { background: #9a6c11; }
.jet-boletim-meta { font-size: 0.72rem; font-weight: 700; color: #64748b; }
.jet-boletim-card h3 { font-family: var(--jet-serif); font-size: 1.24rem; font-weight: 800; color: var(--jet-navy); margin: 0 0 8px 0; line-height: 1.22; }
.jet-boletim-sub { font-size: 0.85rem; color: var(--jet-muted); line-height: 1.5; margin: 0 0 12px 0; }
.jet-boletim-tags { display: flex; flex-wrap: wrap; gap: 5px; margin-bottom: 14px; }
.jet-boletim-tag { font-size: 0.68rem; font-weight: 700; color: var(--jet-navy); background: #f1f5f9; border: 1px solid #e2e8f0; padding: 2px 7px; border-radius: 3px; }
.jet-boletim-highlights { background: #f8fafc; border-left: 3px solid var(--jet-gold); padding: 10px 12px; margin-bottom: 16px; border-radius: 0 4px 4px 0; }
.jet-boletim-highlights strong { display: block; font-size: 0.68rem; text-transform: uppercase; letter-spacing: 0.08em; color: var(--jet-gold-deep); margin-bottom: 5px; }
.jet-boletim-highlights ul { margin: 0; padding-left: 15px; font-size: 0.78rem; color: #334155; line-height: 1.44; }
.jet-boletim-actions { display: flex; justify-content: space-between; align-items: center; gap: 8px; padding-top: 12px; border-top: 1px solid var(--jet-rule-soft); }
.jet-boletim-size { font-size: 0.72rem; color: #64748b; font-weight: 600; }
.jet-btn-group { display: inline-flex; gap: 6px; }
.jet-btn-pdf { padding: 7px 12px; border-radius: 4px; font-size: 0.76rem; font-weight: 700; text-decoration: none !important; }
.jet-btn-pdf.outline { background: #ffffff; color: var(--jet-navy) !important; border: 1px solid var(--jet-navy); }
.jet-btn-pdf.solid { background: var(--jet-navy); color: #ffffff !important; border: 1px solid var(--jet-navy); }
.jet-bol-info-grid { display: grid; grid-template-columns: 1.15fr 1fr; gap: 22px; }
.jet-side-box { background: #ffffff; border: 1px solid var(--jet-rule); border-top: 3px solid var(--jet-navy); border-radius: 6px; padding: 20px 24px; }
.jet-side-box h4 { font-family: var(--jet-serif); font-size: 1.15rem; font-weight: 800; color: var(--jet-navy); margin: 0 0 12px 0; padding-bottom: 8px; border-bottom: 1px solid var(--jet-rule-soft); }
.jet-author-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 16px; }
.jet-author-header { display: flex; align-items: center; gap: 11px; margin-bottom: 7px; }
.jet-author-photo-thumb { width: 52px; height: 52px; border-radius: 50%; object-fit: cover; border: 1.5px solid var(--jet-gold); flex-shrink: 0; }
.jet-author-name { font-family: var(--jet-serif); font-size: 0.98rem; font-weight: 800; color: var(--jet-navy); margin: 0; }
.jet-author-role { font-size: 0.68rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.08em; color: var(--jet-gold-deep); }
.jet-author-bio { font-size: 0.80rem; color: var(--jet-muted); line-height: 1.5; margin: 0; }
@media (max-width: 1024px) { .jet-boletins-grid, .jet-bol-info-grid, .jet-author-grid { grid-template-columns: 1fr; } }
</style>

', gerar_topbar_html("boletins"), '

<section class="jet-bol-masthead">
  <div class="jet-bol-masthead-top">
    <span>PALMAS — TOCANTINS &nbsp;·&nbsp; SÉRIES OFICIAIS DE RELATÓRIOS 16:9</span>
    <span>PADRÃO PEZCO ECONOMICS DE INTELIGÊNCIA SETORIAL</span>
  </div>
  <div>
    <h1>Boletins Executivos JET</h1>
    <p>Relatórios técnicos em formato widescreen 16:9 elaborados pela equipe de economistas do <strong>Jornal Econômico do Tocantins (JET)</strong>: conjuntura tempestiva (<strong>FLASH</strong>), radiografia estrutural dos 139 municípios (<strong>ZOOM</strong>) e projeções estatísticas multi-cenários (<strong>FORECAST</strong>).</p>
  </div>
</section>

<section id="estante-boletins">
  <div class="jet-sec-header">
    <div>
      <small>Downloads Diretos em PDF Widescreen 16:9</small>
      <h2>Estante Oficial: FLASH, ZOOM &amp; FORECAST</h2>
    </div>
    <div class="jet-filter-pills" role="tablist" aria-label="Filtrar Boletins">
      <button type="button" class="jet-filter-btn active" data-filter="ALL">Todos (3)</button>
      <button type="button" class="jet-filter-btn" data-filter="FLASH">FLASH • Conjuntura</button>
      <button type="button" class="jet-filter-btn" data-filter="ZOOM">ZOOM • Estrutura</button>
      <button type="button" class="jet-filter-btn" data-filter="FORECAST">FORECAST • Projeções</button>
    </div>
  </div>
  <div class="jet-boletins-grid">', cards_bol_html, '</div>
</section>

<div class="jet-bol-info-grid">
  <section class="jet-side-box">
    <h4>Arquitetura das Três Séries de Boletins</h4>
    <ul style="margin:0;padding-left:18px;font-size:0.86rem;color:#334155;line-height:1.6;">
      <li style="margin-bottom:8px;"><strong>FLASH (até 10 pág.):</strong> Conjuntura de curto prazo para pesquisas mensais e trimestrais (<em>CONAB, LSPA, ABATE, PTL, POG e Comex Stat</em>).</li>
      <li style="margin-bottom:8px;"><strong>ZOOM (20+ pág.):</strong> Radiografia anual e municipal completa (<em>PAM, PPM, PEVS, Comex Anual, RAIS/CAGED e CNPJ Rural</em>).</li>
      <li><strong>FORECAST (15+ pág.):</strong> Modelagem estatística e cenários econométricos (<em>Realizado, Referência, Otimista e Pessimista</em>) até 2030.</li>
    </ul>
  </section>

  <section class="jet-side-box">
    <h4>Corpo Técnico Responsável</h4>
    <div class="jet-author-grid">
      <div>
        <div class="jet-author-header">
          <img src="assets/autores/tarcisio_iago.jpg" alt="Tarcisio Iago" class="jet-author-photo-thumb" style="object-position:72% 16%;" />
          <div><h5 class="jet-author-name">Tarcisio Iago</h5><span class="jet-author-role">Economista</span></div>
        </div>
        <p class="jet-author-bio">Análise conjuntural regional, comércio exterior, mercado de trabalho formal e demografia empresarial.</p>
      </div>
      <div>
        <div class="jet-author-header">
          <img src="assets/autores/lorenzo_costa.jpg" alt="Lorenzo Costa" class="jet-author-photo-thumb" style="object-position:28% 16%;" />
          <div><h5 class="jet-author-name">Lorenzo Costa</h5><span class="jet-author-role">Graduado em Economia</span></div>
        </div>
        <p class="jet-author-bio">Inteligência de dados agropecuários, séries temporais e modelagem econométrica de cenários.</p>
      </div>
    </div>
  </section>
</div>

<script>
(function() {
  const btns = document.querySelectorAll(".jet-filter-btn");
  const cards = document.querySelectorAll(".jet-boletim-card");
  btns.forEach(btn => {
    btn.addEventListener("click", function() {
      const f = this.getAttribute("data-filter") || "ALL";
      btns.forEach(b => b.classList.remove("active"));
      this.classList.add("active");
      cards.forEach(c => {
        const tp = c.getAttribute("data-tipo");
        c.style.display = (f === "ALL" || tp === f) ? "flex" : "none";
      });
    });
  });
})();
</script>
```
')
writeLines(boletins_qmd, "boletins.qmd", useBytes = TRUE)
cat("[OK] boletins.qmd (Aba Boletins dedicada) gerado!\n")
