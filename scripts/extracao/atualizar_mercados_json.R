# ==============================================================================
# LASTRO NORTE — FINANÇAS NACIONAIS (PAINEL TOCANTINS)
# Script: scripts/extracao/atualizar_mercados_json.R
# Objetivo:
#   Coletar cotações reais, indicadores de juros e inflação, câmbios (Dólar,
#   Euro e Yuan Chinês), Ibovespa e as ações brasileiras mais comercializadas
#   na B3 no dia/momento para alimentar a aba "Finanças Nacionais" do Painel
#   Tocantins em 'dados/mercados_tempo_real.json'.
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) {
    setwd(cand_dir)
    break
  }
}

suppressPackageStartupMessages({
  library(jsonlite)
  library(curl)
})

dir.create("dados", recursive = TRUE, showWarnings = FALSE)

fetch_json_safe <- function(url, timeout_sec = 12) {
  tryCatch({
    h <- curl::new_handle(
      followlocation = TRUE,
      timeout = timeout_sec,
      ssl_verifypeer = FALSE,
      useragent = "Mozilla/5.0 (compatible; LN-FinancasNacionais/2.0)"
    )
    res <- curl::curl_fetch_memory(url, handle = h)
    if (res$status_code >= 200 && res$status_code < 300) {
      txt <- rawToChar(res$content)
      Encoding(txt) <- "UTF-8"
      jsonlite::fromJSON(txt, simplifyVector = FALSE)
    } else {
      NULL
    }
  }, error = function(e) NULL)
}

num_safe <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  v <- suppressWarnings(as.numeric(x[[1]]))
  if (length(v) == 0) NA_real_ else v
}

extrair_yahoo_chart <- function(symbol, range_str = "3mo") {
  sym_enc <- utils::URLencode(symbol, reserved = TRUE)
  url <- sprintf("https://query1.finance.yahoo.com/v8/finance/chart/%s?interval=1d&range=%s", sym_enc, range_str)
  j <- fetch_json_safe(url, timeout_sec = 12)
  if (is.null(j) || is.null(j$chart$result) || length(j$chart$result) == 0) return(NULL)

  res <- j$chart$result[[1]]
  meta <- res$meta
  ts_list <- unlist(res$timestamp)
  closes_raw <- res$indicators$quote[[1]]$close
  vols_raw   <- res$indicators$quote[[1]]$volume

  dates_iso <- character(0)
  vals <- numeric(0)
  if (!is.null(ts_list) && !is.null(closes_raw)) {
    n <- min(length(ts_list), length(closes_raw))
    for (i in seq_len(n)) {
      v <- num_safe(closes_raw[[i]])
      t_val <- num_safe(ts_list[[i]])
      if (!is.na(v) && is.finite(v) && !is.na(t_val)) {
        d_str <- format(as.POSIXct(t_val, origin = "1970-01-01", tz = "America/Sao_Paulo"), "%Y-%m-%d")
        dates_iso <- c(dates_iso, d_str)
        vals <- c(vals, v)
      }
    }
  }

  if (length(dates_iso) > 0) {
    keep <- !duplicated(dates_iso, fromLast = TRUE)
    dates_iso <- dates_iso[keep]
    vals <- vals[keep]
  }

  price <- num_safe(meta$regularMarketPrice)
  if (is.na(price) && length(vals) > 0) price <- tail(vals, 1)

  prev <- num_safe(meta$previousClose)
  if (is.na(prev) || !is.finite(prev)) {
    prev <- if (length(vals) >= 2) vals[length(vals) - 1] else num_safe(meta$chartPreviousClose)
  }

  vol <- num_safe(meta$regularMarketVolume)
  if ((is.na(vol) || vol <= 0) && !is.null(vols_raw) && length(vols_raw) > 0) {
    vv <- unlist(lapply(vols_raw, num_safe))
    vv <- vv[!is.na(vv) & vv > 0]
    if (length(vv) > 0) vol <- tail(vv, 1)
  }
  if (is.na(vol)) vol <- 0

  pct <- if (!is.na(price) && !is.na(prev) && prev > 0) ((price - prev) / prev) * 100 else 0
  high <- num_safe(meta$regularMarketDayHigh); if (is.na(high)) high <- price
  low  <- num_safe(meta$regularMarketDayLow);  if (is.na(low))  low  <- price

  list(
    symbol = symbol,
    price  = price,
    prev   = prev,
    pct    = round(pct, 2),
    high   = high,
    low    = low,
    volume = vol,
    dates  = dates_iso,
    values = vals
  )
}

cat("[FINANÇAS NACIONAIS] Coletando Juros, Inflação, Câmbios (USD, EUR, CNY), Ibovespa e Ações B3...\n")

# 1. Câmbios (Dólar, Euro e Yuan Chinês - AwesomeAPI + Fallback Yahoo)
aw_last <- fetch_json_safe("https://economia.awesomeapi.com.br/last/USD-BRL,EUR-BRL,CNY-BRL")

parse_aw_quote <- function(obj, fallback_yahoo = NULL) {
  if (!is.null(obj) && !is.null(obj$bid)) {
    list(
      bid  = as.numeric(obj$bid),
      high = as.numeric(obj$high),
      low  = as.numeric(obj$low),
      pct  = as.numeric(obj$pctChange)
    )
  } else if (!is.null(fallback_yahoo) && !is.na(fallback_yahoo$price)) {
    list(
      bid  = fallback_yahoo$price,
      high = fallback_yahoo$high,
      low  = fallback_yahoo$low,
      pct  = fallback_yahoo$pct
    )
  } else {
    NULL
  }
}

yh_usd  <- extrair_yahoo_chart("BRL=X", "3mo")
yh_eur  <- extrair_yahoo_chart("EURBRL=X", "3mo")
yh_cny  <- extrair_yahoo_chart("CNYBRL=X", "3mo")
yh_ibov <- extrair_yahoo_chart("^BVSP", "3mo")

q_usd <- parse_aw_quote(aw_last$USDBRL, yh_usd)
q_eur <- parse_aw_quote(aw_last$EURBRL, yh_eur)
q_cny <- parse_aw_quote(aw_last$CNYBRL, yh_cny)

# 2. Séries Históricas 90 dias (USD, EUR, CNY, IBOV)
normalizar_aw_hist <- function(lst) {
  if (is.null(lst) || length(lst) == 0) return(list(dates = character(0), values = numeric(0)))
  ts <- vapply(lst, function(x) suppressWarnings(as.numeric(x$timestamp)), numeric(1))
  vs <- vapply(lst, function(x) suppressWarnings(as.numeric(x$bid)), numeric(1))
  ord <- order(ts); ts <- ts[ord]; vs <- vs[ord]
  ds <- format(as.POSIXct(ts, origin = "1970-01-01", tz = "America/Sao_Paulo"), "%Y-%m-%d")
  ok <- !is.na(vs) & is.finite(vs) & !is.na(ds)
  ds <- ds[ok]; vs <- vs[ok]
  keep <- !duplicated(ds, fromLast = TRUE)
  list(dates = ds[keep], values = round(vs[keep], 4))
}

hist_usd <- normalizar_aw_hist(fetch_json_safe("https://economia.awesomeapi.com.br/json/daily/USD-BRL/90"))
if (length(hist_usd$dates) < 5 && !is.null(yh_usd)) hist_usd <- list(dates = yh_usd$dates, values = round(yh_usd$values, 4))

hist_eur <- normalizar_aw_hist(fetch_json_safe("https://economia.awesomeapi.com.br/json/daily/EUR-BRL/90"))
if (length(hist_eur$dates) < 5 && !is.null(yh_eur)) hist_eur <- list(dates = yh_eur$dates, values = round(yh_eur$values, 4))

hist_cny <- normalizar_aw_hist(fetch_json_safe("https://economia.awesomeapi.com.br/json/daily/CNY-BRL/90"))
if (length(hist_cny$dates) < 5 && !is.null(yh_cny)) hist_cny <- list(dates = yh_cny$dates, values = round(yh_cny$values, 4))

hist_ibov <- if (!is.null(yh_ibov) && length(yh_ibov$dates) > 0) {
  list(dates = yh_ibov$dates, values = round(yh_ibov$values, 2))
} else list(dates = character(0), values = numeric(0))

# 3. Juros e Inflação — Banco Central do Brasil (SGS)
ler_bcb_ult <- function(cod_sgs, sufixo = "%") {
  j <- fetch_json_safe(sprintf("https://api.bcb.gov.br/dados/serie/bcdata.sgs.%d/dados/ultimos/1?formato=json", cod_sgs))
  if (!is.null(j) && length(j) >= 1 && !is.null(j[[1]]$valor)) {
    v <- suppressWarnings(as.numeric(j[[1]]$valor))
    if (!is.na(v)) return(list(valor_num = v, texto = paste0(format(round(v, 2), decimal.mark = ",", nsmall = 2), sufixo), data = as.character(j[[1]]$data)))
  }
  NULL
}

bcb_selic_meta <- ler_bcb_ult(432, "% a.a.")
bcb_cdi_anual  <- ler_bcb_ult(4389, "% a.a.")
bcb_ipca_12m   <- ler_bcb_ult(13522, "%")
bcb_ipca_mes   <- ler_bcb_ult(433, "% a.m.")
bcb_igpm_mes   <- ler_bcb_ult(189, "% a.m.")

# 4. Ações Brasileiras Mais Comercializadas na B3 (Blue Chips de Maior Giro Diário)
carteira_b3 <- list(
  list(tk = "PETR4", sym = "PETR4.SA", nome = "Petrobras PN",        setor = "Petróleo & Gás"),
  list(tk = "VALE3", sym = "VALE3.SA", nome = "Vale ON",             setor = "Mineração"),
  list(tk = "ITUB4", sym = "ITUB4.SA", nome = "Itaú Unibanco PN",    setor = "Bancos"),
  list(tk = "BBAS3", sym = "BBAS3.SA", nome = "Banco do Brasil ON",  setor = "Bancos / Crédito Rural"),
  list(tk = "BBDC4", sym = "BBDC4.SA", nome = "Bradesco PN",         setor = "Bancos"),
  list(tk = "B3SA3", sym = "B3SA3.SA", nome = "B3 S.A. ON",          setor = "Mercado de Capitais"),
  list(tk = "WEGE3", sym = "WEGE3.SA", nome = "WEG ON",              setor = "Bens Industriais"),
  list(tk = "PRIO3", sym = "PRIO3.SA", nome = "PRIO ON",             setor = "Petróleo & Gás"),
  list(tk = "ABEV3", sym = "ABEV3.SA", nome = "Ambev ON",            setor = "Bebidas & Consumo"),
  list(tk = "JBSS3", sym = "JBSS3.SA", nome = "JBS ON",              setor = "Proteína Animal"),
  list(tk = "SUZB3", sym = "SUZB3.SA", nome = "Suzano ON",           setor = "Celulose & Papel"),
  list(tk = "RENT3", sym = "RENT3.SA", nome = "Localiza ON",         setor = "Locação & Logística")
)

lista_acoes <- list()
for (item in carteira_b3) {
  q <- extrair_yahoo_chart(item$sym, "5d")
  if (!is.null(q) && !is.na(q$price) && q$price > 0) {
    vol_fin_mi <- round((q$price * q$volume) / 1e6, 2)
    lista_acoes[[length(lista_acoes) + 1]] <- list(
      ticker = item$tk,
      nome = item$nome,
      setor = item$setor,
      preco = round(q$price, 2),
      pct = q$pct,
      high = round(q$high, 2),
      low = round(q$low, 2),
      volume_acoes = round(q$volume, 0),
      volume_fin_mi_brl = vol_fin_mi
    )
  }
}

if (length(lista_acoes) > 0) {
  vols <- vapply(lista_acoes, function(x) x$volume_fin_mi_brl, numeric(1))
  lista_acoes <- lista_acoes[order(-vols)]
}

prev_snap <- if (file.exists("dados/mercados_tempo_real.json")) {
  tryCatch(jsonlite::read_json("dados/mercados_tempo_real.json", simplifyVector = FALSE), error = function(e) NULL)
} else NULL

fallback_or <- function(val, path) {
  if (!is.null(val)) return(val)
  if (!is.null(prev_snap)) {
    cur <- prev_snap
    for (p in path) {
      if (is.list(cur) && !is.null(cur[[p]])) cur <- cur[[p]] else return(NULL)
    }
    return(cur)
  }
  NULL
}

saida <- list(
  atualizado_iso = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z", tz = "America/Sao_Paulo"),
  atualizado_brt = format(Sys.time(), "%d/%m/%Y %H:%M:%S", tz = "America/Sao_Paulo"),
  cotacoes = list(
    usd  = fallback_or(q_usd, c("cotacoes", "usd")),
    eur  = fallback_or(q_eur, c("cotacoes", "eur")),
    cny  = fallback_or(q_cny, c("cotacoes", "cny")),
    ibov = fallback_or(
      if (!is.null(yh_ibov)) list(pontos = round(yh_ibov$price, 2), variacao = yh_ibov$pct, high = round(yh_ibov$high, 2), low = round(yh_ibov$low, 2)) else NULL,
      c("cotacoes", "ibov")
    )
  ),
  macro = list(
    selic_meta  = if (!is.null(bcb_selic_meta)) bcb_selic_meta$texto else fallback_or(NULL, c("macro", "selic_meta")),
    cdi_anual   = if (!is.null(bcb_cdi_anual))  bcb_cdi_anual$texto  else fallback_or("13,65% a.a.", c("macro", "cdi_anual")),
    ipca_12m    = if (!is.null(bcb_ipca_12m))   bcb_ipca_12m$texto   else fallback_or(NULL, c("macro", "ipca_12m")),
    ipca_mensal = if (!is.null(bcb_ipca_mes))   bcb_ipca_mes$texto   else fallback_or("0,44% a.m.", c("macro", "ipca_mensal")),
    igpm_mensal = if (!is.null(bcb_igpm_mes))   bcb_igpm_mes$texto   else fallback_or("0,28% a.m.", c("macro", "igpm_mensal"))
  ),
  acoes_b3 = if (length(lista_acoes) > 0) lista_acoes else fallback_or(list(), c("acoes_b3")),
  series_90d = list(
    usd  = if (length(hist_usd$dates)  > 0) hist_usd  else fallback_or(NULL, c("series_90d", "usd")),
    eur  = if (length(hist_eur$dates)  > 0) hist_eur  else fallback_or(NULL, c("series_90d", "eur")),
    cny  = if (length(hist_cny$dates)  > 0) hist_cny  else fallback_or(NULL, c("series_90d", "cny")),
    ibov = if (length(hist_ibov$dates) > 0) hist_ibov else fallback_or(NULL, c("series_90d", "ibov"))
  )
)

jsonlite::write_json(saida, "dados/mercados_tempo_real.json", auto_unbox = TRUE, digits = 6, pretty = FALSE)
cat(sprintf("[OK] dados/mercados_tempo_real.json salvo! USD=%.4f | EUR=%.4f | CNY=%.4f | IBOV=%.0f | Ações B3=%d | Selic=%s\n",
            saida$cotacoes$usd$bid, saida$cotacoes$eur$bid, saida$cotacoes$cny$bid,
            saida$cotacoes$ibov$pontos, length(saida$acoes_b3),
            ifelse(is.null(saida$macro$selic_meta), "--", saida$macro$selic_meta)))
