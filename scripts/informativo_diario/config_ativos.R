# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — MOTOR DO INFORMATIVO DIÁRIO (CONFIG/FMT)
# Regras de negócio, catálogo de ativos, cálculo de variação entre edições e
# formatação enxuta para encaminhamento no WhatsApp e Instagram (sem links).
# ==============================================================================

fmt_br_num <- function(x, casas = 2) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !is.finite(as.numeric(x))) return("--")
  v <- round(as.numeric(x), casas)
  formatC(v, format = "f", digits = casas, big.mark = ".", decimal.mark = ",")
}

fmt_delta_pct <- function(delta) {
  if (is.null(delta) || length(delta) == 0 || is.na(delta) || !is.finite(as.numeric(delta))) {
    return("\u26aa 0,00%")
  }
  d <- round(as.numeric(delta), 2)
  if (abs(d) < 0.005) return("\u26aa 0,00%")
  if (d > 0) return(paste0("\U0001f7e2 +", fmt_br_num(d, 2), "%"))
  paste0("\U0001f534 ", fmt_br_num(d, 2), "%")
}

fmt_taxa_br <- function(v, com_sinal = FALSE, casas = 2) {
  if (is.null(v) || length(v) == 0 || is.na(v) || !is.finite(as.numeric(v))) return("--")
  num <- as.numeric(v)
  sinal <- if (com_sinal && num > 0) "+" else ""
  paste0(sinal, fmt_br_num(num, casas), "%")
}

fmt_mes_ref_bcb <- function(data_ddmmyyyy) {
  if (is.null(data_ddmmyyyy) || length(data_ddmmyyyy) == 0 || is.na(data_ddmmyyyy)) return("")
  s <- trimws(as.character(data_ddmmyyyy[[1]]))
  m <- regexec("^[0-9]{2}/([0-9]{2})/([0-9]{4})$", s)
  p <- regmatches(s, m)[[1]]
  if (length(p) < 3L) return("")
  mm <- suppressWarnings(as.integer(p[2L]))
  yy <- substr(p[3L], 3L, 4L)
  meses <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
  if (is.na(mm) || mm < 1L || mm > 12L) return("")
  paste0(meses[mm], "/", yy)
}

fmt_ref_parenteses <- function(ref) {
  if (is.null(ref) || length(ref) == 0 || is.na(ref) || !nzchar(trimws(as.character(ref)))) return("")
  paste0(" (", trimws(as.character(ref)), ")")
}

calcular_acumulado_12m <- function(valores_mensais) {
  v <- suppressWarnings(as.numeric(valores_mensais))
  v <- v[!is.na(v) & is.finite(v)]
  if (length(v) < 12) return(NA_real_)
  ult12 <- tail(v, 12)
  round((prod(1 + ult12 / 100) - 1) * 100, 2)
}

calcular_variacao_edicao <- function(valor_atual, chave_ativo, estado_anterior, fallback_pct = NA_real_) {
  cur <- suppressWarnings(as.numeric(valor_atual))
  if (length(cur) == 0 || is.na(cur) || !is.finite(cur)) return(NA_real_)
  prev <- NULL
  if (!is.null(estado_anterior) &&
      !is.null(estado_anterior$ultimas_cotacoes) &&
      !is.null(estado_anterior$ultimas_cotacoes[[chave_ativo]])) {
    prev <- suppressWarnings(as.numeric(estado_anterior$ultimas_cotacoes[[chave_ativo]]))
  }
  if (!is.null(prev) && length(prev) == 1 && !is.na(prev) && is.finite(prev) && prev > 0) {
    return(round(((cur - prev) / prev) * 100, 2))
  }
  fb <- suppressWarnings(as.numeric(fallback_pct))
  if (length(fb) == 1 && !is.na(fb) && is.finite(fb)) round(fb, 2) else 0.0
}

dia_semana_pt <- function(wday_num) {
  # POSIXlt$wday: 0=Domingo .. 6=Sabado
  nomes <- c(
    "Domingo", "Segunda-feira", "Ter\u00e7a-feira",
    "Quarta-feira", "Quinta-feira", "Sexta-feira", "S\u00e1bado"
  )
  nomes[wday_num + 1L]
}

eh_dia_util_semana <- function(ts_brt = NULL) {
  if (is.null(ts_brt)) ts_brt <- as.POSIXlt(Sys.time(), tz = "America/Sao_Paulo")
  lt <- as.POSIXlt(ts_brt, tz = "America/Sao_Paulo")
  # Regra acordada: pula apenas sábado (6) e domingo (0); feriados nacionais rodam normalmente
  !(lt$wday %in% c(0L, 6L))
}

detectar_turno <- function(ts_brt = NULL, override = NULL) {
  if (!is.null(override) && nzchar(override)) {
    ov <- tolower(trimws(override))
    if (ov %in% c("manha", "tarde")) return(ov)
  }
  if (is.null(ts_brt)) ts_brt <- as.POSIXlt(Sys.time(), tz = "America/Sao_Paulo")
  lt <- as.POSIXlt(ts_brt, tz = "America/Sao_Paulo")
  if (lt$hour < 14L) "manha" else "tarde"
}

chave_edicao_brt <- function(ts_brt, turno) {
  lt <- as.POSIXlt(ts_brt, tz = "America/Sao_Paulo")
  hora_tag <- if (turno == "manha") "10h" else "17h"
  paste0(format(lt, "%Y-%m-%d"), "_", hora_tag)
}

# Catálogo do Agronegócio (Agro ao Vivo + Arroz + Farelo + Óleo)
CATALOGO_AGRO <- list(
  list(key = "agro_soja",    sym = "ZS=F", emoji = "\U0001f331", label = "Soja (sc 60kg)",       fator = 60 / 27.2155,  casas = 2),
  list(key = "agro_milho",   sym = "ZC=F", emoji = "\U0001f33d", label = "Milho (sc 60kg)",      fator = 60 / 25.4012,  casas = 2),
  list(key = "agro_arroz",   sym = "ZR=F", emoji = "\U0001f35a", label = "Arroz Casca (sc 50kg)",fator = 50 / 45.359237,casas = 2),
  list(key = "agro_farelo",  sym = "ZM=F", emoji = "\U0001f95c", label = "Farelo de Soja (t)",   fator = 1 / 0.907185,  casas = 2),
  list(key = "agro_oleo",    sym = "ZL=F", emoji = "\U0001f9f4", label = "\u00d3leo de Soja (t)", fator = 1000 / 0.453592, casas = 2),
  list(key = "agro_boi",     sym = "LE=F", emoji = "\U0001f402", label = "Boi Gordo (@)",        fator = 15 / 0.453592, casas = 2),
  list(key = "agro_bezerro", sym = "GF=F", emoji = "\U0001f404", label = "Boi Magro/Repos. (@)", fator = 15 / 0.453592, casas = 2),
  list(key = "agro_suino",   sym = "HE=F", emoji = "\U0001f416", label = "Su\u00edno (@)",       fator = 15 / 0.453592, casas = 2),
  list(key = "agro_cafe",    sym = "KC=F", emoji = "\u2615",     label = "Caf\u00e9 (sc 60kg)",  fator = 60 / 0.453592, casas = 2),
  list(key = "agro_algodao", sym = "CT=F", emoji = "\u2601\ufe0f",label = "Algod\u00e3o (@)",    fator = 15 / 0.453592, casas = 2),
  list(key = "agro_acucar",  sym = "SB=F", emoji = "\U0001f36c", label = "A\u00e7\u00facar (sc 50kg)", fator = 50 / 0.453592, casas = 2),
  list(key = "agro_trigo",   sym = "ZW=F", emoji = "\U0001f33e", label = "Trigo (sc 60kg)",      fator = 60 / 27.2155,  casas = 2)
)

# Catálogo de Câmbio (Principais + América do Sul)
CATALOGO_MOEDAS_PRINCIPAIS <- list(
  list(key = "fx_usd",  aw = "USDBRL",  yh = "BRL=X",    emoji = "\U0001f1fa\U0001f1f8", label = "D\u00f3lar Comercial",   mult = 1,   casas = 2, campo = "bid"),
  list(key = "fx_usdt", aw = "USDBRLT", yh = NULL,       emoji = "\u2708\ufe0f",          label = "D\u00f3lar Turismo",     mult = 1,   casas = 2, campo = "ask"),
  list(key = "fx_eur",  aw = "EURBRL",  yh = "EURBRL=X", emoji = "\U0001f1ea\U0001f1fa", label = "Euro",                   mult = 1,   casas = 2, campo = "bid"),
  list(key = "fx_gbp",  aw = "GBPBRL",  yh = "GBPBRL=X", emoji = "\U0001f1ec\U0001f1e7", label = "Libra Esterlina",        mult = 1,   casas = 2, campo = "bid"),
  list(key = "fx_cny",  aw = "CNYBRL",  yh = "CNYBRL=X", emoji = "\U0001f1e8\U0001f1f3", label = "Yuan Chin\u00eas",       mult = 1,   casas = 2, campo = "bid"),
  list(key = "fx_jpy",  aw = "JPYBRL",  yh = "JPYBRL=X", emoji = "\U0001f1ef\U0001f1f5", label = "Iene (\u00a5100)",       mult = 100, casas = 2, campo = "bid")
)

CATALOGO_MOEDAS_LATAM <- list(
  list(key = "fx_ars", aw = "ARSBRL", yh = NULL, emoji = "\U0001f1e6\U0001f1f7", label = "Peso Argentino (1000)",   mult = 1000, casas = 2),
  list(key = "fx_pyg", aw = "PYGBRL", yh = NULL, emoji = "\U0001f1f5\U0001f1fe", label = "Guarani Paraguaio (1000)",mult = 1000, casas = 2),
  list(key = "fx_clp", aw = "CLPBRL", yh = NULL, emoji = "\U0001f1e8\U0001f1f1", label = "Peso Chileno (1000)",     mult = 1000, casas = 2),
  list(key = "fx_uyu", aw = "UYUBRL", yh = NULL, emoji = "\U0001f1fa\U0001f1fe", label = "Peso Uruguaio",           mult = 1,    casas = 3),
  list(key = "fx_cop", aw = "COPBRL", yh = NULL, emoji = "\U0001f1e8\U0001f1f4", label = "Peso Colombiano (1000)",  mult = 1000, casas = 2),
  list(key = "fx_pen", aw = "PENBRL", yh = NULL, emoji = "\U0001f1f5\U0001f1ea", label = "Sol Peruano",             mult = 1,    casas = 2),
  list(key = "fx_bob", aw = "BOBBRL", yh = NULL, emoji = "\U0001f1e7\U0001f1f4", label = "Boliviano",               mult = 1,    casas = 2)
)

CATALOGO_BOLSAS <- list(
  list(key = "idx_ibov", sym = "^BVSP", emoji = "\U0001f1e7\U0001f1f7", label = "Ibovespa",  casas = 0, sufixo = " pts"),
  list(key = "idx_sp500",sym = "^GSPC", emoji = "\U0001f1fa\U0001f1f8", label = "S&P 500",   casas = 0, sufixo = " pts"),
  list(key = "idx_nasd", sym = "^IXIC", emoji = "\U0001f4bb",           label = "Nasdaq",    casas = 0, sufixo = " pts")
)

CARTEIRA_B3 <- list(
  list(tk = "PETR4", sym = "PETR4.SA"),
  list(tk = "VALE3", sym = "VALE3.SA"),
  list(tk = "ITUB4", sym = "ITUB4.SA"),
  list(tk = "BBAS3", sym = "BBAS3.SA"),
  list(tk = "BBDC4", sym = "BBDC4.SA"),
  list(tk = "B3SA3", sym = "B3SA3.SA"),
  list(tk = "WEGE3", sym = "WEGE3.SA"),
  list(tk = "PRIO3", sym = "PRIO3.SA"),
  list(tk = "ABEV3", sym = "ABEV3.SA"),
  list(tk = "JBSS3", sym = "JBSS3.SA"),
  list(tk = "SUZB3", sym = "SUZB3.SA"),
  list(tk = "RENT3", sym = "RENT3.SA")
)

CATALOGO_ENERGIA_CRIPTO <- list(
  list(key = "com_brent", sym = "BZ=F",    emoji = "\U0001f6e2\ufe0f", label = "Petr\u00f3leo Brent", prefixo = "US$ ", casas = 2),
  list(key = "com_wti",   sym = "CL=F",    emoji = "\u26fd",           label = "Petr\u00f3leo WTI",   prefixo = "US$ ", casas = 2),
  list(key = "com_ouro",  sym = "GC=F",    emoji = "\U0001f947",       label = "Ouro (oz)",          prefixo = "US$ ", casas = 0),
  list(key = "crp_btc",   sym = "BTC-USD", emoji = "\u20bf",           label = "Bitcoin",            prefixo = "US$ ", casas = 0),
  list(key = "crp_eth",   sym = "ETH-USD", emoji = "\U0001f48e",       label = "Ethereum",           prefixo = "US$ ", casas = 0),
  list(key = "crp_sol",   sym = "SOL-USD", emoji = "\u26a1",           label = "Solana",             prefixo = "US$ ", casas = 2)
)

renderizar_linha_cotacao <- function(emoji, label, valor_fmt, delta) {
  sprintf("%s %s: *%s* (%s)", emoji, label, valor_fmt, fmt_delta_pct(delta))
}

formatar_mensagem_informativo <- function(dados, estado_anterior, numero_edicao, ts_brt, turno) {
  lt <- as.POSIXlt(ts_brt, tz = "America/Sao_Paulo")
  data_str <- format(lt, "%d/%m/%Y")
  dia_sem  <- dia_semana_pt(lt$wday)
  saudacao <- if (turno == "manha") "\u2600\ufe0f *Bom dia!*" else "\U0001f306 *Boa tarde!*"
  ref_txt  <- if (turno == "manha") "edi\u00e7\u00e3o das 17h anteriores" else "edi\u00e7\u00e3o das 10h de hoje"
  hora_lbl <- if (turno == "manha") "10h00" else "17h00"
  num_fmt  <- sprintf("%03d", as.integer(numero_edicao))

  linhas <- c(
    sprintf("\U0001f4c5 *%s \u2014 %s*", data_str, dia_sem),
    saudacao,
    "",
    sprintf("\U0001f5de\ufe0f *INFORMATIVO DI\u00c1RIO N\u00ba %s*", num_fmt),
    "*INVESTIMENTOS \u2022 ECONOMIA e AGRONEG\u00d3CIO*",
    "\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501",
    "",
    "\U0001f33e *AGRONEG\u00d3CIO (Mercado Futuro)*"
  )

  # 1. Agronegócio (Primeiro bloco!)
  for (item in CATALOGO_AGRO) {
    q <- dados$ativos[[item$key]]
    if (!is.null(q) && !is.na(q$valor)) {
      delta <- calcular_variacao_edicao(q$valor, item$key, estado_anterior, q$fallback_pct)
      linhas <- c(linhas, renderizar_linha_cotacao(item$emoji, item$label, paste0("R$ ", fmt_br_num(q$valor, item$casas)), delta))
    }
  }

  # 2. Câmbio Principais
  linhas <- c(linhas, "", "\U0001f4b1 *C\u00c2MBIO \u2014 PRINCIPAIS*")
  for (item in CATALOGO_MOEDAS_PRINCIPAIS) {
    q <- dados$ativos[[item$key]]
    if (!is.null(q) && !is.na(q$valor)) {
      delta <- calcular_variacao_edicao(q$valor, item$key, estado_anterior, q$fallback_pct)
      linhas <- c(linhas, renderizar_linha_cotacao(item$emoji, item$label, paste0("R$ ", fmt_br_num(q$valor, item$casas)), delta))
    }
  }

  # 3. Câmbio América do Sul
  linhas <- c(linhas, "", "\U0001f30e *C\u00c2MBIO \u2014 AM\u00c9RICA DO SUL*")
  for (item in CATALOGO_MOEDAS_LATAM) {
    q <- dados$ativos[[item$key]]
    if (!is.null(q) && !is.na(q$valor)) {
      delta <- calcular_variacao_edicao(q$valor, item$key, estado_anterior, q$fallback_pct)
      linhas <- c(linhas, renderizar_linha_cotacao(item$emoji, item$label, paste0("R$ ", fmt_br_num(q$valor, item$casas)), delta))
    }
  }

  # 4. Bolsas & Top 5 B3
  linhas <- c(linhas, "", "\U0001f4c8 *BOLSAS & TOP 5 B3*")
  for (item in CATALOGO_BOLSAS) {
    q <- dados$ativos[[item$key]]
    if (!is.null(q) && !is.na(q$valor)) {
      delta <- calcular_variacao_edicao(q$valor, item$key, estado_anterior, q$fallback_pct)
      linhas <- c(linhas, renderizar_linha_cotacao(item$emoji, item$label, paste0(fmt_br_num(q$valor, item$casas), item$sufixo), delta))
    }
  }
  if (!is.null(dados$top5_b3) && length(dados$top5_b3) > 0) {
    linhas <- c(linhas, "\U0001f525 *Mais negociadas na B3:*")
    for (ac in dados$top5_b3) {
      delta <- calcular_variacao_edicao(ac$preco, paste0("b3_", ac$ticker), estado_anterior, ac$fallback_pct)
      linhas <- c(linhas, sprintf("\u2022 %s: *R$ %s* (%s)", ac$ticker, fmt_br_num(ac$preco, 2), fmt_delta_pct(delta)))
    }
  }

  # 5. Energia, Metais & Cripto
  linhas <- c(linhas, "", "\U0001f6e2\ufe0f *ENERGIA, METAIS & CRIPTO*")
  for (item in CATALOGO_ENERGIA_CRIPTO) {
    q <- dados$ativos[[item$key]]
    if (!is.null(q) && !is.na(q$valor)) {
      delta <- calcular_variacao_edicao(q$valor, item$key, estado_anterior, q$fallback_pct)
      linhas <- c(linhas, renderizar_linha_cotacao(item$emoji, item$label, paste0(item$prefixo, fmt_br_num(q$valor, item$casas)), delta))
    }
  }

  # 6. Juros & Inflação (Brasil — por último!)
  mc <- dados$macro
  linhas <- c(
    linhas,
    "",
    "\U0001f3db\ufe0f *JUROS & INFLA\u00c7\u00c3O (Brasil)*",
    sprintf("\U0001f3e6 Selic Meta: *%s a.a.* | CDI: *%s a.a.*", fmt_taxa_br(mc$selic_meta), fmt_taxa_br(mc$cdi_anual)),
    sprintf("\U0001f4ca IPCA%s: *%s* (m\u00eas) | *%s* (12m)", fmt_ref_parenteses(mc$ipca_ref), fmt_taxa_br(mc$ipca_mes, TRUE), fmt_taxa_br(mc$ipca_12m, TRUE)),
    sprintf("\U0001f6d2 INPC%s: *%s* (m\u00eas) | *%s* (12m)", fmt_ref_parenteses(mc$inpc_ref), fmt_taxa_br(mc$inpc_mes, TRUE), fmt_taxa_br(mc$inpc_12m, TRUE)),
    sprintf("\U0001f3ed IGP-DI%s: *%s* (m\u00eas) | *%s* (12m)", fmt_ref_parenteses(mc$igpdi_ref), fmt_taxa_br(mc$igpdi_mes, TRUE), fmt_taxa_br(mc$igpdi_12m, TRUE)),
    sprintf("\U0001f3d7\ufe0f IGP-M%s: *%s* (m\u00eas) | *%s* (12m)", fmt_ref_parenteses(mc$igpm_ref), fmt_taxa_br(mc$igpm_mes, TRUE), fmt_taxa_br(mc$igpm_12m, TRUE)),
    "",
    "\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501",
    sprintf("_Varia\u00e7\u00f5es (%%) vs. %s._", ref_txt),
    sprintf("_Edi\u00e7\u00e3o das %s \u2022 Jornal Econ\u00f4mico do Tocantins (JET)_", hora_lbl)
  )

  paste(linhas, collapse = "\n")
}
