# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — COLETOR PARALELO DE MERCADOS
# Fontes 100% gratuitas: AwesomeAPI (câmbio), Yahoo Finance (agro, bolsas, B3,
# energia, metais e cripto) e Banco Central do Brasil SGS (juros & inflação).
# ==============================================================================

fetch_multi_urls <- function(urls_named, timeout_sec = 14) {
  pool <- curl::new_pool(total_con = 12, host_con = 6, multiplex = TRUE)
  respostas <- new.env(parent = emptyenv())

  for (nm in names(urls_named)) {
    local({
      key_name <- nm
      target_url <- urls_named[[nm]]
      h <- curl::new_handle(
        followlocation = TRUE,
        timeout = timeout_sec,
        ssl_verifypeer = FALSE,
        useragent = "Mozilla/5.0 (compatible; JET-InformativoDiario/1.0)",
        httpheader = c("Accept: application/json", "Cache-Control: no-cache")
      )
      curl::curl_fetch_multi(
        target_url,
        handle = h,
        pool = pool,
        done = function(res) {
          if (!is.null(res$status_code) && res$status_code >= 200L && res$status_code < 300L) {
            txt <- rawToChar(res$content)
            Encoding(txt) <- "UTF-8"
            respostas[[key_name]] <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
          } else {
            respostas[[key_name]] <- NULL
          }
        },
        fail = function(err) {
          respostas[[key_name]] <- NULL
        }
      )
    })
  }

  curl::multi_run(pool = pool)
  as.list(respostas)
}

num_safe_scalar <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  v <- suppressWarnings(as.numeric(x[[1]]))
  if (length(v) == 0 || !is.finite(v)) NA_real_ else v
}

parse_yahoo_quote <- function(j) {
  if (is.null(j) || is.null(j$chart$result) || length(j$chart$result) == 0) return(NULL)
  res  <- j$chart$result[[1]]
  meta <- res$meta
  price <- num_safe_scalar(meta$regularMarketPrice)
  prev  <- num_safe_scalar(meta$previousClose)

  closes_raw <- res$indicators$quote[[1]]$close
  vols_raw   <- res$indicators$quote[[1]]$volume

  cc <- if (!is.null(closes_raw)) {
    v <- unlist(lapply(closes_raw, num_safe_scalar))
    v[!is.na(v)]
  } else numeric(0)

  if (is.na(price) && length(cc) > 0) price <- tail(cc, 1)
  if (is.na(price)) return(NULL)

  if (is.na(prev) || prev <= 0) {
    if (length(cc) >= 2) {
      # Se o ultimo fechamento do vetor ja for praticamente igual ao regularMarketPrice, pega o penultimo
      if (abs(tail(cc, 1) - price) / max(price, 1e-6) < 1e-4) {
        prev <- cc[length(cc) - 1L]
      } else {
        prev <- tail(cc, 1)
      }
    } else {
      prev <- num_safe_scalar(meta$chartPreviousClose)
    }
  }

  vol <- num_safe_scalar(meta$regularMarketVolume)
  if ((is.na(vol) || vol <= 0) && !is.null(vols_raw)) {
    vv <- unlist(lapply(vols_raw, num_safe_scalar))
    vv <- vv[!is.na(vv) & vv > 0]
    if (length(vv) > 0) vol <- tail(vv, 1)
  }
  if (is.na(vol)) vol <- 0

  cur <- if (!is.null(meta$currency)) toupper(as.character(meta$currency)) else "USD"
  mult_cur <- if (cur == "USX") 0.01 else 1.0
  pct <- if (!is.na(prev) && prev > 0) ((price - prev) / prev) * 100 else 0.0

  list(
    price_usd = price * mult_cur,
    price_raw = price,
    prev_usd  = prev * mult_cur,
    pct       = round(pct, 2),
    volume    = vol,
    currency  = cur
  )
}

ler_numero_cache_texto <- function(txt) {
  if (is.null(txt) || is.na(txt)) return(NA_real_)
  s <- gsub("[^0-9,.-]", "", as.character(txt))
  s <- gsub(",", ".", s, fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

coletar_mercados_completos <- function(estado_anterior = NULL) {
  urls <- list(
    awesome_fx = "https://economia.awesomeapi.com.br/last/USD-BRL,USD-BRLT,EUR-BRL,GBP-BRL,CNY-BRL,JPY-BRL,ARS-BRL,PYG-BRL,CLP-BRL,UYU-BRL,COP-BRL,PEN-BRL,BOB-BRL",
    bcb_selic  = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.432/dados/ultimos/2?formato=json",
    bcb_cdi    = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.4389/dados/ultimos/2?formato=json",
    bcb_ipca_m = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.433/dados/ultimos/2?formato=json",
    bcb_ipca12 = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.13522/dados/ultimos/2?formato=json",
    bcb_inpc_m = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.188/dados/ultimos/12?formato=json",
    bcb_igpm_m = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.189/dados/ultimos/12?formato=json",
    bcb_igpd_m = "https://api.bcb.gov.br/dados/serie/bcdata.sgs.190/dados/ultimos/12?formato=json"
  )

  # Símbolos Yahoo Finance (Agro + Moedas Fallback + Bolsas + Carteira B3 + Energia/Cripto)
  todos_syms <- unique(c(
    vapply(CATALOGO_AGRO, function(x) x$sym, character(1)),
    vapply(CATALOGO_MOEDAS_PRINCIPAIS, function(x) ifelse(is.null(x$yh), "", x$yh), character(1)),
    vapply(CATALOGO_BOLSAS, function(x) x$sym, character(1)),
    vapply(CARTEIRA_B3, function(x) x$sym, character(1)),
    vapply(CATALOGO_ENERGIA_CRIPTO, function(x) x$sym, character(1))
  ))
  todos_syms <- todos_syms[nzchar(todos_syms)]

  for (sym in todos_syms) {
    urls[[paste0("yh_", sym)]] <- sprintf(
      "https://query1.finance.yahoo.com/v8/finance/chart/%s?interval=1d&range=5d",
      utils::URLencode(sym, reserved = TRUE)
    )
  }

  raw_res <- fetch_multi_urls(urls, timeout_sec = 14)

  # Cache local do Painel Tocantins como fallback adicional para BCB caso SGS oscile
  cache_mtr <- if (file.exists("dados/mercados_tempo_real.json")) {
    tryCatch(jsonlite::read_json("dados/mercados_tempo_real.json", simplifyVector = FALSE), error = function(e) NULL)
  } else NULL

  ativos <- list()
  aw <- raw_res[["awesome_fx"]]

  # Helper para extrair taxa de câmbio BRL
  extrair_moeda <- function(spec) {
    aw_obj <- if (!is.null(aw) && !is.null(aw[[spec$aw]])) aw[[spec$aw]] else NULL
    campo_pref <- if (!is.null(spec$campo)) spec$campo else "bid"
    val_unit <- num_safe_scalar(aw_obj[[campo_pref]])
    if (is.na(val_unit) || val_unit <= 0) val_unit <- num_safe_scalar(aw_obj$bid)
    fb_pct   <- num_safe_scalar(aw_obj$pctChange)

    if ((is.na(val_unit) || val_unit <= 0) && !is.null(spec$yh)) {
      yh_q <- parse_yahoo_quote(raw_res[[paste0("yh_", spec$yh)]])
      if (!is.null(yh_q) && !is.na(yh_q$price_raw)) {
        val_unit <- yh_q$price_raw
        fb_pct   <- yh_q$pct
      }
    }

    if (!is.na(val_unit) && val_unit > 0) {
      return(list(valor = round(val_unit * spec$mult, 6), fallback_pct = fb_pct))
    }

    # Fallback para último estado salvo se a API falhar
    prev_val <- if (!is.null(estado_anterior$ultimas_cotacoes[[spec$key]])) {
      as.numeric(estado_anterior$ultimas_cotacoes[[spec$key]])
    } else NA_real_
    if (!is.na(prev_val) && prev_val > 0) list(valor = prev_val, fallback_pct = 0.0) else NULL
  }

  for (sp in c(CATALOGO_MOEDAS_PRINCIPAIS, CATALOGO_MOEDAS_LATAM)) {
    q <- extrair_moeda(sp)
    if (!is.null(q)) ativos[[sp$key]] <- q
  }

  usd_bid <- if (!is.null(ativos$fx_usd)) ativos$fx_usd$valor else 5.78

  # Agronegócio (USD/unid internacional convertido para R$/unid brasileira)
  for (sp in CATALOGO_AGRO) {
    yq <- parse_yahoo_quote(raw_res[[paste0("yh_", sp$sym)]])
    if (!is.null(yq) && !is.na(yq$price_usd)) {
      brl_val <- round(yq$price_usd * sp$fator * usd_bid, 4)
      ativos[[sp$key]] <- list(valor = brl_val, fallback_pct = yq$pct)
    } else if (!is.null(estado_anterior$ultimas_cotacoes[[sp$key]])) {
      ativos[[sp$key]] <- list(valor = as.numeric(estado_anterior$ultimas_cotacoes[[sp$key]]), fallback_pct = 0.0)
    }
  }

  # Bolsas
  for (sp in CATALOGO_BOLSAS) {
    yq <- parse_yahoo_quote(raw_res[[paste0("yh_", sp$sym)]])
    if (!is.null(yq) && !is.na(yq$price_raw)) {
      ativos[[sp$key]] <- list(valor = round(yq$price_raw, 2), fallback_pct = yq$pct)
    } else if (!is.null(estado_anterior$ultimas_cotacoes[[sp$key]])) {
      ativos[[sp$key]] <- list(valor = as.numeric(estado_anterior$ultimas_cotacoes[[sp$key]]), fallback_pct = 0.0)
    }
  }

  # Top 5 ações mais negociadas na B3 (por volume financeiro no dia)
  lista_b3 <- list()
  for (sp in CARTEIRA_B3) {
    yq <- parse_yahoo_quote(raw_res[[paste0("yh_", sp$sym)]])
    if (!is.null(yq) && !is.na(yq$price_raw) && yq$price_raw > 0) {
      lista_b3[[length(lista_b3) + 1L]] <- list(
        ticker       = sp$tk,
        preco        = round(yq$price_raw, 2),
        giro         = yq$price_raw * yq$volume,
        fallback_pct = yq$pct
      )
    }
  }
  top5_b3 <- if (length(lista_b3) > 0) {
    giros <- vapply(lista_b3, function(x) x$giro, numeric(1))
    head(lista_b3[order(-giros)], 5L)
  } else list()

  # Energia, Metais & Cripto
  for (sp in CATALOGO_ENERGIA_CRIPTO) {
    yq <- parse_yahoo_quote(raw_res[[paste0("yh_", sp$sym)]])
    if (!is.null(yq) && !is.na(yq$price_raw)) {
      ativos[[sp$key]] <- list(valor = round(yq$price_raw, 4), fallback_pct = yq$pct)
    } else if (!is.null(estado_anterior$ultimas_cotacoes[[sp$key]])) {
      ativos[[sp$key]] <- list(valor = as.numeric(estado_anterior$ultimas_cotacoes[[sp$key]]), fallback_pct = 0.0)
    }
  }

  # Macro (BCB SGS + cálculo composto 12m para INPC, IGP-M e IGP-DI)
  extrair_sgs_serie <- function(lst) {
    if (is.null(lst) || length(lst) == 0) return(numeric(0))
    vapply(lst, function(x) num_safe_scalar(x$valor), numeric(1))
  }
  extrair_sgs_ref <- function(lst, key_ref) {
    if (!is.null(lst) && length(lst) > 0) {
      for (i in rev(seq_along(lst))) {
        val_ok <- !is.na(num_safe_scalar(lst[[i]]$valor))
        if (val_ok && !is.null(lst[[i]]$data)) {
          ref_fmt <- fmt_mes_ref_bcb(lst[[i]]$data)
          if (nzchar(ref_fmt)) return(ref_fmt)
        }
      }
    }
    if (!is.null(estado_anterior$macro_refs[[key_ref]])) {
      return(as.character(estado_anterior$macro_refs[[key_ref]]))
    }
    ""
  }

  s_selic  <- extrair_sgs_serie(raw_res[["bcb_selic"]])
  s_cdi    <- extrair_sgs_serie(raw_res[["bcb_cdi"]])
  s_ipca_m <- extrair_sgs_serie(raw_res[["bcb_ipca_m"]])
  s_ipca12 <- extrair_sgs_serie(raw_res[["bcb_ipca12"]])
  s_inpc   <- extrair_sgs_serie(raw_res[["bcb_inpc_m"]])
  s_igpm   <- extrair_sgs_serie(raw_res[["bcb_igpm_m"]])
  s_igpdi  <- extrair_sgs_serie(raw_res[["bcb_igpd_m"]])

  pegar_ult_ou_cache <- function(vec, key_estado, cache_txt = NULL) {
    v_ok <- vec[!is.na(vec)]
    if (length(v_ok) > 0) return(round(tail(v_ok, 1), 2))
    if (!is.null(estado_anterior$ultimas_cotacoes[[key_estado]])) {
      return(as.numeric(estado_anterior$ultimas_cotacoes[[key_estado]]))
    }
    ler_numero_cache_texto(cache_txt)
  }

  selic_meta <- pegar_ult_ou_cache(s_selic, "macro_selic", cache_mtr$macro$selic_meta)
  cdi_anual  <- pegar_ult_ou_cache(s_cdi,   "macro_cdi",   cache_mtr$macro$cdi_anual)
  ipca_mes   <- pegar_ult_ou_cache(s_ipca_m,"macro_ipca_m",cache_mtr$macro$ipca_mensal)
  ipca_12m   <- pegar_ult_ou_cache(s_ipca12,"macro_ipca12",cache_mtr$macro$ipca_12m)
  inpc_mes   <- pegar_ult_ou_cache(s_inpc,  "macro_inpc_m")
  inpc_12m   <- if (length(s_inpc[!is.na(s_inpc)]) >= 12) calcular_acumulado_12m(s_inpc) else pegar_ult_ou_cache(numeric(0), "macro_inpc12")
  igpm_mes   <- pegar_ult_ou_cache(s_igpm,  "macro_igpm_m",cache_mtr$macro$igpm_mensal)
  igpm_12m   <- if (length(s_igpm[!is.na(s_igpm)]) >= 12) calcular_acumulado_12m(s_igpm) else pegar_ult_ou_cache(numeric(0), "macro_igpm12")
  igpdi_mes  <- pegar_ult_ou_cache(s_igpdi, "macro_igpdi_m")
  igpdi_12m  <- if (length(s_igpdi[!is.na(s_igpdi)]) >= 12) calcular_acumulado_12m(s_igpdi) else pegar_ult_ou_cache(numeric(0), "macro_igpdi12")

  ipca_ref  <- extrair_sgs_ref(raw_res[["bcb_ipca_m"]], "ipca_ref")
  if (!nzchar(ipca_ref)) ipca_ref <- extrair_sgs_ref(raw_res[["bcb_ipca12"]], "ipca_ref")
  inpc_ref  <- extrair_sgs_ref(raw_res[["bcb_inpc_m"]], "inpc_ref")
  igpm_ref  <- extrair_sgs_ref(raw_res[["bcb_igpm_m"]], "igpm_ref")
  igpdi_ref <- extrair_sgs_ref(raw_res[["bcb_igpd_m"]], "igpdi_ref")

  macro_refs <- list(
    ipca_ref  = ipca_ref,
    inpc_ref  = inpc_ref,
    igpm_ref  = igpm_ref,
    igpdi_ref = igpdi_ref
  )

  macro <- list(
    selic_meta = selic_meta,
    cdi_anual  = cdi_anual,
    ipca_mes   = ipca_mes,
    ipca_12m   = ipca_12m,
    ipca_ref   = ipca_ref,
    inpc_mes   = inpc_mes,
    inpc_12m   = inpc_12m,
    inpc_ref   = inpc_ref,
    igpm_mes   = igpm_mes,
    igpm_12m   = igpm_12m,
    igpm_ref   = igpm_ref,
    igpdi_mes  = igpdi_mes,
    igpdi_12m  = igpdi_12m,
    igpdi_ref  = igpdi_ref
  )

  # Mapa plano de valores para gravar em estado.json (base da próxima comparação)
  mapa_valores <- list()
  for (k in names(ativos)) mapa_valores[[k]] <- ativos[[k]]$valor
  for (ac in top5_b3) mapa_valores[[paste0("b3_", ac$ticker)]] <- ac$preco
  mapa_valores[["macro_selic"]]   <- selic_meta
  mapa_valores[["macro_cdi"]]     <- cdi_anual
  mapa_valores[["macro_ipca_m"]]  <- ipca_mes
  mapa_valores[["macro_ipca12"]]  <- ipca_12m
  mapa_valores[["macro_inpc_m"]]  <- inpc_mes
  mapa_valores[["macro_inpc12"]]  <- inpc_12m
  mapa_valores[["macro_igpm_m"]]  <- igpm_mes
  mapa_valores[["macro_igpm12"]]  <- igpm_12m
  mapa_valores[["macro_igpdi_m"]] <- igpdi_mes
  mapa_valores[["macro_igpdi12"]] <- igpdi_12m

  list(
    ativos       = ativos,
    top5_b3      = top5_b3,
    macro        = macro,
    macro_refs   = macro_refs,
    mapa_valores = mapa_valores
  )
}
