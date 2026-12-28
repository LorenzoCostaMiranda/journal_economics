# ==============================================================================
# LASTRO NORTE — PUBLICAÇÃO DO IPAR-TO NO PORTAL
# Script: scripts/extracao/atualizar_ipar_to.R
# Objetivo:
#   Integrar os resultados oficiais processados do IPAR-TO (Índice de
#   Performance Agropecuário Regional do Tocantins) para consumo direto no
#   Painel Agropecuário (agro.qmd) e no Jornal Principal (index.qmd),
#   salvando cache estruturado em dados/ipar_to.rds e dados/ipar_to.json.
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) {
    setwd(cand_dir)
    break
  }
}

atualizar_ipar_ln <- function() {
  cat(">>> [IPAR-TO] Atualizando base pública do IPAR-TO para o Lastro Norte...\n")

  dir.create("dados", showWarnings = FALSE, recursive = TRUE)

  caminhos_origem <- c(
    "C:/Users/Lorenzo Costa/Desktop/IPER-TO desktop/IPER-TO_v2/data/output/IPAR_TO_v2_completo.rds",
    "dados/ipar_to_raw_v2.rds"
  )
  origem_rds <- caminhos_origem[file.exists(caminhos_origem)][1]

  if (is.na(origem_rds) || !nzchar(origem_rds)) {
    if (file.exists("dados/ipar_to.rds")) {
      cat("    [AVISO] Fonte IPER-TO_v2 não encontrada no disco; preservando cache 'dados/ipar_to.rds'.\n")
      return(invisible(readRDS("dados/ipar_to.rds")))
    }
    stop("Nenhuma base IPAR-TO encontrada para publicação no Lastro Norte.")
  }

  raw_ipar <- readRDS(origem_rds)
  if (origem_rds != "dados/ipar_to_raw_v2.rds") {
    tryCatch(file.copy(origem_rds, "dados/ipar_to_raw_v2.rds", overwrite = TRUE), error = function(e) NULL)
  }

  meses_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")
  meses_ext <- c("Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
                 "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")

  df_orig <- as.data.frame(raw_ipar$ipar_original)
  df_sa   <- as.data.frame(raw_ipar$ipar_dessazonalizado)
  df_lav  <- as.data.frame(raw_ipar$subindices$lavouras)
  df_pec  <- as.data.frame(raw_ipar$subindices$pecuaria)
  df_pevs <- as.data.frame(raw_ipar$subindices$pevs)

  df_orig$data_iso <- sprintf("%04d-%02d-01", df_orig$ano, df_orig$mes)
  df_orig$periodo  <- sprintf("%s/%d", meses_pt[df_orig$mes], df_orig$ano)
  df_sa$data_iso   <- sprintf("%04d-%02d-01", df_sa$ano, df_sa$mes)
  df_sa$periodo    <- sprintf("%s/%d", meses_pt[df_sa$mes], df_sa$ano)

  n_tot <- nrow(df_sa)
  ult_ano <- df_sa$ano[n_tot]
  ult_mes <- df_sa$mes[n_tot]
  ult_periodo_ext <- sprintf("%s/%d", meses_ext[ult_mes], ult_ano)
  ult_periodo_curto <- sprintf("%s/%d", meses_pt[ult_mes], ult_ano)

  geografias <- c(
    "Tocantins",
    "Porto Nacional",
    "Rio Formoso",
    "Gurupi",
    "Miracema do Tocantins",
    "Araguaína",
    "Bico do Papagaio",
    "Dianópolis",
    "Jalapão"
  )

  calc_vars_geo <- function(geo) {
    v_o <- as.numeric(df_orig[[geo]])
    v_s <- as.numeric(df_sa[[geo]])
    var_mom <- c(NA_real_, diff(v_s) / head(v_s, -1) * 100)
    var_yoy <- rep(NA_real_, n_tot)
    if (n_tot > 12) {
      idx <- 13:n_tot
      var_yoy[idx] <- (v_o[idx] / v_o[idx - 12] - 1) * 100
    }
    data.frame(
      ano = df_orig$ano,
      mes = df_orig$mes,
      data_iso = df_orig$data_iso,
      periodo = df_orig$periodo,
      geografia = geo,
      indice_orig = round(v_o, 2),
      indice_sa = round(v_s, 2),
      var_mom_sa_pct = round(var_mom, 2),
      var_yoy_orig_pct = round(var_yoy, 2),
      stringsAsFactors = FALSE
    )
  }

  serie_todas <- do.call(rbind, lapply(geografias, calc_vars_geo))
  rownames(serie_todas) <- NULL

  serie_uf <- serie_todas[serie_todas$geografia == "Tocantins", ]
  serie_uf$lavouras_orig <- round(as.numeric(df_lav$Tocantins), 2)
  serie_uf$pecuaria_orig <- round(as.numeric(df_pec$Tocantins), 2)
  serie_uf$pevs_orig     <- round(as.numeric(df_pevs$Tocantins), 2)

  # Variação acumulada no ano corrente (Orig YTD vs mesmo período ano anterior)
  idx_ytd_atual <- which(serie_uf$ano == ult_ano & serie_uf$mes <= ult_mes)
  idx_ytd_ant   <- which(serie_uf$ano == (ult_ano - 1) & serie_uf$mes <= ult_mes)
  var_ytd_uf <- if (length(idx_ytd_atual) > 0 && length(idx_ytd_ant) == length(idx_ytd_atual)) {
    (mean(serie_uf$indice_orig[idx_ytd_atual], na.rm = TRUE) /
       mean(serie_uf$indice_orig[idx_ytd_ant], na.rm = TRUE) - 1) * 100
  } else {
    NA_real_
  }

  # Média dos últimos 12 meses (Dessazonalizada)
  media_12m_uf <- mean(tail(serie_uf$indice_sa, min(12, nrow(serie_uf))), na.rm = TRUE)

  # Ranking e estrutura produtiva das 8 microrregiões no último mês disponível
  pesos_df <- as.data.frame(raw_ipar$pesos_agro)
  ano_peso_max <- max(pesos_df$ano, na.rm = TRUE)
  pesos_ult <- pesos_df[pesos_df$ano == ano_peso_max, ]

  micros <- setdiff(geografias, "Tocantins")
  ranking_micro <- do.call(rbind, lapply(micros, function(m) {
    sub_m <- serie_todas[serie_todas$geografia == m, ]
    ult_m <- tail(sub_m, 1)
    idx_a <- which(sub_m$ano == ult_ano & sub_m$mes <= ult_mes)
    idx_b <- which(sub_m$ano == (ult_ano - 1) & sub_m$mes <= ult_mes)
    ytd_m <- if (length(idx_a) > 0 && length(idx_b) == length(idx_a)) {
      (mean(sub_m$indice_orig[idx_a], na.rm = TRUE) / mean(sub_m$indice_orig[idx_b], na.rm = TRUE) - 1) * 100
    } else NA_real_

    pm <- pesos_ult[pesos_ult$microrregiao == m, ]
    w_lav <- sum(pm$peso[pm$atividade == "lavouras"], na.rm = TRUE) * 100
    w_pec <- sum(pm$peso[pm$atividade == "pecuaria"], na.rm = TRUE) * 100
    w_pev <- sum(pm$peso[pm$atividade == "pevs"], na.rm = TRUE) * 100

    data.frame(
      microrregiao = m,
      indice_orig = ult_m$indice_orig,
      indice_sa = ult_m$indice_sa,
      var_mom_sa_pct = ult_m$var_mom_sa_pct,
      var_yoy_orig_pct = ult_m$var_yoy_orig_pct,
      var_ytd_orig_pct = round(ytd_m, 2),
      peso_lavouras_pct = round(w_lav, 1),
      peso_pecuaria_pct = round(w_pec, 1),
      peso_pevs_pct = round(w_pev, 1),
      lavouras_ult = round(as.numeric(df_lav[[m]][n_tot]), 2),
      pecuaria_ult = round(as.numeric(df_pec[[m]][n_tot]), 2),
      pevs_ult = round(as.numeric(df_pevs[[m]][n_tot]), 2),
      stringsAsFactors = FALSE
    )
  }))
  ranking_micro <- ranking_micro[order(-ranking_micro$indice_sa), ]
  rownames(ranking_micro) <- NULL

  val_vab <- as.data.frame(raw_ipar$validacao_vab_agro)
  cor_vab <- suppressWarnings(cor(val_vab$ipar_to, val_vab$vab_real_agro, use = "complete.obs"))

  ult_uf <- tail(serie_uf, 1)

  # Subséries por região para filtro interativo em HTML/Plotly no navegador
  series_json_geo <- setNames(lapply(geografias, function(g) {
    sg <- serie_todas[serie_todas$geografia == g, ]
    list(
      data = sg$data_iso,
      periodo = sg$periodo,
      orig = sg$indice_orig,
      sa = sg$indice_sa,
      lav = round(as.numeric(df_lav[[g]]), 2),
      pec = round(as.numeric(df_pec[[g]]), 2),
      pevs = round(as.numeric(df_pevs[[g]]), 2),
      mom_sa = sg$var_mom_sa_pct,
      yoy_orig = sg$var_yoy_orig_pct
    )
  }), geografias)

  ipar_ln <- list(
    ultima_atualizacao = format(Sys.Date(), "%d/%m/%Y"),
    periodo_referencia = ult_periodo_ext,
    periodo_curto = ult_periodo_curto,
    ultimo_ano = ult_ano,
    ultimo_mes = ult_mes,
    ano_base = 2019L,
    correlacao_vab_nivel = round(cor_vab, 4),
    resumo_uf = list(
      indice_orig = ult_uf$indice_orig,
      indice_sa = ult_uf$indice_sa,
      var_mom_sa_pct = ult_uf$var_mom_sa_pct,
      var_yoy_orig_pct = ult_uf$var_yoy_orig_pct,
      var_acum_ano_pct = round(var_ytd_uf, 2),
      media_12m_sa = round(media_12m_uf, 2),
      lavouras_ult = ult_uf$lavouras_orig,
      pecuaria_ult = ult_uf$pecuaria_orig,
      pevs_ult = ult_uf$pevs_orig
    ),
    serie_uf = serie_uf,
    serie_todas = serie_todas,
    ranking_micro = ranking_micro,
    validacao_vab_agro = val_vab,
    pesos_agro = pesos_df,
    diagnostico_x13 = as.data.frame(raw_ipar$diagnostico_x13),
    series_por_geografia = series_json_geo
  )

  saveRDS(ipar_ln, "dados/ipar_to.rds", compress = "xz")
  jsonlite::write_json(
    list(
      ultima_atualizacao = ipar_ln$ultima_atualizacao,
      periodo_referencia = ipar_ln$periodo_referencia,
      periodo_curto = ipar_ln$periodo_curto,
      correlacao_vab_nivel = ipar_ln$correlacao_vab_nivel,
      resumo_uf = ipar_ln$resumo_uf,
      ranking_micro = ipar_ln$ranking_micro,
      validacao_vab_agro = ipar_ln$validacao_vab_agro,
      series_por_geografia = ipar_ln$series_por_geografia
    ),
    "dados/ipar_to.json",
    auto_unbox = TRUE,
    digits = 4
  )

  cat(sprintf(
    "[OK] IPAR-TO salvo em 'dados/ipar_to.rds' e 'dados/ipar_to.json' (Ref: %s | TO SA: %.1f | MoM: %+.2f%% | r VAB: %.3f)\n",
    ult_periodo_ext, ult_uf$indice_sa, ult_uf$var_mom_sa_pct, cor_vab
  ))
  invisible(ipar_ln)
}

if (sys.nframe() == 0L) {
  atualizar_ipar_ln()
}
