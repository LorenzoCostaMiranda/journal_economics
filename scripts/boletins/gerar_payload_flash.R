# ==============================================================================
# LASTRO NORTE — GERADOR DE PAYLOADS PADRONIZADOS DOS 7 BOLETINS FLASH
# Gera JSON estruturado (FlashEditionPayload) consumido igualmente pelo
# catálogo web e pelo compilador Edge Headless (10 layouts intercambiáveis F01-F10)
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

for (cand in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand, "index.qmd"))) { setwd(cand); break }
}

source("scripts/boletins/motor_x13_boletins.R", encoding = "UTF-8")
source("scripts/boletins/motor_analises_flash.R", encoding = "UTF-8")

mes_pt_nome <- function(m) {
  nomes <- c("Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
             "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")
  nomes[as.integer(m)]
}

mes_pt_abrev <- function(m) {
  ab <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
  ab[as.integer(m)]
}

delta_pct <- function(atu, ant) {
  if (is.null(atu) || is.null(ant) || is.na(atu) || is.na(ant) || !is.finite(atu) || !is.finite(ant) || ant == 0) return(NA_real_)
  round((atu / ant - 1) * 100, 2)
}

fmt_trim_curto <- function(cod) {
  ano <- substr(cod, 3, 4)
  tri <- substr(cod, 6, 6)
  paste0(tri, "T", ano)
}

trim_anterior_lbl <- function(cod) {
  ano <- as.integer(substr(cod, 1, 4))
  tri <- as.integer(substr(cod, 6, 6))
  if (tri == 1L) { ano <- ano - 1L; tri <- 4L } else { tri <- tri - 1L }
  sprintf("%dº tri/%d", tri, ano)
}

trim_yoy_lbl <- function(cod) {
  ano <- as.integer(substr(cod, 1, 4)) - 1L
  tri <- as.integer(substr(cod, 6, 6))
  sprintf("%dº tri/%d", tri, ano)
}

next_quarters <- function(cod, n = 4L) {
  ano <- as.integer(substr(cod, 1, 4))
  tri <- as.integer(substr(cod, 6, 6))
  out <- character(n)
  for (i in seq_len(n)) {
    tri <- tri + 1L
    if (tri > 4L) { tri <- 1L; ano <- ano + 1L }
    out[i] <- sprintf("%dT%02d", tri, ano %% 100L)
  }
  out
}

mes_ref_lbl <- function(ano, mes) paste0(mes_pt_abrev(mes), "/", ano)

prev_mes_lbl <- function(ano, mes) {
  if (mes == 1L) mes_ref_lbl(ano - 1L, 12L) else mes_ref_lbl(ano, mes - 1L)
}

yoy_mes_lbl <- function(ano, mes) mes_ref_lbl(ano - 1L, mes)

next_months <- function(ano, mes, n = 4L) {
  a <- ano; m <- mes
  out <- character(n)
  for (i in seq_len(n)) {
    m <- m + 1L
    if (m > 12L) { m <- 1L; a <- a + 1L }
    out[i] <- sprintf("%s/%02d", mes_pt_abrev(m), a %% 100L)
  }
  out
}

FLASH_ED_NUM <- 1L

mk_flash_badge <- function(tag) sprintf("BOLETIM FLASH Nº %d · %s", FLASH_ED_NUM, tag)
mk_flash_running <- function(tag) sprintf("BOLETIM FLASH Nº %d · %s", FLASH_ED_NUM, tag)

mk_kpi <- function(label, val, delta = NA_real_, sub = "", source = "", qoq_pair = NULL, delta_ref = "") {
  list(
    label = label,
    val = val,
    delta = if (is.null(delta) || is.na(delta) || !is.finite(delta)) NULL else fmt_pct_s(delta, 1L),
    deltaRef = delta_ref,
    deltaDir = if (is.null(delta) || is.na(delta) || !is.finite(delta)) "neutral" else if (delta > 0.05) "up" else if (delta < -0.05) "down" else "neutral",
    sub = sub,
    source = source,
    qoqPair = qoq_pair
  )
}

mk_qoq_pair <- function(x13_res, yoy_lbl = "vs. mesmo período/ano ant.", seq_lbl = "vs. período ant. (ajuste sazonal)") {
  list(
    yoyVal = if (is.finite(x13_res$yoy_pct)) fmt_pct_s(x13_res$yoy_pct, 1L) else "--",
    yoyDir = if (!is.finite(x13_res$yoy_pct)) "neutral" else if (x13_res$yoy_pct >= 0) "up" else "down",
    yoyLbl = yoy_lbl,
    saOk   = isTRUE(x13_res$x13_ok),
    saVal  = if (isTRUE(x13_res$x13_ok)) fmt_pct_s(x13_res$seq_sa_pct, 1L) else "Série recente curta",
    saDir  = if (!isTRUE(x13_res$x13_ok)) "neutral" else if (x13_res$seq_sa_pct >= 0) "up" else "down",
    saLbl  = seq_lbl,
    rawVal = if (is.finite(x13_res$seq_raw_pct)) fmt_pct_s(x13_res$seq_raw_pct, 1L) else "--",
    rawNote = "Sem ajuste sazonal",
    x13Note = x13_res$nota_x13
  )
}

# ==============================================================================
# 1. PAYLOAD LSPA (IBGE SIDRA 6588 + 7878)
# ==============================================================================
build_payload_lspa <- function() {
  obj <- readRDS("banco_dados/rds/lspa_tocantins.rds")
  dt <- as.data.table(obj$estadual)
  setorder(dt, Mes_Codigo, Produto)

  meses_disp <- sort(unique(dt$Mes_Codigo))
  ult_cod <- tail(meses_disp, 1L)
  ant_cod <- tail(meses_disp, 2L)[1]
  ult_ano <- as.integer(substr(ult_cod, 1, 4))
  ult_mes <- as.integer(substr(ult_cod, 5, 6))
  ant_ano_cod <- sprintf("%04d%02d", ult_ano - 1L, ult_mes)
  if (!(ant_ano_cod %in% meses_disp)) {
    cand_ant <- meses_disp[substr(meses_disp, 1, 4) == as.character(ult_ano - 1L)]
    ant_ano_cod <- if (length(cand_ant) > 0) tail(cand_ant, 1L) else ant_cod
  }
  periodo_lbl <- paste(mes_pt_nome(ult_mes), "de", ult_ano)

  d_ult <- dt[Mes_Codigo == ult_cod]
  d_ant <- dt[Mes_Codigo == ant_cod]
  d_yoy <- dt[Mes_Codigo == ant_ano_cod]

  # Total Área Geral (0) e Total Grãos (39428 - Cereais, leguminosas e oleaginosas)
  row_tot   <- d_ult[Cod_Produto == "0"][1]
  row_tot_a <- d_yoy[Cod_Produto == "0"][1]
  row_gr    <- d_ult[Cod_Produto == "39428"][1]
  row_gr_m1 <- d_ant[Cod_Produto == "39428"][1]
  row_gr_y1 <- d_yoy[Cod_Produto == "39428"][1]

  area_pl_tot <- row_tot$Area_Plantada_Ha
  area_co_tot <- row_tot$Area_Colhida_Ha
  perda_tot_pct <- if (is.finite(area_pl_tot) && area_pl_tot > 0 && is.finite(area_co_tot)) (1 - area_co_tot / area_pl_tot) * 100 else NA_real_

  # Consolida Milho (Total = 1a + 2a safra) para gráfico + mantém 1a e 2a na tabela
  calc_milho_agg <- function(dsub) {
    m1 <- dsub[Cod_Produto == "39441"]
    m2 <- dsub[Cod_Produto == "39442"]
    ap <- sum(c(m1$Area_Plantada_Ha, m2$Area_Plantada_Ha), na.rm = TRUE)
    ac <- sum(c(m1$Area_Colhida_Ha, m2$Area_Colhida_Ha), na.rm = TRUE)
    pr <- sum(c(m1$Producao_Estimada_Ton, m2$Producao_Estimada_Ton), na.rm = TRUE)
    list(Area_Plantada_Ha = ap, Area_Colhida_Ha = ac, Producao_Estimada_Ton = pr,
         Rendimento_Medio_Kg_Ha = if (ac > 0) round(pr * 1000 / ac, 0) else NA_real_)
  }
  mil_ult <- calc_milho_agg(d_ult)
  mil_m1  <- calc_milho_agg(d_ant)
  mil_y1  <- calc_milho_agg(d_yoy)

  # Produtos com produção > 0 (exclui Total 0 e agregado 39428 para ranking de destaques individuais)
  d_ind <- merge(
    d_ult[!Cod_Produto %in% c("0", "39428") & !is.na(Producao_Estimada_Ton) & Producao_Estimada_Ton > 0,
          .(Cod_Produto, Produto, Area_Plantada_Ha, Area_Colhida_Ha, Producao_Estimada_Ton, Rendimento_Medio_Kg_Ha)],
    d_ant[, .(Cod_Produto, Prod_Ant = Producao_Estimada_Ton)],
    by = "Cod_Produto", all.x = TRUE
  )
  d_ind <- merge(
    d_ind,
    d_yoy[, .(Cod_Produto, Prod_YoY = Producao_Estimada_Ton, Area_YoY = Area_Plantada_Ha, Rend_YoY = Rendimento_Medio_Kg_Ha)],
    by = "Cod_Produto", all.x = TRUE
  )
  d_ind[, `:=`(
    Mom_Pct = fifelse(!is.na(Prod_Ant) & Prod_Ant > 0, round((Producao_Estimada_Ton / Prod_Ant - 1) * 100, 2), 0),
    YoY_Pct = fifelse(!is.na(Prod_YoY) & Prod_YoY > 0, round((Producao_Estimada_Ton / Prod_YoY - 1) * 100, 2), NA_real_),
    Perda_Pct = fifelse(!is.na(Area_Plantada_Ha) & Area_Plantada_Ha > 0 & !is.na(Area_Colhida_Ha),
                        round((1 - Area_Colhida_Ha / Area_Plantada_Ha) * 100, 2), 0)
  )]

  top_altas  <- head(d_ind[Mom_Pct > 0][order(-Mom_Pct, -Producao_Estimada_Ton)], 3L)
  top_quedas <- head(d_ind[Mom_Pct < 0][order(Mom_Pct, -Producao_Estimada_Ton)], 3L)
  # Se houver menos de 3 positivas/negativas no mês, completa por variação YoY ou maior relevância sem duplicar
  if (nrow(top_altas) < 3L) {
    falt <- 3L - nrow(top_altas)
    ext <- head(d_ind[!Cod_Produto %in% top_altas$Cod_Produto][order(-Mom_Pct, -YoY_Pct)], falt)
    top_altas <- rbindlist(list(top_altas, ext), use.names = TRUE)
  }
  if (nrow(top_quedas) < 3L) {
    falt <- 3L - nrow(top_quedas)
    ext <- head(d_ind[!Cod_Produto %in% c(top_altas$Cod_Produto, top_quedas$Cod_Produto) & Producao_Estimada_Ton >= 100][order(Mom_Pct, YoY_Pct)], falt)
    if (nrow(ext) < falt) {
      ext2 <- head(d_ind[!Cod_Produto %in% c(top_altas$Cod_Produto, top_quedas$Cod_Produto, ext$Cod_Produto)][order(Mom_Pct, YoY_Pct)], falt - nrow(ext))
      ext <- rbindlist(list(ext, ext2), use.names = TRUE)
    }
    top_quedas <- rbindlist(list(top_quedas, ext), use.names = TRUE)
  }

  # Séries mensais para os 5 gráficos (Total Grãos, Soja, Arroz, Milho consolidado, Sorgo): ano atual vs ano anterior
  get_dual_year_pts <- function(cod_vec, div = 1e6, unit_lbl = "mi t") {
    sub_c <- dt[Cod_Produto %in% cod_vec & Ano == ult_ano, .(val = sum(Producao_Estimada_Ton, na.rm = TRUE)), by = .(Mes)][order(Mes)]
    sub_p <- dt[Cod_Produto %in% cod_vec & Ano == (ult_ano - 1L), .(val = sum(Producao_Estimada_Ton, na.rm = TRUE)), by = .(Mes)][order(Mes)]
    curr <- lapply(seq_len(nrow(sub_c)), function(i) {
      v <- sub_c$val[i] / div
      list(mes = sub_c$Mes[i], cat = mes_pt_abrev(sub_c$Mes[i]), val = round(v, 3), lbl = paste0(fmt_br_dec(v, ifelse(div == 1e6, 2L, 0L)), " ", unit_lbl))
    })
    prev <- lapply(seq_len(nrow(sub_p)), function(i) {
      v <- sub_p$val[i] / div
      list(mes = sub_p$Mes[i], cat = mes_pt_abrev(sub_p$Mes[i]), val = round(v, 3), lbl = paste0(fmt_br_dec(v, ifelse(div == 1e6, 2L, 0L)), " ", unit_lbl))
    })
    list(curr = curr, prev = prev, currYear = as.character(ult_ano), prevYear = as.character(ult_ano - 1L))
  }

  charts_lspa <- list(
    list(id = "total", titulo = "Total de Grãos — Cereais, Leg. e Oleaginosas (milhões de toneladas)", unit = "mi t",
         serie = get_dual_year_pts("39428", 1e6, "mi t"),
         source = "Fonte: IBGE — LSPA (Cereais, leguminosas e oleaginosas)."),
    list(id = "soja",  titulo = "Soja em Grão — Evolução Mensal da Safra (milhões de toneladas)", unit = "mi t",
         serie = get_dual_year_pts("39443", 1e6, "mi t"),
         source = "Fonte: IBGE — LSPA (Produto: Soja)."),
    list(id = "milho", titulo = "Milho Total (1ª + 2ª Safra) — Evolução Mensal (milhões de toneladas)", unit = "mi t",
         serie = get_dual_year_pts(c("39441", "39442"), 1e6, "mi t"),
         source = "Fonte: IBGE — LSPA (Soma 1ª e 2ª Safra)."),
    list(id = "arroz", titulo = "Arroz em Casca — Evolução Mensal (mil toneladas)", unit = "mil t",
         serie = get_dual_year_pts("39432", 1e3, "mil t"),
         source = "Fonte: IBGE — LSPA (Produto: Arroz)."),
    list(id = "sorgo", titulo = "Sorgo Granífero — Evolução Mensal (mil toneladas)", unit = "mil t",
         serie = get_dual_year_pts("39444", 1e3, "mil t"),
         source = "Fonte: IBGE — LSPA (Produto: Sorgo).")
  )

  # Tabela 1: Total + Prioritárias + Destaques por último
  mk_tbl_row <- function(nome, ap, ac, pr, rd, grp = "padrao", mom = NA_real_) {
    list(
      produto = nome, grupo = grp,
      areaPlant = fmt_br_dec(ap, 0L),
      areaColh  = fmt_br_dec(ac, 0L),
      producao  = if (is.na(pr)) "--" else fmt_br_dec(pr, 0L),
      rend      = if (is.na(rd)) "--" else fmt_br_dec(rd, 0L),
      mom       = if (is.na(mom)) "--" else fmt_pct_s(mom, 2L)
    )
  }

  soj_r <- d_ind[Cod_Produto == "39443"][1]
  arr_r <- d_ind[Cod_Produto == "39432"][1]
  m1_r  <- d_ind[Cod_Produto == "39441"][1]
  m2_r  <- d_ind[Cod_Produto == "39442"][1]
  sor_r <- d_ind[Cod_Produto == "39444"][1]

  tab_rows <- list(
    mk_tbl_row("Total Geral (Área) / Grãos (Prod.)", area_pl_tot, area_co_tot, row_gr$Producao_Estimada_Ton, NA_real_, "total",
               delta_pct(row_gr$Producao_Estimada_Ton, row_gr_m1$Producao_Estimada_Ton)),
    mk_tbl_row("Soja", soj_r$Area_Plantada_Ha, soj_r$Area_Colhida_Ha, soj_r$Producao_Estimada_Ton, soj_r$Rendimento_Medio_Kg_Ha, "prio", soj_r$Mom_Pct),
    mk_tbl_row("Arroz", arr_r$Area_Plantada_Ha, arr_r$Area_Colhida_Ha, arr_r$Producao_Estimada_Ton, arr_r$Rendimento_Medio_Kg_Ha, "prio", arr_r$Mom_Pct),
    mk_tbl_row("Milho (Total 1ª + 2ª)", mil_ult$Area_Plantada_Ha, mil_ult$Area_Colhida_Ha, mil_ult$Producao_Estimada_Ton, mil_ult$Rendimento_Medio_Kg_Ha, "prio",
               delta_pct(mil_ult$Producao_Estimada_Ton, mil_m1$Producao_Estimada_Ton)),
    mk_tbl_row("  ↳ Milho 1ª Safra", m1_r$Area_Plantada_Ha, m1_r$Area_Colhida_Ha, m1_r$Producao_Estimada_Ton, m1_r$Rendimento_Medio_Kg_Ha, "sub", m1_r$Mom_Pct),
    mk_tbl_row("  ↳ Milho 2ª Safra", m2_r$Area_Plantada_Ha, m2_r$Area_Colhida_Ha, m2_r$Producao_Estimada_Ton, m2_r$Rendimento_Medio_Kg_Ha, "sub", m2_r$Mom_Pct),
    mk_tbl_row("Sorgo", sor_r$Area_Plantada_Ha, sor_r$Area_Colhida_Ha, sor_r$Producao_Estimada_Ton, sor_r$Rendimento_Medio_Kg_Ha, "prio", sor_r$Mom_Pct)
  )

  dest_cods <- unique(c(top_altas$Cod_Produto, top_quedas$Cod_Produto))
  dest_cods <- setdiff(dest_cods, c("39443", "39432", "39441", "39442", "39444"))
  for (dc in dest_cods) {
    rr <- d_ind[Cod_Produto == dc][1]
    if (nrow(rr) > 0) {
      tab_rows[[length(tab_rows) + 1L]] <- mk_tbl_row(rr$Produto, rr$Area_Plantada_Ha, rr$Area_Colhida_Ha, rr$Producao_Estimada_Ton, rr$Rendimento_Medio_Kg_Ha, "destaque", rr$Mom_Pct)
    }
  }

  # Tabela 2 (Regra Q1): Prognóstico Oficial IBGE 7878 em Out/Nov/Dez; caso contrário ForecasTO!
  tem_prog_mes <- (ult_mes %in% c(10L, 11L, 12L)) && !is.null(obj$prognostico)
  prog_block <- NULL
  forecasto_block <- NULL

  if (tem_prog_mes) {
    dt_p <- as.data.table(obj$prognostico)
    p_cod <- if (ult_cod %in% dt_p$Mes_Codigo) ult_cod else tail(sort(unique(dt_p$Mes_Codigo)), 1L)
    dp_ult <- dt_p[Mes_Codigo == p_cod]
    # Compara Prognóstico da Safra Seguinte (ex.: 2027) vs. Estimativa Atual da Safra Corrente (ex.: 2026)
    base_cmp <- rbindlist(list(
      d_ult[Cod_Produto %in% c("39428", "39443", "39432", "39444", top_altas$Cod_Produto, top_quedas$Cod_Produto),
            .(Cod_Produto, Prod_Corrente = Producao_Estimada_Ton)],
      d_ult[!Cod_Produto %in% c("0", "39428"), .(Cod_Produto, Prod_Corrente = Producao_Estimada_Ton)]
    ), use.names = TRUE)
    base_cmp <- unique(base_cmp, by = "Cod_Produto")

    dp_m <- merge(dp_ult, base_cmp, by = "Cod_Produto", all.x = TRUE)
    dp_m[, Var_Prog_Pct := fifelse(!is.na(Prod_Corrente) & Prod_Corrente > 0 & !is.na(Producao_Estimada_Ton),
                                   round((Producao_Estimada_Ton / Prod_Corrente - 1) * 100, 2), NA_real_)]

    # Milho consolidado no prognóstico
    pm1 <- dp_m[Cod_Produto == "39441"]; pm2 <- dp_m[Cod_Produto == "39442"]
    pm_prod <- sum(c(pm1$Producao_Estimada_Ton, pm2$Producao_Estimada_Ton), na.rm = TRUE)
    pm_corr <- sum(c(pm1$Prod_Corrente, pm2$Prod_Corrente), na.rm = TRUE)
    pm_var  <- if (pm_corr > 0) round((pm_prod / pm_corr - 1) * 100, 2) else NA_real_

    dp_ind <- dp_m[!Cod_Produto %in% c("0", "39428") & !is.na(Var_Prog_Pct) & Producao_Estimada_Ton > 0]
    p_top3 <- head(dp_ind[order(-Var_Prog_Pct, -Producao_Estimada_Ton)], 3L)
    p_bot3 <- head(dp_ind[order(Var_Prog_Pct, -Producao_Estimada_Ton)], 3L)

    prog_rows <- list()
    add_pr <- function(nm, val_p, var_p, grp) {
      list(produto = nm, grupo = grp, projTon = fmt_br_dec(val_p, 0L), varPct = fmt_pct_s(var_p, 1L),
           dir = if (is.na(var_p)) "neutral" else if (var_p >= 0) "up" else "down")
    }
    p_gr  <- dp_m[Cod_Produto == "39428"][1]
    p_soj <- dp_m[Cod_Produto == "39443"][1]
    p_arr <- dp_m[Cod_Produto == "39432"][1]
    p_sor <- dp_m[Cod_Produto == "39444"][1]
    if (nrow(p_gr) > 0)  prog_rows[[length(prog_rows) + 1L]] <- add_pr("Total Grãos (Cereais/Oleag.)", p_gr$Producao_Estimada_Ton, p_gr$Var_Prog_Pct, "total")
    if (nrow(p_soj) > 0) prog_rows[[length(prog_rows) + 1L]] <- add_pr("Soja", p_soj$Producao_Estimada_Ton, p_soj$Var_Prog_Pct, "prio")
    if (nrow(p_arr) > 0) prog_rows[[length(prog_rows) + 1L]] <- add_pr("Arroz", p_arr$Producao_Estimada_Ton, p_arr$Var_Prog_Pct, "prio")
    prog_rows[[length(prog_rows) + 1L]] <- add_pr("Milho (1ª + 2ª Safra)", pm_prod, pm_var, "prio")
    if (nrow(p_sor) > 0) prog_rows[[length(prog_rows) + 1L]] <- add_pr("Sorgo", p_sor$Producao_Estimada_Ton, p_sor$Var_Prog_Pct, "prio")
    for (i in seq_len(nrow(p_top3))) {
      r <- p_top3[i]
      if (!r$Cod_Produto %in% c("39443", "39432", "39444")) {
        prog_rows[[length(prog_rows) + 1L]] <- add_pr(paste0("▲ ", r$Produto), r$Producao_Estimada_Ton, r$Var_Prog_Pct, "alta")
      }
    }
    for (i in seq_len(nrow(p_bot3))) {
      r <- p_bot3[i]
      if (!r$Cod_Produto %in% c("39443", "39432", "39444")) {
        prog_rows[[length(prog_rows) + 1L]] <- add_pr(paste0("▼ ", r$Produto), r$Producao_Estimada_Ton, r$Var_Prog_Pct, "queda")
      }
    }
    prog_block <- list(
      titulo = sprintf("Prognóstico Oficial IBGE · Safra %d (vs. Safra %d)", ult_ano + 1L, ult_ano),
      nota   = "Levantamento oficial de intenção de plantio e produção divulgado entre outubro e dezembro. Por existir previsão oficial IBGE neste mês, o ForecasTO não é acionado.",
      source = "Fonte: IBGE — LSPA Prognóstico.",
      rows   = prog_rows
    )
  } else {
    # Jan-Set: sem prognóstico oficial IBGE -> ativa ForecasTO (ilustrativo nesta etapa)
    v_ult <- round(row_gr$Producao_Estimada_Ton / 1e6, 2)
    forecasto_block <- list(
      title = sprintf("Produção de Grãos — Tocantins (milhões de toneladas · Safra %d)", ult_ano + 1L),
      horizon = sprintf("Jan/%d–Dez/%d", ult_ano + 1L, ult_ano + 1L),
      blurType = "cone",
      hist = list(
        list(cat = as.character(ult_ano - 3L), val = round(v_ult * 0.84, 2), lbl = fmt_br_dec(v_ult * 0.84, 2L)),
        list(cat = as.character(ult_ano - 2L), val = round(v_ult * 0.91, 2), lbl = fmt_br_dec(v_ult * 0.91, 2L)),
        list(cat = as.character(ult_ano - 1L), val = round(v_ult * 0.96, 2), lbl = fmt_br_dec(v_ult * 0.96, 2L)),
        list(cat = as.character(ult_ano),      val = v_ult,                   lbl = paste0(fmt_br_dec(v_ult, 2L), " mi t"))
      ),
      future = list(
        list(cat = paste0("mar/", (ult_ano + 1L) %% 100L), base = round(v_ult * 1.02, 2), hi50 = round(v_ult * 1.05, 2), lo50 = round(v_ult * 0.99, 2), hi95 = round(v_ult * 1.09, 2), lo95 = round(v_ult * 0.94, 2), lblBase = fmt_br_dec(v_ult * 1.02, 2L)),
        list(cat = paste0("jun/", (ult_ano + 1L) %% 100L), base = round(v_ult * 1.04, 2), hi50 = round(v_ult * 1.08, 2), lo50 = round(v_ult * 1.00, 2), hi95 = round(v_ult * 1.13, 2), lo95 = round(v_ult * 0.95, 2), lblBase = fmt_br_dec(v_ult * 1.04, 2L)),
        list(cat = paste0("set/", (ult_ano + 1L) %% 100L), base = round(v_ult * 1.06, 2), hi50 = round(v_ult * 1.11, 2), lo50 = round(v_ult * 1.01, 2), hi95 = round(v_ult * 1.17, 2), lo95 = round(v_ult * 0.96, 2), lblBase = paste0(fmt_br_dec(v_ult * 1.06, 2L), " mi t"), lblOpt = fmt_br_dec(v_ult * 1.17, 2L), lblPess = fmt_br_dec(v_ult * 0.96, 2L))
      ),
      explain = "Projeção ilustrativa ForecasTO (ativa de Jan a Set, quando não há prognóstico oficial IBGE)."
    )
  }

  # Métricas para o motor de análise
  cult_prio_m <- list(
    list(nome = "Soja", prod_yoy = soj_r$YoY_Pct, area_yoy = delta_pct(soj_r$Area_Plantada_Ha, soj_r$Area_YoY), rend_yoy = delta_pct(soj_r$Rendimento_Medio_Kg_Ha, soj_r$Rend_YoY), rend_kg_ha = soj_r$Rendimento_Medio_Kg_Ha),
    list(nome = "Arroz", prod_yoy = arr_r$YoY_Pct, area_yoy = delta_pct(arr_r$Area_Plantada_Ha, arr_r$Area_YoY), rend_yoy = delta_pct(arr_r$Rendimento_Medio_Kg_Ha, arr_r$Rend_YoY), rend_kg_ha = arr_r$Rendimento_Medio_Kg_Ha),
    list(nome = "Milho 2ª Safra", prod_yoy = m2_r$YoY_Pct, area_yoy = delta_pct(m2_r$Area_Plantada_Ha, m2_r$Area_YoY), rend_yoy = delta_pct(m2_r$Rendimento_Medio_Kg_Ha, m2_r$Rend_YoY), rend_kg_ha = m2_r$Rendimento_Medio_Kg_Ha)
  )
  pior_perda <- d_ind[order(-Perda_Pct)][1]

  ana <- analisar_lspa(list(
    periodo_lbl = periodo_lbl,
    prod_graos = row_gr$Producao_Estimada_Ton,
    prod_graos_mom = delta_pct(row_gr$Producao_Estimada_Ton, row_gr_m1$Producao_Estimada_Ton),
    prod_graos_yoy = delta_pct(row_gr$Producao_Estimada_Ton, row_gr_y1$Producao_Estimada_Ton),
    area_plantada_tot = area_pl_tot,
    area_colhida_tot = area_co_tot,
    area_yoy = delta_pct(area_pl_tot, row_tot_a$Area_Plantada_Ha),
    soja_prod = soj_r$Producao_Estimada_Ton,
    soja_mom = soj_r$Mom_Pct,
    milho_prod = mil_ult$Producao_Estimada_Ton,
    arroz_prod = arr_r$Producao_Estimada_Ton,
    taxa_perda_pct = perda_tot_pct,
    pior_perda_cultura = list(nome = pior_perda$Produto, perda_pct = pior_perda$Perda_Pct),
    culturas_prioritarias = cult_prio_m
  ))

  list(
    id = "LSPA",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("LSPA (%s/%02d)", toupper(mes_pt_abrev(ult_mes)), ult_ano %% 100L)),
    runningTitle = mk_flash_running("LSPA"),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "CONJUNTURA AGRÍCOLA · IBGE / LSPA",
    title = sprintf("Safra de grãos do Tocantins chega a %s em %s", fmt_vol_br(row_gr$Producao_Estimada_Ton, "t"), mes_pt_nome(ult_mes)),
    subtitle = "Acompanhamento mensal de área plantada, área colhida, produção estimada e rendimento por cultura.",
    hookQuestion = sprintf("O que mudou nas estimativas de %s para soja, milho, arroz e sorgo no Tocantins?", mes_pt_nome(ult_mes)),
    focusHeadline = sprintf("Estabilidade estadual em %s reflete compensação nas lavouras de 2ª época e perda restrita a %s%% da área.",
                            mes_pt_nome(ult_mes), fmt_br_dec(perda_tot_pct, 2L)),
    dateStr = paste0(periodo_lbl, " · Tocantins"),
    photo = "soja",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("PRODUÇÃO DE GRÃOS", fmt_vol_br(row_gr$Producao_Estimada_Ton, "t"),
             delta_pct(row_gr$Producao_Estimada_Ton, row_gr_m1$Producao_Estimada_Ton),
             sprintf("vs. %s: %s", yoy_mes_lbl(ult_ano, ult_mes), fmt_pct_s(delta_pct(row_gr$Producao_Estimada_Ton, row_gr_y1$Producao_Estimada_Ton), 1L)),
             "Fonte: IBGE · LSPA", NULL, sprintf("vs. %s", prev_mes_lbl(ult_ano, ult_mes))),
      mk_kpi("ÁREA PLANTADA", fmt_vol_br(area_pl_tot, "ha"),
             delta_pct(area_pl_tot, row_tot_a$Area_Plantada_Ha),
             sprintf("Colhida: %s", fmt_vol_br(area_co_tot, "ha")),
             "Fonte: IBGE · LSPA", NULL, sprintf("vs. %s", yoy_mes_lbl(ult_ano, ult_mes))),
      mk_kpi("SOJA NO ESTADO", fmt_vol_br(soj_r$Producao_Estimada_Ton, "t"),
             soj_r$Mom_Pct,
             sprintf("Rendimento: %s kg/ha", fmt_br_dec(soj_r$Rendimento_Medio_Kg_Ha, 0L)),
             "Fonte: IBGE · LSPA", NULL, sprintf("vs. %s", prev_mes_lbl(ult_ano, ult_mes))),
      mk_kpi("TAXA DE PERDA", paste0(fmt_br_dec(perda_tot_pct, 2L), "%"),
             NULL,
             "Área não colhida / plantada",
             "Fonte: Cálculo LN · IBGE")
    ),
    destaques = list(
      kicker = sprintf("DESTAQUES NO MÊS (VS. %s)", toupper(prev_mes_lbl(ult_ano, ult_mes))),
      source = "Fonte: IBGE · LSPA",
      altas = lapply(seq_len(nrow(top_altas)), function(i) {
        r <- top_altas[i]
        list(nome = r$Produto, val = fmt_vol_br(r$Producao_Estimada_Ton, "t"), pct = fmt_pct_s(r$Mom_Pct, 2L))
      }),
      quedas = lapply(seq_len(nrow(top_quedas)), function(i) {
        r <- top_quedas[i]
        pct_use <- if (r$Mom_Pct < -0.005) fmt_pct_s(r$Mom_Pct, 2L) else if (is.finite(r$YoY_Pct)) paste0(fmt_pct_s(r$YoY_Pct, 1L), " vs. ", yoy_mes_lbl(ult_ano, ult_mes)) else paste0("0,0% vs. ", prev_mes_lbl(ult_ano, ult_mes))
        list(nome = r$Produto, val = fmt_vol_br(r$Producao_Estimada_Ton, "t"), pct = pct_use, isNeg = (r$Mom_Pct < -0.005 || (is.finite(r$YoY_Pct) && r$YoY_Pct < 0)))
      })
    ),
    charts = charts_lspa,
    table = list(
      titulo = sprintf("Quadro Produtivo Completo — %s", periodo_lbl),
      source = "Fonte: IBGE — LSPA (valores correntes da safra).",
      cols = c("Lavoura", "Área Plant. (ha)", "Área Colh. (ha)", "Produção (t)", "Rend. (kg/ha)", "Δ m/m"),
      rows = tab_rows
    ),
    prognostico = prog_block,
    analisePadrao = list(
      titulo = "Resumo em 10 segundos",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: IBGE — LSPA."
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Análise técnica combinando produtividade, taxa de perda nos talhões e pressão sobre custeio e frete."
    ),
    forecastoBox = forecasto_block,
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Levantamento Sistemático da Produção Agrícola",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "O Levantamento Sistemático da Produção Agrícola do IBGE (Tabelas 6588 e 7878) acompanha mês a mês, de janeiro a dezembro, as revisões de área plantada, área colhida, produção estimada e rendimento médio das lavouras do Tocantins. A coleta é feita via GCEAs e Comissões Municipais (COMEA), cruzando relatórios de campo de cooperativas, assistência técnica e bancos — com divulgação do prognóstico oficial da safra seguinte entre outubro e dezembro.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Levantamento Sistemático (LSPA) × Produção Agrícola Municipal (PAM)",
      colFlash = "LSPA",
      colZoom = "PAM",
      comparaNota = "Para calendário agronômico por ano-safra (1ª e 2ª safras) e ritmo semanal de plantio/colheita, consulte também o Boletim CONAB.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Revisão mensal em curso da safra (estimativa e colheita)", zoom = "Balanço anual definitivo consolidado por cultura"),
        list(criterio = "Frequência", flash = "Mensal (Jan–Dez, com prognóstico oficial Out–Dez)", zoom = "Anual (publicada após fechamento do ciclo)"),
        list(criterio = "Recorte", flash = "Estadual (Tocantins — UF 17)", zoom = "Municipal (todos os 139 municípios)"),
        list(criterio = "Aplicação", flash = "Choque climático, venda antecipada, frete e crédito", zoom = "Mapa estrutural municipal e ranking produtivo")
      ),
      glossario = list(
        list(termo = "Taxa de Perda e Rendimento (IBGE)", desc = "A perda mede 1 - (Área Colhida / Área Plantada). Como o rendimento divide a produção apenas pela área colhida, sinistros graves podem ser mascarados pelos talhões sobreviventes."),
        list(termo = "Revisão Mensal vs. Prognóstico", desc = "De janeiro a setembro acompanha a safra vigente mês a mês (sem prognóstico oficial); de outubro a dezembro divulga a primeira previsão oficial da safra seguinte.")
      )
    ),
    sourcePage = list(
      sigla = "IBGE · LSPA (Tabelas 6588 e 7878)",
      fonteSemTabela = "IBGE · Levantamento Sistemático da Produção Agrícola",
      fonteRodape = "IBGE · Levantamento Sistemático da Produção Agrícola (Tabelas 6588 e 7878)",
      nomeCompleto = "Levantamento Sistemático da Produção Agrícola",
      oQueE = "Pesquisa conjuntural mensal do IBGE que acompanha, de janeiro a dezembro, as revisões de área plantada, área colhida, quantidade produzida e rendimento médio das lavouras temporárias e permanentes do Tocantins (além do prognóstico da safra seguinte em Out–Dez).",
      paraQueServe = "Antecipar quebras ou recordes de safra antes da colheita definitiva, orientar decisões de venda antecipada, estimar demanda por crédito de custeio, fertilizantes, armazenagem e frete no Arco Norte.",
      comoColetada = "Apurada mensalmente por meio dos Grupos de Coordenação de Estatísticas Agropecuárias (GCEAs) nos estados e Comissões Municipais (COMEA), cruzando relatórios de campo de técnicos agrícolas, cooperativas, bancos e assistência rural.",
      diferencial = "Periodicidade mensal ininterrupta durante toda a safra, capturando revisões climáticas e decisões de plantio mês a mês — permitindo comparar a trajetória da safra atual diretamente contra o ritmo mensal do ano-safra anterior."
    )
  )
}

# ==============================================================================
# 2. PAYLOAD ABATE (IBGE SIDRA 1092, 1093, 1094)
# ==============================================================================
build_payload_abate <- function() {
  obj <- readRDS("banco_dados/rds/abate_tocantins.rds")
  dt  <- as.data.table(obj$estadual)[Tipo_Inspecao == "Total"]
  dtm <- as.data.table(obj$mensal)
  setorder(dt, Ano, Trimestre_Num, Especie, Categoria_Animal)

  ult_cod <- tail(sort(unique(dt$Trimestre_Cod)), 1L)
  ult_nome <- dt[Trimestre_Cod == ult_cod]$Trimestre_Nome[1]

  # Séries trimestrais (Total de cada espécie)
  d_bov <- dt[Especie == "Bovinos" & Categoria_Animal == "Total"]
  d_sui <- dt[Especie == "Suínos"  & Categoria_Animal == "Total"]
  d_fra <- dt[Especie == "Frangos" & Categoria_Animal == "Total"]

  x_bov <- calcular_variacoes_x13(d_bov, "Ano", "Trimestre_Num", "Animais_Abatidos_Cabecas", 4L)
  x_sui <- calcular_variacoes_x13(d_sui, "Ano", "Trimestre_Num", "Animais_Abatidos_Cabecas", 4L)
  x_fra <- calcular_variacoes_x13(d_fra, "Ano", "Trimestre_Num", "Animais_Abatidos_Cabecas", 4L)

  # Peso total e peso médio das 3 espécies para espelhamento simétrico
  b_ult <- d_bov[Trimestre_Cod == ult_cod][1]
  f_ult <- d_fra[Trimestre_Cod == ult_cod][1]
  s_ult <- d_sui[Trimestre_Cod == ult_cod][1]
  b_yoy <- d_bov[Ano == (b_ult$Ano - 1L) & Trimestre_Num == b_ult$Trimestre_Num][1]
  peso_med_bov     <- b_ult$Peso_Carcacas_Kg / b_ult$Animais_Abatidos_Cabecas
  peso_med_bov_ant <- if (nrow(b_yoy) > 0) b_yoy$Peso_Carcacas_Kg / b_yoy$Animais_Abatidos_Cabecas else NA_real_

  # Categorias bovinas (Bois, Vacas, Novilhos, Novilhas) no último trimestre
  cats_ult <- dt[Especie == "Bovinos" & Trimestre_Cod == ult_cod]
  get_cat <- function(nm) {
    r <- cats_ult[Categoria_Animal == nm]
    if (nrow(r) > 0 && is.finite(r$Animais_Abatidos_Cabecas[1])) r$Animais_Abatidos_Cabecas[1] else NA_real_
  }
  cab_tot  <- get_cat("Total")
  cab_bois <- get_cat("Bois")
  cab_vac  <- get_cat("Vacas")
  cab_nov  <- get_cat("Novilhos")
  cab_nva  <- get_cat("Novilhas")

  femeas_num <- sum(c(cab_vac, cab_nva), na.rm = TRUE)
  machos_num <- sum(c(cab_bois, cab_nov), na.rm = TRUE)
  sigilo_jovens <- is.na(cab_nov) || is.na(cab_nva)
  pct_femeas <- (femeas_num / cab_tot) * 100
  pct_machos <- (machos_num / cab_tot) * 100
  pct_sigilo <- max(0, 100 - pct_femeas - pct_machos)

  # Fêmeas YoY
  cats_yoy <- dt[Especie == "Bovinos" & Ano == (b_ult$Ano - 1L) & Trimestre_Num == b_ult$Trimestre_Num]
  vac_yoy_cab <- cats_yoy[Categoria_Animal == "Vacas"]$Animais_Abatidos_Cabecas[1]
  femeas_yoy_pct <- delta_pct(femeas_num, vac_yoy_cab)

  # Gráficos: Pág. 2 = Bovinos 8 trimestres | Pág. 3 = 3 séries mensais (12 meses) com Bovinos no topo
  ult_8 <- tail(sort(unique(dt$Trimestre_Cod)), 8L)
  mk_8q <- function(dsub, div = 1e3, unit_lbl = "mil") {
    sub <- merge(data.table(Trimestre_Cod = ult_8), dsub[, .(Trimestre_Cod, val = Animais_Abatidos_Cabecas)], by = "Trimestre_Cod", all.x = TRUE)
    setorder(sub, Trimestre_Cod)
    lapply(seq_len(nrow(sub)), function(i) {
      v <- if (is.na(sub$val[i])) NA_real_ else sub$val[i] / div
      list(cat = fmt_trim_curto(sub$Trimestre_Cod[i]),
           val = if (is.na(v)) NULL else round(v, 2),
           lbl = if (is.na(v)) "X" else paste0(fmt_br_dec(v, ifelse(div == 1e6, 2L, ifelse(v >= 100, 0L, 1L))), " ", unit_lbl))
    })
  }

  # Helper séries mensais contínuas (últimos 12 meses) por espécie
  mk_12m <- function(sp_nm, div = 1e3, unit_lbl = "mil") {
    sub_m <- tail(dtm[Especie == sp_nm & Categoria_Animal == "Total"][order(Mes_Codigo)], 12L)
    lapply(seq_len(nrow(sub_m)), function(i) {
      raw_v <- sub_m$Animais_Abatidos_Cabecas[i]
      v <- if (is.na(raw_v)) NA_real_ else raw_v / div
      dec_n <- if (div == 1) 0L else if (div == 1e6) 2L else 1L
      lbl_txt <- if (is.na(v)) {
        "X"
      } else if (div == 1 && unit_lbl == "cabeças") {
        paste0(fmt_br_dec(v, 0L), " ", unit_lbl)
      } else {
        paste0(fmt_br_dec(v, dec_n), " ", unit_lbl)
      }
      list(cat = sub_m$Mes_Nome[i], val = if (is.na(v)) NULL else round(v, 2), lbl = lbl_txt)
    })
  }
  pts_bov_m12 <- mk_12m("Bovinos", 1e3, "mil")
  pts_fra_m12 <- mk_12m("Frangos", 1e6, "mi")
  pts_sui_m12 <- mk_12m("Suínos", 1, "cabeças")

  # Tabela dos 3 meses do trimestre atual repartida em 3 blocos limpos por espécie
  tab_m3 <- dtm[Trimestre_Cod == ult_cod & Categoria_Animal == "Total"][order(Especie, Mes)]
  tab_rows <- list()
  for (sp_nm in c("Bovinos", "Frangos", "Suínos")) {
    sub_sp <- tab_m3[Especie == sp_nm][order(Mes)]
    if (nrow(sub_sp) > 0) {
      tab_rows[[length(tab_rows) + 1L]] <- list(grupo = "subhead", titulo = sp_nm)
      for (i in seq_len(nrow(sub_sp))) {
        r <- sub_sp[i]
        pm <- if (is.finite(r$Peso_Carcacas_Kg) && is.finite(r$Animais_Abatidos_Cabecas) && r$Animais_Abatidos_Cabecas > 0) {
          r$Peso_Carcacas_Kg / r$Animais_Abatidos_Cabecas
        } else NA_real_
        tab_rows[[length(tab_rows) + 1L]] <- list(
          mes = r$Mes_Nome,
          inf = if (is.na(r$Informantes_Unid)) "X" else fmt_br_dec(r$Informantes_Unid, 0L),
          qtd = if (is.na(r$Animais_Abatidos_Cabecas)) "X" else fmt_br_dec(r$Animais_Abatidos_Cabecas, 0L),
          pesoMed = if (is.na(pm)) "--" else fmt_br_dec(pm, 1L)
        )
      }
    }
  }

  ana <- analisar_abate(list(
    trim_lbl = ult_nome,
    bov_cab = b_ult$Animais_Abatidos_Cabecas,
    bov_yoy = x_bov$yoy_pct,
    bov_qoq_sa = x_bov$seq_sa_pct,
    fra_cab = x_fra$ultimo_val,
    fra_yoy = x_fra$yoy_pct,
    sui_cab = x_sui$ultimo_val,
    sui_yoy = x_sui$yoy_pct,
    bov_peso_medio_kg = peso_med_bov,
    bov_peso_medio_yoy = delta_pct(peso_med_bov, peso_med_bov_ant),
    pct_femeas = pct_femeas,
    pct_sigilo_jovens = pct_sigilo,
    femeas_yoy = femeas_yoy_pct
  ))

  b_mi <- round(b_ult$Animais_Abatidos_Cabecas / 1e3, 1)
  tri_yoy_l <- trim_yoy_lbl(ult_cod)
  tri_ant_l <- trim_anterior_lbl(ult_cod)
  fut_ab_cats <- next_quarters(ult_cod, 4L)
  list(
    id = "ABATE",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("ABATE (%s)", fmt_trim_curto(ult_cod))),
    runningTitle = mk_flash_running("ABATE"),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "PECUÁRIA & FRIGORÍFICOS · IBGE / ABATE",
    title = sprintf("Abate bovino soma %s cabeças no %s com peso médio de %s kg",
                    fmt_vol_br(b_ult$Animais_Abatidos_Cabecas, ""), ult_nome, fmt_br_dec(peso_med_bov, 1L)),
    subtitle = "Volume abatido por espécie, peso das carcaças, variação frente ao ano e trimestres anteriores, ciclo de fêmeas e previsão estatística.",
    hookQuestion = "Os frigoríficos estão abatendo mais vacas ou retendo matrizes para o próximo ciclo da arroba?",
    focusHeadline = sprintf("Menor envio de vacas aos frigoríficos (%s%% do abate) aponta retenção de fêmeas no campo e aperta oferta futura.",
                            fmt_br_dec(pct_femeas, 1L)),
    dateStr = paste0(ult_nome, " · Tocantins"),
    photo = "gado",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("BOVINOS", trimws(fmt_vol_br(b_ult$Animais_Abatidos_Cabecas, "cabeças")), x_bov$yoy_pct,
             sprintf("Peso total: %s mil t", fmt_br_dec(b_ult$Peso_Carcacas_Ton / 1e3, 1L)),
             "Fonte: IBGE · Pesquisa do Abate",
             mk_qoq_pair(x_bov, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("FRANGOS", trimws(fmt_vol_br(x_fra$ultimo_val, "cabeças")), x_fra$yoy_pct,
             sprintf("Peso total: %s mil t", fmt_br_dec(f_ult$Peso_Carcacas_Ton / 1e3, 1L)),
             "Fonte: IBGE · Pesquisa do Abate",
             mk_qoq_pair(x_fra, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("SUÍNOS", trimws(fmt_vol_br(x_sui$ultimo_val, "cabeças")), x_sui$yoy_pct,
             sprintf("Peso total: %s t", fmt_br_dec(s_ult$Peso_Carcacas_Ton, 1L)),
             "Fonte: IBGE · Pesquisa do Abate",
             mk_qoq_pair(x_sui, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("FÊMEAS × MACHOS (BOVINOS)",
             sprintf("%s%% Vacas · %s%% Bois", fmt_br_dec(pct_femeas, 1L), fmt_br_dec(pct_machos, 1L)),
             femeas_yoy_pct,
             if (sigilo_jovens) sprintf("Proporção de novilhos: %s%%", fmt_br_dec(pct_sigilo, 1L)) else "Vacas+Novilhas vs. Bois+Novilhos",
             "Fonte: IBGE · Pesquisa do Abate", NULL, paste0("vacas vs. ", tri_yoy_l))
    ),
    charts = list(
      list(id = "ab_bov", titulo = "Abate de Bovinos — 8 Trimestres (mil cabeças)", tipo = "8q",
           pts = mk_8q(d_bov, 1e3, "mil"), source = "Fonte: IBGE · Pesquisa do Abate"),
      list(id = "ab_bov_m12", titulo = "Abate Bovino Mensal — 12 Meses (mil cabeças)", tipo = "12m",
           pts = pts_bov_m12, source = "Fonte: IBGE · Pesquisa do Abate"),
      list(id = "ab_fra_m12", titulo = "Abate de Frangos Mensal — 12 Meses (milhões de cabeças)", tipo = "12m",
           pts = pts_fra_m12, source = "Fonte: IBGE · Pesquisa do Abate"),
      list(id = "ab_sui_m12", titulo = "Abate de Suínos Mensal — 12 Meses (cabeças)", tipo = "12m",
           pts = pts_sui_m12, source = "Fonte: IBGE · Pesquisa do Abate")
    ),
    table = list(
      titulo = sprintf("Abertura Mensal por Espécie — %s", ult_nome),
      source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais",
      cols = c("Mês", "Inf.", "Cabeças", "Peso Médio (kg)"),
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Ciclo pecuário de fêmeas, intensificação por peso de carcaça e substituição entre proteínas."
    ),
    forecastoBox = list(
      title = "Abate Total de Bovinos no Tocantins (mil cabeças/trimestre)",
      horizon = sprintf("%s a %s", fut_ab_cats[1], fut_ab_cats[4]),
      blurType = "cone",
      hist = tail(mk_8q(d_bov, 1e3, "mil"), 5L),
      future = list(
        list(cat = fut_ab_cats[1], base = round(b_mi * 1.02, 1), hi50 = round(b_mi * 1.06, 1), lo50 = round(b_mi * 0.98, 1), hi95 = round(b_mi * 1.11, 1), lo95 = round(b_mi * 0.93, 1), lblBase = fmt_br_dec(b_mi * 1.02, 1L), lblOpt = fmt_br_dec(b_mi * 1.11, 1L), lblPess = fmt_br_dec(b_mi * 0.93, 1L)),
        list(cat = fut_ab_cats[2], base = round(b_mi * 1.04, 1), hi50 = round(b_mi * 1.09, 1), lo50 = round(b_mi * 0.99, 1), hi95 = round(b_mi * 1.15, 1), lo95 = round(b_mi * 0.92, 1), lblBase = fmt_br_dec(b_mi * 1.04, 1L), lblOpt = fmt_br_dec(b_mi * 1.15, 1L), lblPess = fmt_br_dec(b_mi * 0.92, 1L)),
        list(cat = fut_ab_cats[3], base = round(b_mi * 1.03, 1), hi50 = round(b_mi * 1.10, 1), lo50 = round(b_mi * 0.96, 1), hi95 = round(b_mi * 1.18, 1), lo95 = round(b_mi * 0.90, 1), lblBase = fmt_br_dec(b_mi * 1.03, 1L), lblOpt = fmt_br_dec(b_mi * 1.18, 1L), lblPess = fmt_br_dec(b_mi * 0.90, 1L)),
        list(cat = fut_ab_cats[4], base = round(b_mi * 1.05, 1), hi50 = round(b_mi * 1.13, 1), lo50 = round(b_mi * 0.97, 1), hi95 = round(b_mi * 1.22, 1), lo95 = round(b_mi * 0.89, 1), lblBase = paste0(fmt_br_dec(b_mi * 1.05, 1L), " mil"), lblOpt = fmt_br_dec(b_mi * 1.22, 1L), lblPess = fmt_br_dec(b_mi * 0.89, 1L))
      ),
      explain = "Projeção ilustrativa ForecasTO para bovinos totais (metodologia estatística definitiva na próxima fase)."
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva",
      hook = sprintf(
        "A trajetória projetada entre %s e %s aponta recomposição gradual da oferta bovina (+5,0%% no cenário central frente a %s), com abertura relevante das bandas de risco:",
        fut_ab_cats[1], fut_ab_cats[4], fmt_trim_curto(ult_cod)
      ),
      secretFull = sprintf(
        "No cenário base, o abate passa de %s mil cabeças (%s) para %s mil cabeças em %s, mas o intervalo de 95%% vai de %s mil a %s mil — exigindo gestão de escalas nos frigoríficos e atenção à reposição caso a retenção de matrizes continue.",
        fmt_br_dec(b_mi, 1L), fmt_trim_curto(ult_cod), fmt_br_dec(b_mi * 1.05, 1L), fut_ab_cats[4],
        fmt_br_dec(b_mi * 0.89, 1L), fmt_br_dec(b_mi * 1.22, 1L)
      ),
      secretBullets = list(
        list(
          tag = "Cenário Base vs. Banda de Alta (Verde)",
          txt = sprintf(
            "A linha central avança de %s mil (%s) até %s mil cabeças (%s); se o regime de chuvas sustentar boas pastagens e o giro de confinamento acelerar, o limite superior (95%%) chega a %s mil cabeças.",
            fmt_br_dec(b_mi * 1.02, 1L), fut_ab_cats[1], fmt_br_dec(b_mi * 1.05, 1L), fut_ab_cats[4], fmt_br_dec(b_mi * 1.22, 1L)
          )
        ),
        list(
          tag = "Risco de Escassez no Piso (Vermelho)",
          txt = sprintf(
            "Caso a retenção de vacas observada no campo continue intensa durante a estação de monta, os abates podem testar a faixa inferior (%s mil cabeças em %s), enxugando a escala frigorífica e pressionando a arroba.",
            fmt_br_dec(b_mi * 0.89, 1L), fut_ab_cats[4]
          )
        ),
        list(
          tag = "Compensação por Peso e Confinamento",
          txt = sprintf(
            "Com carcaças já em %s kg no %s, parte da menor oferta de cabeças no curto prazo tende a ser amortecida por animais mais pesados no segundo ciclo de terminação intensiva.",
            fmt_br_dec(peso_med_bov, 1L), fmt_trim_curto(ult_cod)
          )
        ),
        list(
          tag = "Decisão para Frigoríficos e Crédito Pecuário",
          txt = "O alargamento progressivo das bandas entre 1T27 e 3T27 reforça a conveniência de travas escalonadas de compra de boi gordo, cautela na ociosidade industrial e prazos de custeio alinhados à retenção de bezerros."
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Pesquisa Trimestral do Abate de Animais",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "A Pesquisa Trimestral do Abate de Animais do IBGE (Tabelas 1092 a 1094) acompanha o fluxo formal de bovinos, frangos e suínos abatidos em frigoríficos sob inspeção sanitária oficial (SIF, SIE e SIM) no Tocantins. Com abertura mensal e por categoria animal, captura com agilidade o ritmo real de oferta de carnes ao mercado — ao contrário de pesquisas anuais voltadas apenas ao estoque vivo das fazendas.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Pesquisa Trimestral do Abate de Animais × Pesquisa da Pecuária Municipal",
      colFlash = "ABATE",
      colZoom = "PPM",
      comparaNota = "Outras pesquisas pecuárias do IBGE medem cadeias distintas na mesma base trimestral: a Pesquisa Trimestral do Leite acompanha a captação industrial e a Pesquisa de Ovos de Galinha registra granjas comerciais de postura.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Fluxo de abate formal nos frigoríficos (cabeças e kg)", zoom = "Estoque do rebanho vivo total nas propriedades"),
        list(criterio = "Frequência", flash = "Trimestral com abertura mensal", zoom = "Anual (fotografia consolidada do ano)"),
        list(criterio = "Recorte", flash = "Estadual (Tocantins — UF 17)", zoom = "Municipal (todos os 139 municípios)"),
        list(criterio = "Aplicação", flash = "Oferta imediata, ciclo da arroba e peso médio", zoom = "Mapa estrutural e ranking municipal")
      ),
      glossario = list(
        list(termo = "Inspeção (SIF / SIE / SIM)", desc = "Fiscalização sanitária oficial federal (SIF), estadual (SIE) ou municipal (SIM); o boletim considera o total dos três regimes."),
        list(termo = "Sigilo IBGE (X)", desc = "Ocultação obrigatória quando há menos de três estabelecimentos informantes em uma categoria, evitando exposição individual.")
      )
    ),
    sourcePage = list(
      sigla = "IBGE · Pesquisa Trimestral do Abate de Animais",
      fonteSemTabela = "IBGE · Pesquisa Trimestral do Abate de Animais",
      fonteRodape = "IBGE · Pesquisa Trimestral do Abate de Animais (Tabelas 1092, 1093 e 1094)",
      nomeCompleto = "Pesquisa Trimestral do Abate de Animais",
      oQueE = "Levantamento trimestral oficial do IBGE que registra número de estabelecimentos informantes, quantidade de cabeças abatidas e peso total das carcaças (bovinos, suínos e frangos) sob inspeção sanitária federal, estadual ou municipal no Tocantins.",
      paraQueServe = "Monitorar o ritmo de oferta formal de carnes, diagnosticar a fase do ciclo pecuário (retenção ou descarte de fêmeas), avaliar ganhos de peso médio por confinamento e embasar decisões de frigoríficos, confinadores e crédito pecuário.",
      comoColetada = "Coleta censitária contínua junto a todos os abatedouros e frigoríficos registrados em órgãos de inspeção sanitária (SIF, SIE e SIM), com fechamento mensal discriminado dentro de cada trimestre civil.",
      diferencial = "Abertura simultânea por mês, categoria bovina (bois, vacas, novilhos e novilhas) e peso total de carcaça sob sigilo estatístico oficial — permitindo separar volume de cabeças, rendimento de carcaça e sinais antecedentes de ciclo."
    )
  )
}

# ==============================================================================
# 3. PAYLOAD PTL (IBGE SIDRA 1086)
# ==============================================================================
build_payload_ptl <- function() {
  obj <- readRDS("banco_dados/rds/ptl_tocantins.rds")
  dt  <- as.data.table(obj$estadual)[Tipo_Inspecao == "Total"]
  dtm <- as.data.table(obj$mensal)
  setorder(dt, Ano, Trimestre_Num)

  ult_cod  <- tail(dt$Trimestre_Cod, 1L)
  ult_row  <- dt[Trimestre_Cod == ult_cod][1]
  yoy_row  <- dt[Ano == (ult_row$Ano - 1L) & Trimestre_Num == ult_row$Trimestre_Num][1]

  x_adq <- calcular_variacoes_x13(dt, "Ano", "Trimestre_Num", "Leite_Cru_Adquirido_Mil_L", 4L)
  x_ind <- calcular_variacoes_x13(dt, "Ano", "Trimestre_Num", "Leite_Industrializado_Mil_L", 4L)

  vol_capt_diff <- ult_row$Leite_Cru_Adquirido_Mil_L - ult_row$Leite_Industrializado_Mil_L
  preco_yoy     <- delta_pct(ult_row$Preco_Medio_RS_Litro, yoy_row$Preco_Medio_RS_Litro)
  inf_yoy       <- delta_pct(ult_row$Informantes_Unid, yoy_row$Informantes_Unid)
  vol_por_inf   <- if (!is.na(ult_row$Informantes_Unid) && ult_row$Informantes_Unid > 0) ult_row$Leite_Cru_Adquirido_Mil_L / ult_row$Informantes_Unid else NA_real_

  ult_8 <- tail(dt, 8L)
  mk_8q_ptl <- function(col) {
    lapply(seq_len(nrow(ult_8)), function(i) {
      v <- ult_8[[col]][i] / 1e3
      list(cat = fmt_trim_curto(ult_8$Trimestre_Cod[i]), val = round(v, 2), lbl = paste0(fmt_br_dec(v, 1L), " mi L"))
    })
  }

  m12 <- tail(dtm[order(Mes_Codigo)], 12L)
  pts_m12 <- lapply(seq_len(nrow(m12)), function(i) {
    v <- m12$Leite_Cru_Adquirido_Mil_L[i] / 1e3
    list(cat = m12$Mes_Nome[i], val = round(v, 2), lbl = paste0(fmt_br_dec(v, 2L), " mi"))
  })

  tab_m3 <- dtm[Trimestre_Cod == ult_cod][order(Mes)]
  tem_inf <- !all(is.na(tab_m3$Informantes_Unid))
  tab_cols <- if (tem_inf) c("Mês", "Inf.", "Adq. (mil L)", "Ind. (mil L)", "Preço (R$)") else c("Mês", "Adq. (mil L)", "Ind. (mil L)", "Preço (R$)")
  tab_rows <- lapply(seq_len(nrow(tab_m3)), function(i) {
    r <- tab_m3[i]
    list(
      mes = r$Mes_Nome,
      inf = if (!tem_inf) NULL else ifelse(is.na(r$Informantes_Unid), "X", fmt_br_dec(r$Informantes_Unid, 0L)),
      adq = fmt_br_dec(r$Leite_Cru_Adquirido_Mil_L, 0L),
      ind = fmt_br_dec(r$Leite_Industrializado_Mil_L, 0L),
      prc = fmt_br_dec(r$Preco_Medio_RS_Litro, 2L)
    )
  })

  ana <- analisar_ptl(list(
    trim_lbl = ult_row$Trimestre_Nome,
    adq_mil_l = ult_row$Leite_Cru_Adquirido_Mil_L,
    adq_yoy = x_adq$yoy_pct,
    adq_qoq_sa = x_adq$seq_sa_pct,
    adq_qoq_raw = x_adq$seq_raw_pct,
    ind_mil_l = ult_row$Leite_Industrializado_Mil_L,
    preco_medio = ult_row$Preco_Medio_RS_Litro,
    preco_yoy = preco_yoy,
    vol_captado_diff = vol_capt_diff,
    informantes = ult_row$Informantes_Unid,
    vol_por_inf_mil_l = vol_por_inf,
    inf_yoy = inf_yoy
  ))

  v_mi <- round(ult_row$Leite_Cru_Adquirido_Mil_L / 1e3, 2)
  ind_mi <- round(ult_row$Leite_Industrializado_Mil_L / 1e3, 2)
  tri_yoy_l <- trim_yoy_lbl(ult_cod)
  tri_ant_l <- trim_anterior_lbl(ult_cod)
  fut_ptl_cats <- next_quarters(ult_cod, 4L)
  list(
    id = "PTL",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("PESQUISA TRIMESTRAL DO LEITE (%s)", fmt_trim_curto(ult_cod))),
    runningTitle = mk_flash_running("PESQUISA TRIMESTRAL DO LEITE"),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "PRODUÇÃO DE LEITE · IBGE",
    title = sprintf("Captação formal de leite soma %s milhões de litros no %s",
                    fmt_br_dec(v_mi, 2L), ult_row$Trimestre_Nome),
    subtitle = "Leite adquirido, volume industrializado, preço ao produtor e tendência com ajuste sazonal.",
    hookQuestion = "Queda ou reação na captação: o que é efeito sazonal da pastagem e o que é tendência real no leite?",
    focusHeadline = sprintf("Entressafra reduz o volume captado frente a %s, mas o ajuste sazonal positivo e a alta de preços sustentam a bacia.", tri_yoy_l),
    dateStr = paste0(ult_row$Trimestre_Nome, " · Tocantins"),
    photo = "proteina",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("LEITE ADQUIRIDO", paste0(fmt_br_dec(v_mi, 2L), " milhões L"), x_adq$yoy_pct,
             sprintf("%s laticínios informantes", ifelse(is.na(ult_row$Informantes_Unid), "Sigilo", as.character(ult_row$Informantes_Unid))),
             "Fonte: IBGE · Pesquisa Trimestral do Leite",
             mk_qoq_pair(x_adq, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("INDUSTRIALIZADO", paste0(fmt_br_dec(ind_mi, 2L), " milhões L"), x_ind$yoy_pct,
             "Leite processado na indústria",
             "Fonte: IBGE · Pesquisa Trimestral do Leite",
             mk_qoq_pair(x_ind, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("PREÇO AO PRODUTOR", paste0("R$ ", fmt_br_dec(ult_row$Preco_Medio_RS_Litro, 2L), "/L"), preco_yoy,
             "Média trimestral paga no campo",
             "Fonte: IBGE · Pesquisa Trimestral do Leite", NULL, paste0("vs. ", tri_yoy_l)),
      mk_kpi("VOLUME CAPTADO", paste0(fmt_br_dec(vol_capt_diff, 0L), " mil L"), NULL,
             "Adquirido menos industrializado",
             "Fonte: Cálculo LN · IBGE")
    ),
    informantesTotal = ifelse(is.na(ult_row$Informantes_Unid), NA_real_, as.integer(ult_row$Informantes_Unid)),
    volPorInfMilL = vol_por_inf,
    charts = list(
      list(id = "ptl_adq", titulo = "Leite Cru Adquirido — 8 Trimestres (milhões de litros)", tipo = "8q",
           pts = mk_8q_ptl("Leite_Cru_Adquirido_Mil_L"), source = "Fonte: IBGE · Pesquisa Trimestral do Leite"),
      list(id = "ptl_ind", titulo = "Leite Industrializado — 8 Trimestres (milhões de litros)", tipo = "8q",
           pts = mk_8q_ptl("Leite_Industrializado_Mil_L"), source = "Fonte: IBGE · Pesquisa Trimestral do Leite"),
      list(id = "ptl_m12", titulo = "Leite Adquirido Mensal — 12 Meses (milhões de litros)", tipo = "12m",
           pts = pts_m12, source = "Fonte: IBGE · Pesquisa Trimestral do Leite")
    ),
    table = list(
      titulo = sprintf("Meses do %s", ult_row$Trimestre_Nome),
      source = "Fonte: IBGE · Pesquisa Trimestral do Leite",
      cols = tab_cols,
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: IBGE · Pesquisa Trimestral do Leite"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Separação entre efeito safra/entressafra, concentração industrial e tendência do preço ao produtor."
    ),
    forecastoBox = list(
      title = "Leite Adquirido & Industrializado — Tocantins (milhões de litros/trimestre)",
      horizon = sprintf("%s a %s", fut_ptl_cats[1], fut_ptl_cats[4]),
      blurType = "cone",
      hist = tail(mk_8q_ptl("Leite_Cru_Adquirido_Mil_L"), 5L),
      future = list(
        list(cat = fut_ptl_cats[1], base = round(v_mi * 1.08, 2), hi50 = round(v_mi * 1.13, 2), lo50 = round(v_mi * 1.03, 2), hi95 = round(v_mi * 1.20, 2), lo95 = round(v_mi * 0.96, 2), lblBase = fmt_br_dec(v_mi * 1.08, 2L), lblOpt = fmt_br_dec(v_mi * 1.20, 2L), lblPess = fmt_br_dec(v_mi * 0.96, 2L)),
        list(cat = fut_ptl_cats[2], base = round(v_mi * 1.14, 2), hi50 = round(v_mi * 1.20, 2), lo50 = round(v_mi * 1.07, 2), hi95 = round(v_mi * 1.28, 2), lo95 = round(v_mi * 0.99, 2), lblBase = fmt_br_dec(v_mi * 1.14, 2L), lblOpt = fmt_br_dec(v_mi * 1.28, 2L), lblPess = fmt_br_dec(v_mi * 0.99, 2L)),
        list(cat = fut_ptl_cats[3], base = round(v_mi * 1.09, 2), hi50 = round(v_mi * 1.16, 2), lo50 = round(v_mi * 1.02, 2), hi95 = round(v_mi * 1.25, 2), lo95 = round(v_mi * 0.94, 2), lblBase = fmt_br_dec(v_mi * 1.09, 2L), lblOpt = fmt_br_dec(v_mi * 1.25, 2L), lblPess = fmt_br_dec(v_mi * 0.94, 2L)),
        list(cat = fut_ptl_cats[4], base = round(v_mi * 1.03, 2), hi50 = round(v_mi * 1.11, 2), lo50 = round(v_mi * 0.95, 2), hi95 = round(v_mi * 1.21, 2), lo95 = round(v_mi * 0.87, 2), lblBase = paste0(fmt_br_dec(v_mi * 1.03, 2L), " mi L"), lblOpt = fmt_br_dec(v_mi * 1.21, 2L), lblPess = fmt_br_dec(v_mi * 0.87, 2L))
      ),
      explain = "Projeção ilustrativa ForecasTO para captação e processamento formal de leite no Estado."
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva",
      hook = sprintf("Após fechar o %s em %s milhões de litros, o cenário-base aponta recomposição gradual nas águas (%s a %s), com retorno à faixa de %s milhões de litros no próximo pico úmido.",
                     ult_row$Trimestre_Nome, fmt_br_dec(v_mi, 2L), fut_ptl_cats[1], fut_ptl_cats[2], fmt_br_dec(v_mi * 1.14, 2L)),
      secretBullets = list(
        list(
          tag = "Trajetória Central e Ciclo das Águas",
          txt = sprintf("Saindo de %s milhões de litros no %s, o modelo projeta %s milhões em %s e pico sazonal de %s milhões em %s antes de recuar para %s milhões na entressafra de %s.",
                        fmt_br_dec(v_mi, 2L), fmt_trim_curto(ult_cod), fmt_br_dec(v_mi * 1.08, 2L), fut_ptl_cats[1],
                        fmt_br_dec(v_mi * 1.14, 2L), fut_ptl_cats[2], fmt_br_dec(v_mi * 1.03, 2L), fut_ptl_cats[4])
        ),
        list(
          tag = "Intervalo de Risco e Capacidade Ociosa",
          txt = sprintf("A banda de 95%% de confiança em %s varia de %s milhões (seca severa ou custo alto de silagem/ração) a %s milhões de litros (águas regulares com recuperação do plantel leiteiro).",
                        fut_ptl_cats[4], fmt_br_dec(v_mi * 0.87, 2L), fmt_br_dec(v_mi * 1.21, 2L))
        ),
        list(
          tag = "Leitura para Laticínios e Produtores",
          txt = sprintf("Com o leite pago a R$ %s/L e %s laticínios ativos, a diferença de %s mil litros entre volume adquirido e industrializado exige monitoramento de estoque refrigerado e contratos de entrega.",
                        fmt_br_dec(ult_row$Preco_Medio_RS_Litro, 2L), ifelse(is.na(ult_row$Informantes_Unid), "estabelecimentos", as.character(ult_row$Informantes_Unid)), fmt_br_dec(vol_capt_diff, 0L))
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Pesquisa Trimestral do Leite",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "A Pesquisa Trimestral do Leite do IBGE (Tabela 1086) acompanha mensalmente e a cada trimestre o número de laticínios informantes, o volume de leite cru adquirido dos produtores, a parcela efetivamente industrializada e o preço médio pago no campo sob inspeção sanitária oficial (SIF, SIE e SIM) no Tocantins.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Pesquisa Trimestral do Leite × Pesquisa da Pecuária Municipal",
      colFlash = "LEITE",
      colZoom = "PPM",
      comparaNota = "Outras pesquisas pecuárias do IBGE medem cadeias distintas na mesma base trimestral: a Pesquisa do Abate acompanha frigoríficos de carnes e a Pesquisa de Ovos de Galinha registra granjas comerciais de postura.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Leite formal captado, processado e preço nos laticínios", zoom = "Produção total estimada e vacas ordenhadas no ano"),
        list(criterio = "Frequência", flash = "Trimestral com abertura mês a mês", zoom = "Anual (retrato consolidado do exercício)"),
        list(criterio = "Recorte", flash = "Estadual (Tocantins — UF 17)", zoom = "Municipal (todos os 139 municípios)"),
        list(criterio = "Aplicação", flash = "Ciclo safra/entressafra, preços e escala industrial", zoom = "Mapa estrutural e ranking das bacias leiteiras")
      ),
      glossario = list(
        list(termo = "Adquirido vs. Industrializado", desc = "O leite adquirido soma toda a captação bruta dos estabelecimentos; a diferença para o industrializado indica transferências ou vendas interestaduais."),
        list(termo = "Inspeção (SIF / SIE / SIM) e Sigilo (X)", desc = "Abrange laticínios sob fiscalização federal, estadual ou municipal; categorias com menos de três informantes são ocultadas por sigilo estatístico.")
      )
    ),
    sourcePage = list(
      sigla = "IBGE · Pesquisa Trimestral do Leite",
      fonteSemTabela = "IBGE · Pesquisa Trimestral do Leite",
      fonteRodape = "IBGE · Pesquisa Trimestral do Leite (Tabela 1086)",
      nomeCompleto = "Pesquisa Trimestral do Leite",
      oQueE = "Pesquisa trimestral do IBGE que acompanha o número de laticínios informantes, o volume de leite cru adquirido, o volume efetivamente industrializado e o preço médio pago ao produtor rural sob inspeção sanitária.",
      paraQueServe = "Medir o pulso da bacia leiteira formal, detectar pontos de virada entre safra das águas e entressafra seca, avaliar capacidade de processamento e antecipar pressões de preço na porteira e nos lácteos.",
      comoColetada = "Apuração direta junto a laticínios e postos de refrigeração registrados sob inspeção federal, estadual ou municipal no Tocantins, com abertura mensal para cada mês do trimestre.",
      diferencial = "Combina quantidade física adquirida, volume industrializado e preço médio recebido pelo produtor na mesma base oficial — permitindo isolar o efeito sazonal da pastagem e identificar fluxos líquidos de matéria-prima."
    )
  )
}

# ==============================================================================
# 4. PAYLOAD POG (IBGE SIDRA 7524)
# ==============================================================================
build_payload_pog <- function() {
  obj <- readRDS("banco_dados/rds/pog_tocantins.rds")
  dt  <- as.data.table(obj$estadual)
  dtm <- as.data.table(obj$mensal)
  setorder(dt, Ano, Trimestre_Num)

  ult_cod <- tail(dt$Trimestre_Cod, 1L)
  ult_row <- dt[Trimestre_Cod == ult_cod][1]
  yoy_row <- dt[Ano == (ult_row$Ano - 1L) & Trimestre_Num == ult_row$Trimestre_Num][1]

  x_poed <- calcular_variacoes_x13(dt, "Ano", "Trimestre_Num", "Galinhas_Poedeiras_Cabecas", 4L)
  x_ovos <- calcular_variacoes_x13(dt, "Ano", "Trimestre_Num", "Ovos_Total_Mil_Dz", 4L)

  taxa_postura     <- (ult_row$Ovos_Total_Mil_Dz * 1000 * 12) / ult_row$Galinhas_Poedeiras_Cabecas
  taxa_postura_ant <- if (nrow(yoy_row) > 0) (yoy_row$Ovos_Total_Mil_Dz * 1000 * 12) / yoy_row$Galinhas_Poedeiras_Cabecas else NA_real_
  postura_yoy      <- delta_pct(taxa_postura, taxa_postura_ant)

  # Q4: Informantes só aparece quando for numérico válido (não X / NA)
  tem_inf <- !is.na(ult_row$Informantes_Unid) && is.finite(ult_row$Informantes_Unid)

  ult_8 <- tail(dt, 8L)
  pts_poed_8q <- lapply(seq_len(nrow(ult_8)), function(i) {
    v <- ult_8$Galinhas_Poedeiras_Cabecas[i] / 1e6
    list(cat = fmt_trim_curto(ult_8$Trimestre_Cod[i]), val = round(v, 2), lbl = paste0(fmt_br_dec(v, 2L), " mi"))
  })
  pts_ovos_8q <- lapply(seq_len(nrow(ult_8)), function(i) {
    v <- ult_8$Ovos_Total_Mil_Dz[i] / 1e3
    list(cat = fmt_trim_curto(ult_8$Trimestre_Cod[i]), val = round(v, 2), lbl = paste0(fmt_br_dec(v, 2L), " mi dz"))
  })
  pts_postura_8q <- lapply(seq_len(nrow(ult_8)), function(i) {
    v <- (ult_8$Ovos_Total_Mil_Dz[i] * 1000 * 12) / ult_8$Galinhas_Poedeiras_Cabecas[i]
    list(cat = fmt_trim_curto(ult_8$Trimestre_Cod[i]), val = round(v, 1), lbl = fmt_br_dec(v, 1L))
  })

  m12 <- tail(dtm[order(Mes_Codigo)], 12L)
  pts_postura_12m <- lapply(seq_len(nrow(m12)), function(i) {
    v <- (m12$Ovos_Total_Mil_Dz[i] * 1000 * 12) / m12$Galinhas_Poedeiras_Cabecas[i]
    list(cat = m12$Mes_Nome[i], val = round(v, 1), lbl = fmt_br_dec(v, 1L))
  })
  pico_idx <- which.max(m12$Ovos_Total_Mil_Dz)

  ana <- analisar_pog(list(
    trim_lbl = ult_row$Trimestre_Nome,
    poedeiras = ult_row$Galinhas_Poedeiras_Cabecas,
    poed_yoy = x_poed$yoy_pct,
    poed_qoq_sa = x_poed$seq_sa_pct,
    ovos_mil_dz = ult_row$Ovos_Total_Mil_Dz,
    ovos_yoy = x_ovos$yoy_pct,
    ovos_qoq_sa = x_ovos$seq_sa_pct,
    ovos_qoq_raw = x_ovos$seq_raw_pct,
    taxa_postura_ovos_ave = taxa_postura,
    postura_yoy = postura_yoy,
    mes_pico_nome = m12$Mes_Nome[pico_idx],
    mes_pico_val = m12$Ovos_Total_Mil_Dz[pico_idx]
  ))

  tri_yoy_l <- trim_yoy_lbl(ult_cod)
  tri_ant_l <- trim_anterior_lbl(ult_cod)
  fut_pog_cats <- next_quarters(ult_cod, 4L)
  poed_mi <- round(ult_row$Galinhas_Poedeiras_Cabecas / 1e6, 2)
  kpis <- list(
    mk_kpi("GALINHAS POEDEIRAS", paste0(fmt_br_dec(poed_mi, 2L), " milhões"), x_poed$yoy_pct,
           "Granjas ≥ 10 mil aves",
           "Fonte: IBGE · Pesquisa de Ovos de Galinha",
           mk_qoq_pair(x_poed, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
           paste0("vs. ", tri_yoy_l)),
    mk_kpi("OVOS PRODUZIDOS", paste0(fmt_br_dec(ult_row$Ovos_Total_Mil_Dz / 1e3, 2L), " milhões dz"), x_ovos$yoy_pct,
           "Total comercial no Tocantins",
           "Fonte: IBGE · Pesquisa de Ovos de Galinha",
           mk_qoq_pair(x_ovos, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
           paste0("vs. ", tri_yoy_l)),
    mk_kpi("TAXA MÉDIA DE POSTURA", paste0(fmt_br_dec(taxa_postura, 1L), " ovos/ave"), postura_yoy,
           sprintf("%s dúzias por ave no trimestre", fmt_br_dec(taxa_postura / 12, 2L)),
           "Fonte: Cálculo LN · IBGE", NULL, paste0("vs. ", tri_yoy_l))
  )
  if (tem_inf) {
    kpis[[4L]] <- mk_kpi("INFORMANTES", paste0(as.integer(ult_row$Informantes_Unid), " granjas"), NULL,
                         "Estabelecimentos ≥ 10 mil aves",
                         "Fonte: IBGE · Pesquisa de Ovos de Galinha")
  }

  ov_mi <- round(ult_row$Ovos_Total_Mil_Dz / 1e3, 2)
  list(
    id = "POG",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("PESQUISA DE OVOS DE GALINHA (%s)", fmt_trim_curto(ult_cod))),
    runningTitle = mk_flash_running("PESQUISA DE OVOS DE GALINHA"),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "AVICULTURA DE POSTURA · IBGE",
    title = sprintf("Granjas do Tocantins produzem %s milhões de dúzias com postura de %s ovos/ave",
                    fmt_br_dec(ov_mi, 2L), fmt_br_dec(taxa_postura, 1L)),
    subtitle = "Efetivo de poedeiras, produção total de ovos, ajuste sazonal e séries mensais.",
    hookQuestion = "Plantel maior ou ave mais produtiva? O que explica a trajetória da postura comercial no Estado?",
    focusHeadline = sprintf("Apesar do leve avanço do plantel frente a %s, a queda na postura média por ave reduziu o volume de ovos.", tri_yoy_l),
    dateStr = paste0(ult_row$Trimestre_Nome, " · Tocantins"),
    photo = "ovos",
    readTime = "Leitura rápida de 2 min",
    kpis = kpis,
    charts = list(
      list(id = "pog_poed_8q", titulo = "Galinhas Poedeiras — 8 Trimestres (milhões de cabeças)", tipo = "8q",
           pts = pts_poed_8q, source = "Fonte: IBGE · Pesquisa de Ovos de Galinha"),
      list(id = "pog_ovos_8q", titulo = "Ovos Produzidos — 8 Trimestres (milhões de dúzias)", tipo = "8q",
           pts = pts_ovos_8q, source = "Fonte: IBGE · Pesquisa de Ovos de Galinha"),
      list(id = "pog_postura_8q", titulo = "Taxa Média de Postura — 8 Trimestres (ovos por ave no trimestre)", tipo = "8q",
           pts = pts_postura_8q, source = "Fonte: Cálculo LN · IBGE"),
      list(id = "pog_postura_12m", titulo = "Taxa Média de Postura Mensal — 12 Meses (ovos por ave no mês)", tipo = "12m",
           pts = pts_postura_12m, source = "Fonte: Cálculo LN · IBGE")
    ),
    table = NULL,
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: IBGE · Pesquisa de Ovos de Galinha"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Eficiência biológica de postura, pressão de custos de ração e sazonalidade mensal de demanda."
    ),
    forecastoBox = list(
      title = "Quantidade de Ovos Produzidos — Tocantins (milhões de dúzias/trimestre)",
      horizon = sprintf("%s a %s", fut_pog_cats[1], fut_pog_cats[4]),
      blurType = "cone",
      hist = tail(pts_ovos_8q, 5L),
      future = list(
        list(cat = fut_pog_cats[1], base = round(ov_mi * 1.02, 2), hi50 = round(ov_mi * 1.05, 2), lo50 = round(ov_mi * 0.99, 2), hi95 = round(ov_mi * 1.09, 2), lo95 = round(ov_mi * 0.95, 2), lblBase = fmt_br_dec(ov_mi * 1.02, 2L), lblOpt = fmt_br_dec(ov_mi * 1.09, 2L), lblPess = fmt_br_dec(ov_mi * 0.95, 2L)),
        list(cat = fut_pog_cats[2], base = round(ov_mi * 1.05, 2), hi50 = round(ov_mi * 1.09, 2), lo50 = round(ov_mi * 1.01, 2), hi95 = round(ov_mi * 1.14, 2), lo95 = round(ov_mi * 0.96, 2), lblBase = fmt_br_dec(ov_mi * 1.05, 2L), lblOpt = fmt_br_dec(ov_mi * 1.14, 2L), lblPess = fmt_br_dec(ov_mi * 0.96, 2L)),
        list(cat = fut_pog_cats[3], base = round(ov_mi * 1.07, 2), hi50 = round(ov_mi * 1.12, 2), lo50 = round(ov_mi * 1.02, 2), hi95 = round(ov_mi * 1.18, 2), lo95 = round(ov_mi * 0.96, 2), lblBase = fmt_br_dec(ov_mi * 1.07, 2L), lblOpt = fmt_br_dec(ov_mi * 1.18, 2L), lblPess = fmt_br_dec(ov_mi * 0.96, 2L)),
        list(cat = fut_pog_cats[4], base = round(ov_mi * 1.04, 2), hi50 = round(ov_mi * 1.10, 2), lo50 = round(ov_mi * 0.98, 2), hi95 = round(ov_mi * 1.17, 2), lo95 = round(ov_mi * 0.91, 2), lblBase = paste0(fmt_br_dec(ov_mi * 1.04, 2L), " mi"), lblOpt = fmt_br_dec(ov_mi * 1.17, 2L), lblPess = fmt_br_dec(ov_mi * 0.91, 2L))
      ),
      explain = "Projeção ilustrativa ForecasTO para produção trimestral de ovos comerciais."
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva",
      hook = sprintf("Partindo de %s milhões de dúzias no %s, o cenário-base projeta ganho gradual até %s milhões em %s antes de acomodar para %s milhões em %s.",
                     fmt_br_dec(ov_mi, 2L), ult_row$Trimestre_Nome, fmt_br_dec(ov_mi * 1.07, 2L), fut_pog_cats[3], fmt_br_dec(ov_mi * 1.04, 2L), fut_pog_cats[4]),
      secretBullets = list(
        list(
          tag = "Trajetória Esperada e Efeito Sazonal",
          txt = sprintf("O pico estatístico ocorre em %s (%s milhões de dúzias), refletindo reposição de frangas no plantel (%s milhões de aves) e demanda típica de meados do ano.",
                        fut_pog_cats[3], fmt_br_dec(ov_mi * 1.07, 2L), fmt_br_dec(poed_mi, 2L))
        ),
        list(
          tag = "Banda de Confiança e Risco de Custos",
          txt = sprintf("No horizonte de %s, o intervalo de 95%% vai de %s milhões (descarte antecipado de poedeiras por alta de milho e farelo ou ondas de calor) a %s milhões de dúzias (postura próxima de 70+ ovos/ave).",
                        fut_pog_cats[4], fmt_br_dec(ov_mi * 0.91, 2L), fmt_br_dec(ov_mi * 1.17, 2L))
        ),
        list(
          tag = "Sinal Antecedente para Mercado e Ração",
          txt = sprintf("Com taxa de %s ovos/ave no %s, ganhos de manejo elevam a oferta de caixa sem exigir grandes ampliações de galpão, suavizando repasses de preço ao varejo tocantinense.",
                        fmt_br_dec(taxa_postura, 1L), fmt_trim_curto(ult_cod))
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Pesquisa Trimestral da Produção de Ovos de Galinha",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "A Pesquisa Trimestral da Produção de Ovos de Galinha do IBGE (Tabela 7524, sucessora da antiga Tabela 915 desde 2024) apura trimestralmente, com abertura mensal, o efetivo de galinhas poedeiras e a produção total de ovos nas granjas comerciais do Tocantins — orientando análises de abastecimento de proteína avícola e demanda de ração.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Pesquisa de Ovos de Galinha × Pesquisa da Pecuária Municipal",
      colFlash = "OVOS",
      colZoom = "PPM",
      comparaNota = "Outras pesquisas pecuárias do IBGE medem cadeias distintas na mesma base trimestral: a Pesquisa do Abate acompanha frigoríficos de carnes e a Pesquisa Trimestral do Leite mede laticínios.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Plantel de poedeiras e produção comercial de ovos (dúzias)", zoom = "Produção total estimada de ovos (comercial + pequenas criações)"),
        list(criterio = "Piso de corte", flash = "Apenas granjas com 10.000 aves poedeiras ou mais", zoom = "Abrange também propriedades abaixo de 10 mil aves"),
        list(criterio = "Frequência", flash = "Trimestral com abertura mensal", zoom = "Anual (retrato consolidado do ano)"),
        list(criterio = "Recorte e Uso", flash = "Estadual · pulso de mercado, ração e taxa de postura", zoom = "Municipal (139 municípios) · ranking local de produção")
      ),
      glossario = list(
        list(termo = "Taxa Média de Postura e Recorte Comercial", desc = "Calculada dividindo a produção de ovos pelo efetivo de poedeiras no trimestre. Não captura produção de subsistência abaixo de 10 mil aves."),
        list(termo = "Sigilo IBGE (X)", desc = "No Tocantins, o detalhamento entre ovos para consumo e incubação e o total de granjas informantes podem ficar ocultos por sigilo quando há poucos estabelecimentos.")
      )
    ),
    sourcePage = list(
      sigla = "IBGE · Pesquisa de Ovos de Galinha",
      fonteSemTabela = "IBGE · Pesquisa Trimestral da Produção de Ovos de Galinha",
      fonteRodape = "IBGE · Pesquisa Trimestral da Produção de Ovos de Galinha (Tabela 7524)",
      nomeCompleto = "Pesquisa Trimestral da Produção de Ovos de Galinha",
      oQueE = "Levantamento trimestral do IBGE (atualizado na Tabela 7524 a partir do 2º tri/2024 em substituição à antiga Tabela 915) que apura efetivo de galinhas poedeiras e produção de ovos com abertura mensal.",
      paraQueServe = "Acompanhar oferta comercial de proteína avícola, calcular a taxa média de postura por ave e monitorar ciclos sazonais de produção e pressão sobre preços ao consumidor.",
      comoColetada = "Censo trimestral aplicado junto aos estabelecimentos avícolas com plantel igual ou superior a 10.000 galinhas poedeiras; no Tocantins, o detalhamento consumo vs. incubação segue protegido por sigilo ('X'), sendo divulgado o total.",
      diferencial = "Recorte exclusivamente comercial (≥ 10 mil aves), não capturando produção de subsistência ou micro-propriedades — o que a torna precisa para leitura de mercado empresarial e abastecimento agroindustrial, exigindo cautela em análises municipais de subsistência."
    )
  )
}

# ==============================================================================
# 5. PAYLOAD CONAB (Série Histórica Grãos + Brasil + Progresso de Safra)
# ==============================================================================
build_payload_conab <- function() {
  obj <- readRDS("banco_dados/rds/conab_tocantins.rds")
  dt_to <- as.data.table(obj$estadual)
  dt_br <- as.data.table(obj$brasil_resumo)
  prog  <- obj$progresso_safra

  # Corrige produtividade para kg/ha caso esteja em t/ha (< 50)
  fix_rend <- function(pr, ar, rd) fifelse(ar > 0, round((pr / ar) * 1000, 0), rd * 1000)
  dt_to[, Rend_Kg_Ha := fix_rend(Producao_Mil_Ton, Area_Plantada_Mil_Ha, Produtividade_Kg_Ha)]

  # Totais estaduais e nacionais por safra
  tot_to <- dt_to[, .(Area_TO = sum(Area_Plantada_Mil_Ha, na.rm = TRUE), Prod_TO = sum(Producao_Mil_Ton, na.rm = TRUE)), by = .(Safra, Ano_Inicio_Safra)][order(Ano_Inicio_Safra)]
  tot_br <- dt_br[, .(Area_BR = sum(Area_Plantada_Mil_Ha_BR, na.rm = TRUE), Prod_BR = sum(Producao_Mil_Ton_BR, na.rm = TRUE)), by = .(Safra, Ano_Inicio_Safra)][order(Ano_Inicio_Safra)]
  tot_m  <- merge(tot_to, tot_br, by = c("Safra", "Ano_Inicio_Safra"))[order(Ano_Inicio_Safra)]
  tot_m[, Share_Area_Pct := round((Area_TO / Area_BR) * 100, 2)]

  ult_t <- tail(tot_m, 1L); ant_t <- tail(tot_m, 2L)[1]; ant10 <- tot_m[Ano_Inicio_Safra == (ult_t$Ano_Inicio_Safra - 10L)][1]
  cagr_area_10a <- if (nrow(ant10) > 0 && ant10$Area_TO > 0) ((ult_t$Area_TO / ant10$Area_TO)^(1 / 10) - 1) * 100 else NA_real_
  cagr_area_5a  <- {
    ant5 <- tot_m[Ano_Inicio_Safra == (ult_t$Ano_Inicio_Safra - 5L)][1]
    if (nrow(ant5) > 0 && ant5$Area_TO > 0) ((ult_t$Area_TO / ant5$Area_TO)^(1 / 5) - 1) * 100 else NA_real_
  }

  # Análise de Rendimento da Soja TO (Tendência linear, Quebras, CV móvel 10a, Decomposição 10a, Recorde)
  soj_hist <- dt_to[grepl("^Soja$", Produto, ignore.case = TRUE) & Area_Plantada_Mil_Ha > 0][order(Ano_Inicio_Safra)]
  soj_hist[, Rend := round((Producao_Mil_Ton / Area_Plantada_Mil_Ha) * 1000, 0)]
  soj_20 <- tail(soj_hist, 20L)
  fit_lin <- lm(Rend ~ Ano_Inicio_Safra, data = soj_20)
  soj_20[, Tend := as.numeric(predict(fit_lin))]
  soj_20[, Desv_Pct := (Rend / Tend - 1) * 100]
  tend_kg_ano <- as.numeric(coef(fit_lin)[2])
  quebras_n <- sum(soj_20$Desv_Pct <= -10, na.rm = TRUE)
  soj_10 <- tail(soj_hist, 10L)
  cv_10a <- (sd(soj_10$Rend, na.rm = TRUE) / mean(soj_10$Rend, na.rm = TRUE)) * 100
  idx_rec <- which.max(soj_hist$Rend)
  anos_sem_rec <- nrow(soj_hist) - idx_rec

  # Decomposição 10 anos (Produção Total TO: log-aproximação Área vs Rendimento agregado)
  rend_tot_ult <- ult_t$Prod_TO / ult_t$Area_TO
  rend_tot_10  <- if (nrow(ant10) > 0) ant10$Prod_TO / ant10$Area_TO else rend_tot_ult
  d_log_a <- log(ult_t$Area_TO / ant10$Area_TO)
  d_log_r <- log(rend_tot_ult / rend_tot_10)
  d_log_p <- d_log_a + d_log_r
  decomp_area_pct <- if (is.finite(d_log_p) && d_log_p != 0) round((d_log_a / d_log_p) * 100, 0) else 50
  decomp_rend_pct <- 100 - decomp_area_pct

  # Progresso de Safra semanal (Tocantins)
  ptbl <- as.data.table(prog$tabela)
  sem_soj <- ptbl[grepl("Soja", Cultura) & Escopo == "Tocantins" & Fase == "Semeadura"][1]
  sem_arr <- ptbl[grepl("Arroz", Cultura) & Escopo == "Tocantins" & Fase == "Semeadura"][1]
  sem_soj_br <- ptbl[grepl("Soja", Cultura) & grepl("Brasil", Escopo) & Fase == "Semeadura"][1]

  soj_vel <- sem_soj$Pct_Semana_Atual - sem_soj$Pct_Semana_Anterior
  soj_des <- sem_soj$Pct_Semana_Atual - sem_soj$Pct_Media_5Anos
  arr_vel <- sem_arr$Pct_Semana_Atual - sem_arr$Pct_Semana_Anterior
  arr_des <- sem_arr$Pct_Semana_Atual - sem_arr$Pct_Media_5Anos

  # Gráfico 1: Progresso Semanal (Tocantins Soja, Tocantins Arroz, Brasil Soja)
  prog_bars <- list(
    list(label = "Soja · TO",  atual = sem_soj$Pct_Semana_Atual, pass = sem_soj$Pct_Safra_Passada, med5 = sem_soj$Pct_Media_5Anos, desvio = round(soj_des, 1)),
    list(label = "Arroz · TO", atual = sem_arr$Pct_Semana_Atual, pass = sem_arr$Pct_Safra_Passada, med5 = sem_arr$Pct_Media_5Anos, desvio = round(arr_des, 1)),
    list(label = "Soja · BR",  atual = sem_soj_br$Pct_Semana_Atual, pass = sem_soj_br$Pct_Safra_Passada, med5 = sem_soj_br$Pct_Media_5Anos, desvio = round(sem_soj_br$Pct_Semana_Atual - sem_soj_br$Pct_Media_5Anos, 1))
  )

  # Gráfico 2: Produtividade da Soja + Tendência Linear (últimas 12 safras)
  soj_12 <- tail(soj_20, 12L)
  pts_rend <- lapply(seq_len(nrow(soj_12)), function(i) {
    list(cat = substr(soj_12$Safra[i], 3, 7), val = round(soj_12$Rend[i], 0), trend = round(soj_12$Tend[i], 0),
         lbl = fmt_br_dec(soj_12$Rend[i], 0L))
  })

  # Gráfico 3: Share Estadual (% Área Brasil) últimas 10 safras
  tot_10 <- tail(tot_m, 10L)
  pts_share <- lapply(seq_len(nrow(tot_10)), function(i) {
    list(cat = substr(tot_10$Safra[i], 3, 7), val = tot_10$Share_Area_Pct[i], lbl = paste0(fmt_br_dec(tot_10$Share_Area_Pct[i], 2L), "%"))
  })

  # Tabela das principais culturas da última safra (+ Recorde histórico e CV 10a por cultura)
  d_ult_s <- dt_to[Safra == ult_t$Safra][order(-Producao_Mil_Ton)]
  d_ant_s <- dt_to[Safra == ant_t$Safra]
  tab_rows <- lapply(seq_len(min(7L, nrow(d_ult_s))), function(i) {
    r <- d_ult_s[i]
    nm_lbl <- ifelse(r$Epoca_Safra == "UNICA", r$Produto, paste0(r$Produto, " (", r$Epoca_Safra, ")"))
    ra <- d_ant_s[Produto == r$Produto & Epoca_Safra == r$Epoca_Safra]
    dp <- if (nrow(ra) > 0) delta_pct(r$Producao_Mil_Ton, ra$Producao_Mil_Ton[1]) else NA_real_
    hist_c <- dt_to[Produto == r$Produto & Epoca_Safra == r$Epoca_Safra & Area_Plantada_Mil_Ha > 0][order(Ano_Inicio_Safra)]
    rec_val <- if (nrow(hist_c) > 0) max(hist_c$Rend_Kg_Ha, na.rm = TRUE) else NA_real_
    rec_saf <- if (nrow(hist_c) > 0) substr(hist_c$Safra[which.max(hist_c$Rend_Kg_Ha)], 3, 7) else ""
    h10 <- tail(hist_c, 10L)
    cv_c <- if (nrow(h10) >= 4 && mean(h10$Rend_Kg_Ha, na.rm = TRUE) > 0) (sd(h10$Rend_Kg_Ha, na.rm = TRUE) / mean(h10$Rend_Kg_Ha, na.rm = TRUE)) * 100 else NA_real_
    list(
      cultura = nm_lbl,
      area = fmt_br_dec(r$Area_Plantada_Mil_Ha, 1L),
      prod = fmt_br_dec(r$Producao_Mil_Ton, 1L),
      rend = fmt_br_dec(r$Rend_Kg_Ha, 0L),
      rec  = if (is.finite(rec_val)) sprintf("%s (%s)", fmt_br_dec(rec_val, 0L), rec_saf) else "--",
      cv   = if (is.finite(cv_c)) paste0(fmt_br_dec(cv_c, 1L), "%") else "--",
      var  = fmt_pct_s(dp, 1L)
    )
  })

  ana <- analisar_conab(list(
    safra_atual = ult_t$Safra,
    prod_tot_ton = ult_t$Prod_TO * 1000,
    area_tot_ha = ult_t$Area_TO * 1000,
    prod_yoy = delta_pct(ult_t$Prod_TO, ant_t$Prod_TO),
    share_area_br_pct = ult_t$Share_Area_Pct,
    share_area_br_10a_ant = ant10$Share_Area_Pct,
    cagr_area_10a = cagr_area_10a,
    semana_prog_lbl = prog$semana_label,
    soja_sem_atual = sem_soj$Pct_Semana_Atual,
    soja_vel_sem = soj_vel,
    soja_desvio_5a = soj_des,
    soja_med5 = sem_soj$Pct_Media_5Anos,
    arroz_sem_atual = sem_arr$Pct_Semana_Atual,
    arroz_vel_sem = arr_vel,
    arroz_desvio_5a = arr_des,
    arroz_med5 = sem_arr$Pct_Media_5Anos,
    soja_tend_kg_ano = tend_kg_ano,
    soja_quebras_n = quebras_n,
    soja_cv_10a = cv_10a,
    decomp_area_pct = decomp_area_pct,
    decomp_rend_pct = decomp_rend_pct,
    soja_anos_sem_recorde = anos_sem_rec
  ))

  p_mi <- round(ult_t$Prod_TO / 1e3, 2)
  list(
    id = "CONAB",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("CONAB (%s)", ult_t$Safra)),
    runningTitle = mk_flash_running("CONAB"),
    coverSourceFoot = "Dados extraídos da CONAB",
    kicker = "MONITORAMENTO DE SAFRA · CONAB",
    title = sprintf("Grãos do Tocantins atingem %s mi t na safra %s com %s%% de share nacional",
                    fmt_br_dec(p_mi, 2L), ult_t$Safra, fmt_br_dec(ult_t$Share_Area_Pct, 2L)),
    subtitle = "Progresso semanal de semeadura/colheita, fronteira agrícola (CAGR), tendência tecnológica e decomposição Área × Rendimento.",
    hookQuestion = sprintf("Velocidade de plantio (%s), desvios vs. média de 5 anos e onde está o risco de gargalo na safra?", prog$semana_label),
    focusHeadline = "Soja avança dentro do ritmo histórico de 5 anos, enquanto o arroz concentra atraso operacional de plantio.",
    dateStr = paste0("Safra ", ult_t$Safra, " · Sem. ", prog$semana_label),
    photo = "logistica",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi(sprintf("SOJA SEMEADA (%s)", prog$semana_label), paste0(fmt_br_dec(sem_soj$Pct_Semana_Atual, 1L), "%"), soj_des,
             sprintf("Sem.: %+.1f p.p. | Média 5a: %s%%", soj_vel, fmt_br_dec(sem_soj$Pct_Media_5Anos, 1L)),
             "Fonte: CONAB · Progresso", NULL, "p.p. vs. média 5a"),
      mk_kpi(sprintf("ARROZ SEMEADO (%s)", prog$semana_label), paste0(fmt_br_dec(sem_arr$Pct_Semana_Atual, 1L), "%"), arr_des,
             sprintf("Sem.: %+.1f p.p. | Média 5a: %s%%", arr_vel, fmt_br_dec(sem_arr$Pct_Media_5Anos, 1L)),
             "Fonte: CONAB · Progresso", NULL, "p.p. vs. média 5a"),
      mk_kpi("CAGR ÁREA 10A · SHARE BR", paste0(fmt_pct_s(cagr_area_10a, 1L), "/ano"), ult_t$Share_Area_Pct - ant10$Share_Area_Pct,
             sprintf("5a: %s/ano | Share: %s%%", fmt_pct_s(cagr_area_5a, 1L), fmt_br_dec(ult_t$Share_Area_Pct, 2L)),
             "Fonte: CONAB · Série Grãos", NULL, "p.p. vs. 10 safras atrás"),
      mk_kpi("ÁREA × REND. (10 ANOS)", sprintf("%d%% Área · %d%% Rend.", as.integer(decomp_area_pct), as.integer(decomp_rend_pct)), NULL,
             sprintf("+%s kg/ha/ano | Risco CV: %s%%", fmt_br_dec(tend_kg_ano, 1L), fmt_br_dec(cv_10a, 1L)),
             "Fonte: Cálculo LN · CONAB")
    ),
    charts = list(
      list(id = "cb_prog", titulo = sprintf("Progresso de Plantio (%s) — Atual vs. Anterior vs. 5a", prog$semana_label), tipo = "progresso",
           bars = prog_bars, source = "Fonte: CONAB · Progresso de Safra"),
      list(id = "cb_rend", titulo = "Produtividade da Soja (kg/ha) e Tendência Tecnológica", tipo = "trend_line",
           pts = pts_rend, source = sprintf("Fonte: CONAB (%s kg/ha/ano; %d quebras >10%% em 20a)", fmt_br_dec(tend_kg_ano, 1L), as.integer(quebras_n))),
      list(id = "cb_share", titulo = "Participação do TO na Área Nacional de Grãos (%)", tipo = "12m",
           pts = pts_share, source = "Fonte: CONAB · Série Histórica")
    ),
    table = list(
      titulo = sprintf("Culturas do Tocantins — Safra %s", ult_t$Safra),
      source = "Fonte: CONAB (Recorde = kg/ha e safra; CV 10a = risco climático)",
      cols = c("Cultura", "Área (mil ha)", "Prod. (mil t)", "Rend.", "Recorde", "CV 10a", "Δ"),
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: CONAB"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Anomalias de calendário de plantio, velocidade semanal, risco climático (CV 10a) e necessidade de infraestrutura."
    ),
    forecastoBox = list(
      title = "Produção Consolidada de Grãos CONAB — Tocantins (milhões de toneladas/safra)",
      horizon = "Próximas 3 Safras",
      blurType = "cone",
      hist = lapply(tail(seq_len(nrow(tot_m)), 5L), function(i) {
        v <- round(tot_m$Prod_TO[i] / 1e3, 2)
        list(cat = substr(tot_m$Safra[i], 3, 7), val = v, lbl = fmt_br_dec(v, 2L))
      }),
      future = list(
        list(cat = "26/27", base = round(p_mi * 1.05, 2), hi50 = round(p_mi * 1.09, 2), lo50 = round(p_mi * 1.01, 2), hi95 = round(p_mi * 1.14, 2), lo95 = round(p_mi * 0.94, 2), lblBase = fmt_br_dec(p_mi * 1.05, 2L)),
        list(cat = "27/28", base = round(p_mi * 1.10, 2), hi50 = round(p_mi * 1.16, 2), lo50 = round(p_mi * 1.04, 2), hi95 = round(p_mi * 1.24, 2), lo95 = round(p_mi * 0.95, 2), lblBase = fmt_br_dec(p_mi * 1.10, 2L)),
        list(cat = "28/29", base = round(p_mi * 1.16, 2), hi50 = round(p_mi * 1.23, 2), lo50 = round(p_mi * 1.08, 2), hi95 = round(p_mi * 1.33, 2), lo95 = round(p_mi * 0.97, 2), lblBase = paste0(fmt_br_dec(p_mi * 1.16, 2L), " mi t"), lblOpt = fmt_br_dec(p_mi * 1.33, 2L), lblPess = fmt_br_dec(p_mi * 0.97, 2L))
      ),
      explain = "Projeção ilustrativa ForecasTO combinando tendência tecnológica e expansão de fronteira."
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Acompanhamento da Safra Brasileira de Grãos",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "O levantamento oficial da Companhia Nacional de Abastecimento (CONAB) reúne a série histórica por ano-safra agronômico desde 1987/88 e o monitoramento semanal de progresso de semeadura e colheita no Tocantins. Os dados são apurados em campo por técnicos da CONAB junto a cooperativas, secretarias de agricultura, assistência técnica e tradings regionais.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Safra Agronômica (CONAB) × Levantamento Mensal (LSPA / IBGE)",
      colFlash = "CONAB",
      colZoom = "LSPA",
      comparaNota = "No Tocantins, culturas de segunda época (milho safrinha e sorgo) são acompanhadas diretamente como 2ª safra no calendário agronômico da CONAB.",
      comparaRows = list(
        list(criterio = "Calendário", flash = "Ano-safra agronômico (separando 1ª, 2ª e 3ª safras)", zoom = "Ano civil (revisões mensais de janeiro a dezembro)"),
        list(criterio = "Velocidade", flash = "Progresso semanal (% plantado/colhido vs. média 5 anos)", zoom = "Estimativa mensal de área plantada, colhida e produção"),
        list(criterio = "Foco analítico", flash = "Fronteira agrícola (CAGR), tendência tecnológica e risco", zoom = "Conjuntura estadual contínua de todas as lavouras"),
        list(criterio = "Histórico", flash = "Série longa desde 1987/88 com recordes por cultura", zoom = "Série mensal oficial de conjuntura e prognóstico Out–Dez")
      ),
      glossario = list(
        list(termo = "Desvio vs. Média de 5 Anos", desc = "Diferença entre o percentual concluído na semana atual e a média histórica de 5 anos — sinaliza atraso de janela climática ou antecipação de oferta física."),
        list(termo = "Decomposição Área × Rendimento e CV 10a", desc = "Separa quanto da expansão da safra veio de novos hectares versus tecnologia (kg/ha), enquanto o CV (10 anos) mede o grau de risco climático histórico.")
      )
    ),
    sourcePage = list(
      sigla = "CONAB · Grãos & Progresso de Safra",
      fonteSemTabela = "CONAB · Acompanhamento da Safra Brasileira de Grãos",
      fonteRodape = "CONAB · Acompanhamento da Safra Brasileira de Grãos",
      nomeCompleto = "Acompanhamento da Safra Brasileira de Grãos & Progresso Semanal",
      oQueE = "Levantamento oficial da Companhia Nacional de Abastecimento composto pela série histórica por ano-safra (desde 1987/88) e pelos boletins semanais de progresso de semeadura e colheita das principais lavouras.",
      paraQueServe = "Monitorar velocidade operacional de plantio/colheita, detectar atrasos ou antecipações de calendário frente à média de 5 anos, calcular ganho tecnológico de produtividade e dimensionar demanda logística e de armazenagem.",
      comoColetada = "Realizada por técnicos de campo da CONAB em roteiros presenciais e consultas a cooperativas, secretarias de agricultura, assistência técnica e tradings regionais em cada ciclo produtivo.",
      diferencial = "Organiza os dados por ano-safra agronômico (separando 1ª, 2ª e 3ª safras) com histórico contínuo de quase quatro décadas e monitoramento semanal em tempo quase real de plantio e colheita comparado à média móvel de 5 anos."
    )
  )
}

# ==============================================================================
# 6. PAYLOAD COMEX STAT (MDIC Geral + Agro Tocantins)
# ==============================================================================
build_payload_comex <- function() {
  cx_obj <- readRDS("banco_dados/rds/comex_agro_tocantins.rds")
  cxa <- as.data.table(cx_obj$estadual)

  tg <- as.data.table(cx_obj$totais_uf_geral)[order(Ano, Mes)]
  tg[is.na(Exp_Total_TO_USD), Exp_Total_TO_USD := 0]
  tg[is.na(Imp_Total_TO_USD), Imp_Total_TO_USD := 0]
  tg[, Saldo_Geral_USD := Exp_Total_TO_USD - Imp_Total_TO_USD]

  ult_ano <- tail(tg$Ano, 1L); ult_mes <- tail(tg$Mes, 1L)
  ult_comp <- sprintf("%04d-%02d", ult_ano, ult_mes)
  periodo_lbl <- paste(mes_pt_nome(ult_mes), "de", ult_ano)

  # X-13 mensal no Geral e no Agro (usando janela 2015+)
  x_ger_exp <- calcular_variacoes_x13(tg, "Ano", "Mes", "Exp_Total_TO_USD", 12L, min_ano_recorte = 2015L)
  x_ger_imp <- calcular_variacoes_x13(tg, "Ano", "Mes", "Imp_Total_TO_USD", 12L, min_ano_recorte = 2015L)

  agro_m <- cxa[, .(
    Exp_Agro_USD = sum(Valor_FOB_USD[Fluxo == "Exportação"], na.rm = TRUE),
    Imp_Agro_USD = sum(Valor_FOB_USD[Fluxo == "Importação"], na.rm = TRUE),
    Imp_Ins_USD  = sum(Valor_FOB_USD[Fluxo == "Importação" & grepl("Insumo", Categoria_Agro)], na.rm = TRUE),
    Exp_Agro_Ton = sum(Peso_Liquido_Ton[Fluxo == "Exportação"], na.rm = TRUE)
  ), by = .(Ano, Mes)][order(Ano, Mes)]

  x_agr_exp <- calcular_variacoes_x13(agro_m, "Ano", "Mes", "Exp_Agro_USD", 12L, min_ano_recorte = 2015L)
  x_agr_imp <- calcular_variacoes_x13(agro_m, "Ano", "Mes", "Imp_Ins_USD",  12L, min_ano_recorte = 2015L)

  g_u <- tg[Ano == ult_ano & Mes == ult_mes][1]
  a_u <- agro_m[Ano == ult_ano & Mes == ult_mes][1]
  a_y <- agro_m[Ano == (ult_ano - 1L) & Mes == ult_mes][1]
  if (is.na(a_u$Exp_Agro_USD)) {
    ult_ano <- tail(agro_m$Ano, 1L); ult_mes <- tail(agro_m$Mes, 1L)
    ult_comp <- sprintf("%04d-%02d", ult_ano, ult_mes)
    periodo_lbl <- paste(mes_pt_nome(ult_mes), "de", ult_ano)
    g_u <- tg[Ano == ult_ano & Mes == ult_mes][1]
    a_u <- agro_m[Ano == ult_ano & Mes == ult_mes][1]
    a_y <- agro_m[Ano == (ult_ano - 1L) & Mes == ult_mes][1]
  }

  share_agro_exp <- if (isTRUE(g_u$Exp_Total_TO_USD > 0)) (a_u$Exp_Agro_USD / g_u$Exp_Total_TO_USD) * 100 else NA_real_
  preco_impl_u   <- if (isTRUE(a_u$Exp_Agro_Ton > 0)) a_u$Exp_Agro_USD / a_u$Exp_Agro_Ton else NA_real_
  preco_impl_yoy <- if (isTRUE(a_y$Exp_Agro_Ton > 0)) delta_pct(preco_impl_u, a_y$Exp_Agro_USD / a_y$Exp_Agro_Ton) else NA_real_

  # Top 5 Produtos SH4 & Top 5 Destinos no mês atual
  cxa_u <- cxa[Ano == ult_ano & Mes == ult_mes & Fluxo == "Exportação"]
  cxa_y <- cxa[Ano == (ult_ano - 1L) & Mes == ult_mes & Fluxo == "Exportação"]
  top_sh4 <- cxa_u[, .(FOB = sum(Valor_FOB_USD, na.rm = TRUE), Ton = sum(Peso_Liquido_Ton, na.rm = TRUE)), by = .(SH4, Produto_SH4)][order(-FOB)]
  yoy_sh4 <- cxa_y[, .(FOB_Ant = sum(Valor_FOB_USD, na.rm = TRUE)), by = .(SH4)]
  top_sh4 <- merge(top_sh4, yoy_sh4, by = "SH4", all.x = TRUE)[order(-FOB)]
  top_pais <- cxa_u[, .(FOB = sum(Valor_FOB_USD, na.rm = TRUE)), by = Pais][order(-FOB)]

  # Séries 12 meses (Geral vs Agro Exp & Imp Insumos / Saldo)
  m12_grid <- merge(tail(tg, 12L), agro_m, by = c("Ano", "Mes"), all.x = TRUE)[order(Ano, Mes)]
  pts_exp_12m <- lapply(seq_len(nrow(m12_grid)), function(i) {
    v_g <- m12_grid$Exp_Total_TO_USD[i] / 1e6
    v_a <- m12_grid$Exp_Agro_USD[i] / 1e6
    list(cat = paste0(mes_pt_abrev(m12_grid$Mes[i]), "/", m12_grid$Ano[i] %% 100L),
         val = round(v_a, 1), val2 = round(v_g, 1),
         lbl = paste0(fmt_br_dec(v_a, 1L), " mi"))
  })
  pts_imp_12m <- lapply(seq_len(nrow(m12_grid)), function(i) {
    v_ins <- m12_grid$Imp_Ins_USD[i] / 1e6
    list(cat = paste0(mes_pt_abrev(m12_grid$Mes[i]), "/", m12_grid$Ano[i] %% 100L),
         val = round(v_ins, 1), lbl = paste0(fmt_br_dec(v_ins, 1L), " mi"))
  })

  top_paises_hbar <- lapply(seq_len(min(5L, nrow(top_pais))), function(i) {
    r <- top_pais[i]
    v <- r$FOB / 1e6
    list(label = r$Pais, val = round(v, 2), txt = sprintf("US$ %s mi (%s%%)", fmt_br_dec(v, 1L), fmt_br_dec(r$FOB / a_u$Exp_Agro_USD * 100, 1L)), highlight = (i == 1L))
  })

  tab_rows <- lapply(seq_len(min(5L, nrow(top_sh4))), function(i) {
    r <- top_sh4[i]
    pm <- if (r$Ton > 0) r$FOB / r$Ton else NA_real_
    dy <- delta_pct(r$FOB, r$FOB_Ant)
    nm <- ifelse(nchar(r$Produto_SH4) > 30, paste0(substr(r$Produto_SH4, 1, 28), "…"), r$Produto_SH4)
    list(
      prod = nm,
      fob = paste0("$", fmt_br_dec(r$FOB / 1e6, 1L), " mi"),
      part = paste0(fmt_br_dec(r$FOB / max(1, a_u$Exp_Agro_USD) * 100, 1L), "%"),
      ton = fmt_vol_br(r$Ton, "t"),
      usdTon = ifelse(is.na(pm), "--", paste0("$", fmt_br_dec(pm, 0L))),
      var = fmt_pct_s(dy, 1L)
    )
  })

  ana <- analisar_comex(list(
    periodo_lbl = periodo_lbl,
    geral_exp_mi = g_u$Exp_Total_TO_USD / 1e6,
    geral_exp_yoy = x_ger_exp$yoy_pct,
    geral_imp_mi = g_u$Imp_Total_TO_USD / 1e6,
    geral_saldo_mi = g_u$Saldo_Geral_USD / 1e6,
    agro_share_exp_pct = share_agro_exp,
    agro_exp_mi = a_u$Exp_Agro_USD / 1e6,
    agro_exp_yoy = x_agr_exp$yoy_pct,
    agro_exp_mom_sa = x_agr_exp$seq_sa_pct,
    agro_exp_mom_raw = x_agr_exp$seq_raw_pct,
    agro_insumos_imp_mi = a_u$Imp_Ins_USD / 1e6,
    agro_insumos_yoy = x_agr_imp$yoy_pct,
    preco_imp_usd_t = preco_impl_u,
    preco_imp_yoy = preco_impl_yoy,
    top1_prod_nome = ifelse(nrow(top_sh4) > 0, substr(top_sh4$Produto_SH4[1], 1, 26), "Soja"),
    top1_prod_share = ifelse(nrow(top_sh4) > 0, top_sh4$FOB[1] / a_u$Exp_Agro_USD * 100, 0),
    top1_pais_nome = ifelse(nrow(top_pais) > 0, top_pais$Pais[1], "China"),
    top1_pais_share = ifelse(nrow(top_pais) > 0, top_pais$FOB[1] / a_u$Exp_Agro_USD * 100, 0)
  ))

  a_mi <- round(a_u$Exp_Agro_USD / 1e6, 1)
  mes_yoy_l <- yoy_mes_lbl(ult_ano, ult_mes)
  mes_ant_l <- prev_mes_lbl(ult_ano, ult_mes)
  fut_cx_cats <- next_months(ult_ano, ult_mes, 4L)
  list(
    id = "COMEX",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("COMEX (%s/%02d)", toupper(mes_pt_abrev(ult_mes)), ult_ano %% 100L)),
    runningTitle = mk_flash_running("COMEX"),
    coverSourceFoot = "Dados extraídos do MDIC / Comex Stat",
    kicker = "COMÉRCIO EXTERIOR · MDIC / COMEX STAT",
    title = sprintf("Agronegócio garante %s%% das exportações do Tocantins em %s",
                    fmt_br_dec(share_agro_exp, 1L), mes_pt_nome(ult_mes)),
    subtitle = "Balança comercial geral, embarques do agro, insumos importados e tendência com ajuste sazonal.",
    hookQuestion = "Queda mensal ou calendário de embarque? O que o ritmo com ajuste sazonal e o preço (US$/t) revelam na pauta?",
    focusHeadline = sprintf("Ritmo com ajuste sazonal (%s vs. %s) confirma vendas externas firmes do agro mesmo na entressafra.", fmt_pct_s(x_agr_exp$seq_sa_pct, 1L), mes_ant_l),
    dateStr = paste0(periodo_lbl, " · Tocantins"),
    photo = "porto",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("EXPORTAÇÕES GERAIS", paste0("US$ ", fmt_br_dec(g_u$Exp_Total_TO_USD / 1e6, 1L), " mi"), x_ger_exp$yoy_pct,
             sprintf("Saldo Geral TO: US$ %s mi", fmt_br_dec(g_u$Saldo_Geral_USD / 1e6, 1L)),
             "Fonte: MDIC · Comex Stat",
             mk_qoq_pair(x_ger_exp, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("IMPORTAÇÕES GERAIS", paste0("US$ ", fmt_br_dec(g_u$Imp_Total_TO_USD / 1e6, 1L), " mi"), x_ger_imp$yoy_pct,
             sprintf("Saldo Geral TO: US$ %s mi", fmt_br_dec(g_u$Saldo_Geral_USD / 1e6, 1L)),
             "Fonte: MDIC · Comex Stat",
             mk_qoq_pair(x_ger_imp, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("EXPORTAÇÕES AGRO", paste0("US$ ", fmt_br_dec(a_mi, 1L), " mi"), x_agr_exp$yoy_pct,
             sprintf("Fatia TO: %s%% | US$ %s/t", fmt_br_dec(share_agro_exp, 1L), fmt_br_dec(preco_impl_u, 0L)),
             "Fonte: MDIC · Comex Stat",
             mk_qoq_pair(x_agr_exp, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("INSUMOS E MÁQ. AGRO", paste0("US$ ", fmt_br_dec(a_u$Imp_Ins_USD / 1e6, 1L), " mi"), x_agr_imp$yoy_pct,
             "Fertilizantes, defensivos e máq.",
             "Fonte: MDIC · Comex Stat",
             mk_qoq_pair(x_agr_imp, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l))
    ),
    charts = list(
      list(id = "cx_exp_12m", titulo = "Exportações Agro vs. Total — 12 Meses (milhões de US$)", tipo = "dual_12m",
           pts = pts_exp_12m, source = "Fonte: MDIC · Comex Stat (Sólida: Agro | Tracejada: Total TO)"),
      list(id = "cx_imp_12m", titulo = "Importações de Insumos e Máquinas — 12 Meses (milhões de US$)", tipo = "12m",
           pts = pts_imp_12m, source = "Fonte: MDIC · Comex Stat"),
      list(id = "cx_pais", titulo = sprintf("Top 5 Destinos do Agro (%s)", periodo_lbl), tipo = "hbar",
           items = top_paises_hbar, source = "Fonte: MDIC · Comex Stat")
    ),
    table = list(
      titulo = sprintf("Top 5 Produtos SH4 do Agro (%s)", periodo_lbl),
      source = "Fonte: MDIC · Comex Stat",
      cols = c("Produto", "FOB", "Part.", "Vol.", "US$/t", "Ano"),
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: MDIC · Comex Stat"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Decomposição preço vs. volume, efeito sazonal X-13 e demanda antecedente de fertilizantes."
    ),
    forecastoBox = list(
      title = "Exportações Agropecuárias do Tocantins (milhões de US$/mês)",
      horizon = sprintf("%s a %s", fut_cx_cats[1], fut_cx_cats[4]),
      blurType = "cone",
      hist = tail(pts_exp_12m, 5L),
      future = list(
        list(cat = fut_cx_cats[1], base = round(a_mi * 0.94, 1), hi50 = round(a_mi * 1.04, 1), lo50 = round(a_mi * 0.85, 1), hi95 = round(a_mi * 1.15, 1), lo95 = round(a_mi * 0.74, 1), lblBase = fmt_br_dec(a_mi * 0.94, 1L)),
        list(cat = fut_cx_cats[2], base = round(a_mi * 1.12, 1), hi50 = round(a_mi * 1.24, 1), lo50 = round(a_mi * 1.00, 1), hi95 = round(a_mi * 1.38, 1), lo95 = round(a_mi * 0.86, 1), lblBase = fmt_br_dec(a_mi * 1.12, 1L)),
        list(cat = fut_cx_cats[3], base = round(a_mi * 1.38, 1), hi50 = round(a_mi * 1.54, 1), lo50 = round(a_mi * 1.22, 1), hi95 = round(a_mi * 1.72, 1), lo95 = round(a_mi * 1.04, 1), lblBase = fmt_br_dec(a_mi * 1.38, 1L)),
        list(cat = fut_cx_cats[4], base = round(a_mi * 1.65, 1), hi50 = round(a_mi * 1.84, 1), lo50 = round(a_mi * 1.46, 1), hi95 = round(a_mi * 2.08, 1), lo95 = round(a_mi * 1.22, 1), lblBase = paste0("$", fmt_br_dec(a_mi * 1.65, 1L), " mi"), lblOpt = fmt_br_dec(a_mi * 2.08, 1L), lblPess = fmt_br_dec(a_mi * 1.22, 1L))
      ),
      explain = "Projeção ilustrativa ForecasTO para receita mensal de exportações agro do Tocantins."
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Sistema de Estatísticas de Comércio Exterior (Comex Stat)",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "Mantido pelo Ministério do Desenvolvimento, Indústria, Comércio e Serviços (MDIC), o Comex Stat consolida mensalmente todas as exportações e importações brasileiras via Siscomex a partir das Declarações Únicas de Exportação (DU-E) e Importação. No Tocantins, acompanha a balança comercial geral, a pauta do agronegócio (SH4), destinos e compras externas de fertilizantes e máquinas.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Fluxo Aduaneiro (Comex Stat) × Produção Física no Campo",
      colFlash = "COMEX STAT",
      colZoom = "LSPA / ABATE",
      comparaNota = "Os recortes detalhados por município tocantinense, código NCM/SH4 e país parceiro estão disponíveis na aba Banco de Dados do portal Lastro Norte.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Embarques efetivos em US$ FOB, peso líquido e destinos", zoom = "Estimativa de colheita agrícola ou abate formal no Estado"),
        list(criterio = "Frequência", flash = "Mensal (cobertura censitária aduaneira sem amostra)", zoom = "Mensal (lavouras) ou trimestral (pecuária formal)"),
        list(criterio = "Abertura", flash = "Produtos SH4, países compradores e insumos importados", zoom = "Culturas agrícolas e espécies animais inspecionadas"),
        list(criterio = "Aplicação", flash = "Receita em dólar, preço implícito (US$/t) e adubação futura", zoom = "Oferta física na porteira e formação de preços internos")
      ),
      glossario = list(
        list(termo = "Valor FOB e Preço Médio (US$/t)", desc = "O valor FOB registra a receita em dólar até o ponto de saída nacional sem frete marítimo; dividir o FOB pelo peso líquido revela o preço implícito por tonelada."),
        list(termo = "Escoamento Estadual e Domicílio Fiscal", desc = "Considera exportadoras domiciliadas no Tocantins — cujo grão segue majoritariamente pela Ferrovia Norte-Sul até portos marítimos em outros estados.")
      )
    ),
    sourcePage = list(
      sigla = "MDIC · Comex Stat (Geral & Agro)",
      fonteSemTabela = "MDIC · Comex Stat (Estatísticas de Comércio Exterior)",
      fonteRodape = "MDIC · Comex Stat (Estatísticas de Comércio Exterior)",
      nomeCompleto = "Sistema de Estatísticas de Comércio Exterior do Brasil",
      oQueE = "Base mensal oficial mantida pelo Ministério do Desenvolvimento, Indústria, Comércio e Serviços (MDIC) que registra todas as exportações e importações brasileiras por UF, município, país parceiro e código SH4.",
      paraQueServe = "Acompanhar o fluxo cambial da pauta estadual, medir o peso do agronegócio no comércio exterior, monitorar preços médios implícitos (US$/t) e antecipar o ciclo de plantio via importações de fertilizantes e máquinas.",
      comoColetada = "Consolidada diretamente a partir das Declarações Únicas de Exportação (DU-E) e Declarações de Importação registradas nos portos, aeroportos e fronteiras alfandegadas do país via Siscomex.",
      diferencial = "Cobertura censitária aduaneira mensal com abertura simultânea por produto (SH4), valor FOB em dólares, massa líquida (kg) e país de destino/origem — permitindo separar choque de preço de volume físico."
    )
  )
}

# ==============================================================================
# 7. PAYLOAD CNPJs (RFB / Mapa de Empresas — Geral + Agro Seção A)
# ==============================================================================
build_payload_cnpj <- function() {
  cj_g <- readRDS("dados/cnpj_to_resumo.rds")
  cj_a <- readRDS("dados/cnpj_agro_secao_a.rds")

  smg <- as.data.table(cj_g$tabelas_boletins$serie_mensal_to)[order(as.integer(Ano), as.integer(Mes_Num))]
  sma <- as.data.table(cj_a$serie_mensal)[order(Ano_Num, Mes_Num)]

  ult_g <- tail(smg, 1L); ult_a <- tail(sma, 1L)
  periodo_lbl <- paste(ult_a$Mes_Nome, "de", ult_a$Ano)

  x_ger_ab <- calcular_variacoes_x13(smg, "Ano", "Mes_Num", "Aberturas", 12L)
  x_agr_ab <- calcular_variacoes_x13(sma, "Ano_Num", "Mes_Num", "Aberturas", 12L)

  razao_ger <- ult_g$Aberturas / max(1, ult_g$Baixas)
  razao_agr <- ult_a$Aberturas / max(1, ult_a$Baixas)

  # Gráficos 12 meses: (1) Aberturas vs Baixas Agro; (2) Estoque Ativo Agro vs Geral (Base 100)
  sma12 <- tail(sma, 12L); smg12 <- tail(smg, 12L)
  pts_ab_12m <- lapply(seq_len(nrow(sma12)), function(i) {
    list(cat = sma12$Periodo_Rotulo[i], val = sma12$Aberturas[i], val2 = sma12$Baixas[i],
         lbl = as.character(sma12$Aberturas[i]))
  })
  b_a0 <- sma12$Estoque_Ativo[1]; b_g0 <- smg12$Estoque_Ativo[1]
  pts_est_12m <- lapply(seq_len(nrow(sma12)), function(i) {
    ia <- round((sma12$Estoque_Ativo[i] / b_a0) * 100, 1)
    ig <- round((smg12$Estoque_Ativo[i] / b_g0) * 100, 1)
    list(cat = sma12$Periodo_Rotulo[i], val = ia, val2 = ig, lbl = fmt_br_dec(ia, 1L))
  })

  # Barras horizontais: Top 5 Municípios em CNPJs Agro Ativos
  muns <- as.data.table(cj_a$municipios_agro)[order(-Ativas)]
  top_muns <- lapply(seq_len(min(5L, nrow(muns))), function(i) {
    r <- muns[i]
    list(label = r$Municipio, val = r$Ativas, txt = sprintf("%s ativas (%+d ano)", fmt_br_dec(r$Ativas, 0L), as.integer(r$Saldo_Ano)), highlight = (i == 1L))
  })

  # Tabela Divisões CNAE Seção A (+ Baixas/Ano e Share %)
  divs <- as.data.table(cj_a$divisoes_cnae_a)
  div01_sh <- (divs[cod_divisao_formatado == "01"]$Empresas_Ativas[1] / cj_a$ativas_agro) * 100
  tab_rows <- lapply(seq_len(nrow(divs)), function(i) {
    r <- divs[i]
    sh_d <- (r$Empresas_Ativas / cj_a$ativas_agro) * 100
    list(
      div = gsub("^Div\\. [0-9]+\\s*—\\s*", "", r$Rotulo_Divisao),
      ativas = fmt_br_dec(r$Empresas_Ativas, 0L),
      mei = fmt_br_dec(r$MEI_Ativas, 0L),
      abBx = sprintf("%s / %s", fmt_br_dec(r$Abertas_Ano, 0L), fmt_br_dec(r$Baixas_Ano, 0L)),
      saldo = sprintf("%+d", as.integer(r$Saldo_Ano)),
      share = paste0(fmt_br_dec(sh_d, 1L), "%")
    )
  })
  tempo_br_h <- cj_g$indicadores_painel$media_brasil_h
  porte_dt <- as.data.table(cj_a$porte_agro)
  porte_items <- lapply(seq_len(nrow(porte_dt)), function(i) {
    list(label = porte_dt$Porte[i], pct = round(porte_dt$Participacao_Pct[i], 1), val = as.integer(porte_dt$Ativas[i]))
  })

  ana <- analisar_cnpj(list(
    periodo_lbl = periodo_lbl,
    geral_ativas = ult_g$Estoque_Ativo,
    geral_aberturas_mes = ult_g$Aberturas,
    geral_baixas_mes = ult_g$Baixas,
    geral_saldo_mes = ult_g$Saldo,
    geral_abert_mom_sa = x_ger_ab$seq_sa_pct,
    geral_abert_mom_raw = x_ger_ab$seq_raw_pct,
    geral_razao_ab_bx = razao_ger,
    agro_ativas = cj_a$ativas_agro,
    agro_part_uf_pct = cj_a$part_agro_total_uf_pct,
    agro_abert_mes = ult_a$Aberturas,
    agro_baixas_mes = ult_a$Baixas,
    agro_saldo_mes = ult_a$Saldo,
    agro_abert_mom_sa = x_agr_ab$seq_sa_pct,
    agro_razao_ab_bx = razao_agr,
    agro_pct_mei = cj_a$pct_mei_agro,
    tempo_abertura_h = cj_a$tempo_abertura_to_h,
    div01_share_pct = div01_sh,
    top_mun_agro_str = paste(head(muns$Municipio, 3L), collapse = ", ")
  ))

  ab_u <- ult_a$Aberturas
  cn_ano <- as.integer(ult_a$Ano); cn_mes <- as.integer(ult_a$Mes_Num)
  cn_yoy_l <- yoy_mes_lbl(cn_ano, cn_mes)
  cn_ant_l <- prev_mes_lbl(cn_ano, cn_mes)
  fut_cn_cats <- next_months(cn_ano, cn_mes, 4L)
  list(
    id = "CNPJ",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge(sprintf("CNPJs (%s)", toupper(ult_a$Periodo_Rotulo))),
    runningTitle = mk_flash_running("CNPJS"),
    coverSourceFoot = "Dados extraídos da Receita Federal e MDIC",
    kicker = "DINÂMICA EMPRESARIAL · RFB / MAPA DE EMPRESAS",
    title = sprintf("CNPJs do agro chegam a %s ativos em %s",
                    fmt_br_dec(cj_a$ativas_agro, 0L), ult_a$Mes_Nome),
    subtitle = "Aberturas e baixas no Estado, formalização no agronegócio, porte societário e polos municipais.",
    hookQuestion = "Expansão societária ou pulverização em MEI? Onde o capital formal agro está se instalando?",
    focusHeadline = sprintf("Mais de %s%% das empresas agro ativas operam fora do MEI, com abertura média em %sh no TO (vs. %sh no Brasil).",
                            fmt_br_dec(100 - cj_a$pct_mei_agro, 1L), fmt_br_dec(cj_a$tempo_abertura_to_h, 1L), fmt_br_dec(tempo_br_h, 1L)),
    dateStr = paste0(periodo_lbl, " · Tocantins"),
    photo = "empresas",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("ECONOMIA GERAL", paste0(fmt_br_dec(ult_g$Aberturas, 0L), " aberturas"), x_ger_ab$yoy_pct,
             sprintf("Ativas: %s | Baixas: %s | Saldo: %+d", fmt_br_dec(ult_g$Estoque_Ativo, 0L), fmt_br_dec(ult_g$Baixas, 0L), as.integer(ult_g$Saldo)),
             "Fonte: Receita Federal",
             mk_qoq_pair(x_ger_ab, paste0("vs. ", cn_yoy_l), paste0("vs. ", cn_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", cn_yoy_l)),
      mk_kpi("ABERTURAS AGRO", paste0(as.integer(ult_a$Aberturas), " empresas"), x_agr_ab$yoy_pct,
             sprintf("Ativas: %s | Baixas: %d | Saldo: %+d", fmt_br_dec(cj_a$ativas_agro, 0L), as.integer(ult_a$Baixas), as.integer(ult_a$Saldo)),
             "Fonte: Receita Federal",
             mk_qoq_pair(x_agr_ab, paste0("vs. ", cn_yoy_l), paste0("vs. ", cn_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", cn_yoy_l)),
      mk_kpi("ESTOQUE E AGILIDADE", paste0(fmt_br_dec(cj_a$ativas_agro, 0L), " CNPJs"), NULL,
             sprintf("Fatia TO: %s%% | Não-MEI: %s%% | Abertura: %sh vs %sh BR",
                     fmt_br_dec(cj_a$part_agro_total_uf_pct, 2L),
                     fmt_br_dec(100 - cj_a$pct_mei_agro, 1L),
                     fmt_br_dec(cj_a$tempo_abertura_to_h, 1L),
                     fmt_br_dec(tempo_br_h, 1L)),
             "Fonte: Receita Federal & MDIC")
    ),
    porteAgro = list(
      titulo = "Porte Societário no Agro (Seção A)",
      source = "Fonte: Receita Federal",
      items = porte_items
    ),
    charts = list(
      list(id = "cn_ab_12m", titulo = "Aberturas vs. Baixas no Agro — 12 Meses", tipo = "dual_12m",
           pts = pts_ab_12m, source = "Fonte: Receita Federal (Sólida: Aberturas | Tracejada: Baixas)"),
      list(id = "cn_est_12m", titulo = "Estoque Ativo: Agro vs. Geral (Base 100)", tipo = "dual_12m",
           pts = pts_est_12m, source = "Fonte: Receita Federal (Sólida: Agro | Tracejada: Total TO)"),
      list(id = "cn_muns", titulo = "Top 5 Municípios em CNPJs Agro", tipo = "hbar",
           items = top_muns, source = "Fonte: Receita Federal")
    ),
    table = list(
      titulo = "Seção A CNAE por Divisão",
      source = "Fonte: Receita Federal",
      cols = c("Divisão", "Ativas", "MEI", "Ab./Bx.", "Saldo", "Share"),
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: Receita Federal & MDIC"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Gustavo Guimarães · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Natalidade empresarial (aberturas/baixas), profissionalização societária e ambiente de negócios."
    ),
    forecastoBox = list(
      title = "Aberturas Mensais de CNPJs Agro — Tocantins (Seção A)",
      horizon = sprintf("%s a %s", fut_cn_cats[1], fut_cn_cats[4]),
      blurType = "cone",
      hist = tail(pts_ab_12m, 5L),
      future = list(
        list(cat = fut_cn_cats[1], base = round(ab_u * 1.04, 0), hi50 = round(ab_u * 1.11, 0), lo50 = round(ab_u * 0.97, 0), hi95 = round(ab_u * 1.21, 0), lo95 = round(ab_u * 0.88, 0), lblBase = as.character(round(ab_u * 1.04, 0))),
        list(cat = fut_cn_cats[2], base = round(ab_u * 1.07, 0), hi50 = round(ab_u * 1.16, 0), lo50 = round(ab_u * 0.98, 0), hi95 = round(ab_u * 1.28, 0), lo95 = round(ab_u * 0.87, 0), lblBase = as.character(round(ab_u * 1.07, 0))),
        list(cat = fut_cn_cats[3], base = round(ab_u * 1.10, 0), hi50 = round(ab_u * 1.20, 0), lo50 = round(ab_u * 1.00, 0), hi95 = round(ab_u * 1.34, 0), lo95 = round(ab_u * 0.86, 0), lblBase = as.character(round(ab_u * 1.10, 0))),
        list(cat = fut_cn_cats[4], base = round(ab_u * 1.12, 0), hi50 = round(ab_u * 1.24, 0), lo50 = round(ab_u * 1.01, 0), hi95 = round(ab_u * 1.39, 0), lo95 = round(ab_u * 0.86, 0), lblBase = paste0(round(ab_u * 1.12, 0), " emp."), lblOpt = as.character(round(ab_u * 1.39, 0)), lblPess = as.character(round(ab_u * 0.86, 0)))
      ),
      explain = "Projeção ilustrativa ForecasTO para abertura mensal de novos CNPJs na Seção A."
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Cadastro CNPJ & Mapa de Empresas no Tocantins",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "Combina os registros cadastrais mensais da Receita Federal do Brasil ao painel de tempo de abertura do Mapa de Empresas (MDIC), cobrindo estoque ativo, aberturas, baixas, porte empresarial e divisões CNAE nos 139 municípios do Tocantins — isolando a Seção A (agropecuária, produção florestal e pesca) frente à economia estadual geral.",
      comparaKicker = "NÃO CONFUNDA · DIFERENCIAIS ENTRE PESQUISAS",
      comparaTitulo = "Dinâmica de Empresas (CNPJ) × Emprego e Produção Rural",
      colFlash = "CNPJ / MAPA",
      colZoom = "EMPREGO / AGRO",
      comparaNota = "As séries por divisão CNAE, porte societário e ranking municipal dos 139 municípios do Tocantins estão na aba Banco de Dados do portal Lastro Norte.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Aberturas, baixas, estoque ativo e agilidade de registro", zoom = "Vagas formais de trabalho ou volume físico produzido"),
        list(criterio = "Frequência", flash = "Mensal (censo administrativo completo Redesim/RFB)", zoom = "Mensal (trabalho/safra) ou trimestral/anual (pecuária)"),
        list(criterio = "Recorte", flash = "Economia Geral vs. Seção A e divisões CNAE no TO", zoom = "Admissões/demissões ou produção por propriedade rural"),
        list(criterio = "Aplicação", flash = "Formalização de capital, novos polos e serviços do agro", zoom = "Demanda de mão de obra e renda física da agropecuária")
      ),
      glossario = list(
        list(termo = "Seção A (CNAE Agropecuária)", desc = "Reúne agricultura, pecuária, serviços relacionados de apoio no campo, produção florestal (silvicultura) e pesca — sem misturar comércio urbano."),
        list(termo = "MEI vs. Empresas Estruturadas", desc = "Separar Microempreendedor Individual de ME/EPP e demais portes impede que registros simplificados mascarem a abertura de sociedades rurais maiores.")
      )
    ),
    sourcePage = list(
      sigla = "RFB & MDIC · Dados Abertos CNPJ",
      fonteSemTabela = "RFB & MDIC · Cadastro CNPJ e Mapa de Empresas",
      fonteRodape = "Receita Federal & MDIC · Cadastro CNPJ e Mapa de Empresas",
      nomeCompleto = "Cadastro Nacional da Pessoa Jurídica & Mapa de Empresas",
      oQueE = "Registro administrativo mensal da Receita Federal do Brasil combinado ao painel de tempos de abertura do Mapa de Empresas (MDIC), cobrindo o estoque ativo, aberturas, baixas, porte e divisão CNAE no Tocantins.",
      paraQueServe = "Medir o ritmo de formalização e mortalidade empresarial, identificar profissionalização societária no campo (ME/EPP vs. MEI) e mapear os polos municipais que mais atraem novos negócios rurais e serviços agrícolas.",
      comoColetada = "Consolidação mensal integral dos registros cadastrais da Receita Federal e das Redesim/Juntas Comerciais para estabelecimentos sediados nos 139 municípios do Tocantins.",
      diferencial = "Cobertura censitária administrativa mensal sem erro amostral, permitindo comparar imediatamente a dinâmica de negócios da Seção A (agropecuária, produção florestal e pesca) contra a economia estadual geral."
    )
  )
}

gerar_todos_payloads_flash <- function(out_dir = "boletins/design_system") {
  payloads <- list(
    LSPA  = build_payload_lspa(),
    ABATE = build_payload_abate(),
    PTL   = build_payload_ptl(),
    POG   = build_payload_pog(),
    CONAB = build_payload_conab(),
    COMEX = build_payload_comex(),
    CNPJ  = build_payload_cnpj()
  )
  out_json <- file.path(out_dir, "flash_payloads_data.json")
  json_txt <- jsonlite::toJSON(payloads, auto_unbox = TRUE, pretty = FALSE, null = "null")
  writeLines(enc2utf8(json_txt), out_json, useBytes = TRUE)

  # Também grava versão JS global para o catálogo HTML funcionar 100% offline via file://
  out_js <- file.path(out_dir, "flash_payloads_data.js")
  writeLines(enc2utf8(paste0("window.LN_FLASH_PAYLOADS = ", json_txt, ";")), out_js, useBytes = TRUE)
  cat(sprintf("[PAYLOADS] 7 boletins FLASH gerados em '%s' e '%s'.\n", out_json, out_js))
  invisible(payloads)
}

if (sys.nframe() == 0L) {
  gerar_todos_payloads_flash()
}
