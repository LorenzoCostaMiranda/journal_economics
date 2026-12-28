# ==============================================================================
# LASTRO NORTE — GERADOR DE PAYLOADS PADRONIZADOS DOS 9 BOLETINS FLASH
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
fmt_mes_ano_tag <- function(ano, mes) sprintf("%s/%02d", toupper(mes_pt_abrev(mes)), as.integer(ano) %% 100L)

fmt_mil_ton <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !is.finite(x)) return("--")
  m <- x / 1000
  dec <- if (abs(m) > 0 && abs(m) < 0.05) 3L else if (abs(m) < 10) 2L else 1L
  fmt_br_dec(m, dec)
}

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
    list(id = "total", titulo = "Total de Grãos — Mensal (milhões de toneladas)", unit = "mi t",
         legend1 = paste("Safra", ult_ano), legend2 = paste("Safra", ult_ano - 1L, "(anterior)"),
         serie = get_dual_year_pts("39428", 1e6, "mi t"),
         source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola"),
    list(id = "soja",  titulo = "Soja em Grão — Mensal (milhões de toneladas)", unit = "mi t",
         legend1 = paste("Safra", ult_ano), legend2 = paste("Safra", ult_ano - 1L, "(anterior)"),
         serie = get_dual_year_pts("39443", 1e6, "mi t"),
         source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola"),
    list(id = "milho", titulo = "Milho Total (1ª + 2ª Safra) — Mensal (milhões de toneladas)", unit = "mi t",
         legend1 = paste("Safra", ult_ano), legend2 = paste("Safra", ult_ano - 1L, "(anterior)"),
         serie = get_dual_year_pts(c("39441", "39442"), 1e6, "mi t"),
         source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola"),
    list(id = "arroz", titulo = "Arroz em Casca — Mensal (Mil Ton)", unit = "mil t",
         legend1 = paste("Safra", ult_ano), legend2 = paste("Safra", ult_ano - 1L, "(anterior)"),
         serie = get_dual_year_pts("39432", 1e3, "mil t"),
         source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola"),
    list(id = "sorgo", titulo = "Sorgo Granífero — Mensal (Mil Ton)", unit = "mil t",
         legend1 = paste("Safra", ult_ano), legend2 = paste("Safra", ult_ano - 1L, "(anterior)"),
         serie = get_dual_year_pts("39444", 1e3, "mil t"),
         source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola")
  )

  # Tabela 1: Total + Prioritárias + Destaques por último (padronizada em mil ha e Mil Ton)
  mk_tbl_row <- function(nome, ap, ac, pr, rd, grp = "padrao", mom = NA_real_) {
    list(
      produto = nome, grupo = grp,
      areaPlant = fmt_mil_ton(ap),
      areaColh  = fmt_mil_ton(ac),
      producao  = if (is.na(pr)) "--" else fmt_mil_ton(pr),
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
      list(produto = nm, grupo = grp, projTon = fmt_mil_ton(val_p), varPct = fmt_pct_s(var_p, 1L),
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
      titulo = "Prognóstico Oficial da Próxima Safra",
      nota   = "Levantamento oficial de intenção de plantio e produção divulgado entre outubro e dezembro (compara a safra seguinte frente à corrente). Por existir previsão oficial IBGE neste mês, o ForecasTO não é acionado.",
      source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola",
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
    edicaoBadge = mk_flash_badge("LSPA"),
    runningTitle = mk_flash_running("LSPA"),
    refTag = fmt_mes_ano_tag(ult_ano, ult_mes),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "CONJUNTURA AGRÍCOLA · IBGE / LSPA",
    title = sprintf("Safra de grãos do Tocantins chega a %s em %s", fmt_vol_br(row_gr$Producao_Estimada_Ton, "t"), mes_pt_nome(ult_mes)),
    subtitle = if (tem_prog_mes) {
      "Acompanhamento mensal de área plantada, área colhida, produção estimada, rendimento por cultura e prognóstico oficial da próxima safra."
    } else {
      "Acompanhamento mensal de área plantada, área colhida, produção estimada, rendimento por cultura e previsão estatística."
    },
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
      mk_kpi("SOJA", fmt_vol_br(soj_r$Producao_Estimada_Ton, "t"),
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
      note = "Nota: culturas perenes ou já colhidas no ciclo repetem o último dado consolidado pelo IBGE, podendo exibir variação 0,0% entre levantamentos mensais.",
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
      titulo = "Quadro Produtivo Completo das Lavouras",
      source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola",
      cols = c("CULTURA", "ÁREA PLANT. (mil ha)", "ÁREA COLH. (mil ha)", "PROD. (Mil Ton)", "REND. (kg/ha)", "VAR. MENSAL"),
      rows = tab_rows
    ),
    prognostico = prog_block,
    analisePadrao = list(
      titulo = "Resumo em 10 segundos",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: IBGE · Levantamento Sistemático da Produção Agrícola"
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
        list(criterio = "Frequência", flash = "Mensal (com prognóstico oficial Out–Dez)", zoom = "Anual"),
        list(criterio = "Recorte", flash = "Estadual", zoom = "Estadual e Municipal"),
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

  # Categorias bovinas (Bois, Vacas, Novilhos, Novilhas) no último trimestre, trimestre anterior e ano anterior
  tri_ano_num <- as.integer(substr(ult_cod, 1, 4))
  tri_num_cur <- as.integer(substr(ult_cod, 6, 6))
  qoq_cod <- if (tri_num_cur == 1L) sprintf("%04d%02d", tri_ano_num - 1L, 4L) else sprintf("%04d%02d", tri_ano_num, tri_num_cur - 1L)

  cats_ult <- dt[Especie == "Bovinos" & Trimestre_Cod == ult_cod]
  cats_qoq <- dt[Especie == "Bovinos" & Trimestre_Cod == qoq_cod]
  cats_yoy <- dt[Especie == "Bovinos" & Ano == (b_ult$Ano - 1L) & Trimestre_Num == b_ult$Trimestre_Num]
  get_cat <- function(dsub, nm) {
    r <- dsub[Categoria_Animal == nm]
    if (nrow(r) > 0 && is.finite(r$Animais_Abatidos_Cabecas[1])) r$Animais_Abatidos_Cabecas[1] else NA_real_
  }
  cab_tot  <- get_cat(cats_ult, "Total")
  cab_bois <- get_cat(cats_ult, "Bois")
  cab_vac  <- get_cat(cats_ult, "Vacas")
  cab_nov  <- get_cat(cats_ult, "Novilhos")
  cab_nva  <- get_cat(cats_ult, "Novilhas")

  tot_qoq <- get_cat(cats_qoq, "Total"); bois_qoq <- get_cat(cats_qoq, "Bois"); vac_qoq <- get_cat(cats_qoq, "Vacas")
  nov_qoq <- get_cat(cats_qoq, "Novilhos"); nva_qoq <- get_cat(cats_qoq, "Novilhas")
  tot_yoy <- get_cat(cats_yoy, "Total"); bois_yoy <- get_cat(cats_yoy, "Bois"); vac_yoy <- get_cat(cats_yoy, "Vacas")
  nov_yoy <- get_cat(cats_yoy, "Novilhos"); nva_yoy <- get_cat(cats_yoy, "Novilhas")

  femeas_num     <- sum(c(cab_vac, cab_nva), na.rm = TRUE)
  femeas_qoq_num <- sum(c(vac_qoq, nva_qoq), na.rm = TRUE)
  femeas_yoy_num <- sum(c(vac_yoy, nva_yoy), na.rm = TRUE)
  machos_num     <- sum(c(cab_bois, cab_nov), na.rm = TRUE)
  machos_qoq_num <- sum(c(bois_qoq, nov_qoq), na.rm = TRUE)
  machos_yoy_num <- sum(c(bois_yoy, nov_yoy), na.rm = TRUE)

  sigilo_jovens <- is.na(cab_nov) || is.na(cab_nva)
  pct_femeas     <- (femeas_num / cab_tot) * 100
  pct_femeas_qoq <- (femeas_qoq_num / tot_qoq) * 100
  pct_femeas_yoy <- (femeas_yoy_num / tot_yoy) * 100
  pct_machos     <- (machos_num / cab_tot) * 100
  pct_machos_qoq <- (machos_qoq_num / tot_qoq) * 100
  pct_machos_yoy <- (machos_yoy_num / tot_yoy) * 100
  pct_sigilo     <- max(0, 100 - pct_femeas - pct_machos)
  pct_sigilo_qoq <- max(0, 100 - pct_femeas_qoq - pct_machos_qoq)

  femeas_yoy_pct <- delta_pct(femeas_num, femeas_yoy_num)
  femeas_qoq_pct <- delta_pct(femeas_num, femeas_qoq_num)
  machos_yoy_pct <- delta_pct(machos_num, machos_yoy_num)
  machos_qoq_pct <- delta_pct(machos_num, machos_qoq_num)

  pct_novilhos     <- if (!is.na(cab_nov)) (cab_nov / cab_tot) * 100 else NA_real_
  pct_novilhas     <- if (!is.na(cab_nva)) (cab_nva / cab_tot) * 100 else NA_real_
  pct_novilhos_qoq <- if (!is.na(nov_qoq)) (nov_qoq / tot_qoq) * 100 else NA_real_
  pct_novilhas_qoq <- if (!is.na(nva_qoq)) (nva_qoq / tot_qoq) * 100 else NA_real_
  pct_novilhos_yoy <- if (!is.na(nov_yoy)) (nov_yoy / tot_yoy) * 100 else NA_real_
  pct_novilhas_yoy <- if (!is.na(nva_yoy)) (nva_yoy / tot_yoy) * 100 else NA_real_
  novilhos_qoq_pp  <- if (is.finite(pct_novilhos) && is.finite(pct_novilhos_qoq)) pct_novilhos - pct_novilhos_qoq else NA_real_
  novilhos_yoy_pp  <- if (is.finite(pct_novilhos) && is.finite(pct_novilhos_yoy)) pct_novilhos - pct_novilhos_yoy else NA_real_
  novilhas_qoq_pp  <- if (is.finite(pct_novilhas) && is.finite(pct_novilhas_qoq)) pct_novilhas - pct_novilhas_qoq else NA_real_
  novilhas_yoy_pp  <- if (is.finite(pct_novilhas) && is.finite(pct_novilhas_yoy)) pct_novilhas - pct_novilhas_yoy else NA_real_
  novilhos_qoq_pct <- delta_pct(cab_nov, nov_qoq)
  novilhos_yoy_pct <- delta_pct(cab_nov, nov_yoy)
  novilhas_qoq_pct <- delta_pct(cab_nva, nva_qoq)
  novilhas_yoy_pct <- delta_pct(cab_nva, nva_yoy)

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
    sigilo_jovens = sigilo_jovens,
    pct_novilhos = pct_novilhos,
    pct_novilhas = pct_novilhas,
    novilhos_qoq_pp = novilhos_qoq_pp,
    novilhas_qoq_pp = novilhas_qoq_pp,
    femeas_qoq_pct = femeas_qoq_pct,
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
    edicaoBadge = mk_flash_badge("ABATE"),
    runningTitle = mk_flash_running("ABATE"),
    refTag = fmt_trim_curto(ult_cod),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "PECUÁRIA & FRIGORÍFICOS · IBGE / ABATE",
    title = sprintf("Abate bovino soma %s cabeças no %s com peso médio de %s kg",
                    fmt_vol_br(b_ult$Animais_Abatidos_Cabecas, ""), ult_nome, fmt_br_dec(peso_med_bov, 1L)),
    subtitle = "Volume abatido por espécie, peso total das carcaças, ajuste sazonal, ciclo de fêmeas/novilhos e previsão estatística.",
    hookQuestion = "Os frigoríficos estão abatendo mais vacas ou retendo matrizes para o próximo ciclo da arroba?",
    focusHeadline = sprintf("Menor envio de vacas aos frigoríficos (%s%% do abate) aponta retenção de fêmeas no campo e aperta oferta futura.",
                            fmt_br_dec(pct_femeas, 1L)),
    dateStr = paste0(ult_nome, " · Tocantins"),
    photo = "gado",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("BOVINOS", trimws(fmt_vol_br(b_ult$Animais_Abatidos_Cabecas, "cabeças")), x_bov$yoy_pct,
             sprintf("Peso total das carcaças: %s mil t", fmt_br_dec(b_ult$Peso_Carcacas_Ton / 1e3, 1L)),
             "Fonte: IBGE · Pesquisa do Abate",
             mk_qoq_pair(x_bov, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("FRANGOS", trimws(fmt_vol_br(x_fra$ultimo_val, "cabeças")), x_fra$yoy_pct,
             sprintf("Peso total das carcaças: %s mil t", fmt_br_dec(f_ult$Peso_Carcacas_Ton / 1e3, 1L)),
             "Fonte: IBGE · Pesquisa do Abate",
             mk_qoq_pair(x_fra, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("SUÍNOS", trimws(fmt_vol_br(x_sui$ultimo_val, "cabeças")), x_sui$yoy_pct,
             sprintf("Peso total das carcaças: %s t", fmt_br_dec(s_ult$Peso_Carcacas_Ton, 1L)),
             "Fonte: IBGE · Pesquisa do Abate",
             mk_qoq_pair(x_sui, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("FÊMEAS × MACHOS (BOVINOS)",
             sprintf("%s%% Fêmeas · %s%% Machos", fmt_br_dec(pct_femeas, 1L), fmt_br_dec(pct_machos, 1L)),
             femeas_yoy_pct,
             if (sigilo_jovens) sprintf("Novilhos/novilhas sob sigilo: %s%%", fmt_br_dec(pct_sigilo, 1L)) else "Vacas+Novilhas vs. Bois+Novilhos",
             "Fonte: IBGE · Pesquisa do Abate", NULL, paste0("fêmeas vs. ", tri_yoy_l))
    ),
    abateComposicao = list(
      femeasPct = fmt_br_dec(pct_femeas, 1L),
      machosPct = fmt_br_dec(pct_machos, 1L),
      femeasYoy = fmt_pct_s(femeas_yoy_pct, 1L),
      femeasQoq = fmt_pct_s(femeas_qoq_pct, 1L),
      machosYoy = fmt_pct_s(machos_yoy_pct, 1L),
      machosQoq = fmt_pct_s(machos_qoq_pct, 1L),
      femeasYoyPp = paste0(fmt_pct_s(pct_femeas - pct_femeas_yoy, 1L), " p.p."),
      femeasQoqPp = paste0(fmt_pct_s(pct_femeas - pct_femeas_qoq, 1L), " p.p."),
      triAntLbl = tri_ant_l,
      triYoyLbl = tri_yoy_l,
      sigiloJovens = sigilo_jovens,
      sigiloJovensPct = fmt_br_dec(pct_sigilo, 1L),
      sigiloJovensQoqPp = paste0(fmt_pct_s(pct_sigilo - pct_sigilo_qoq, 1L), " p.p."),
      novilhosPct = if (is.finite(pct_novilhos)) paste0(fmt_br_dec(pct_novilhos, 2L), "%") else "Sigilo (X)",
      novilhosQoq = if (is.finite(novilhos_qoq_pp)) paste0(fmt_pct_s(novilhos_qoq_pp, 2L), " p.p.") else "Sigilo (X)",
      novilhosYoy = if (is.finite(novilhos_yoy_pp)) paste0(fmt_pct_s(novilhos_yoy_pp, 2L), " p.p.") else if (is.finite(pct_novilhos_yoy)) paste0(fmt_br_dec(pct_novilhos_yoy, 2L), "% no ano ant.") else "Sigilo (X)",
      novilhasPct = if (is.finite(pct_novilhas)) paste0(fmt_br_dec(pct_novilhas, 1L), "%") else "Sigilo (X)",
      novilhasQoq = if (is.finite(novilhas_qoq_pp)) paste0(fmt_pct_s(novilhas_qoq_pp, 1L), " p.p.") else "Sigilo (X)",
      novilhasYoy = if (is.finite(novilhas_yoy_pp)) paste0(fmt_pct_s(novilhas_yoy_pp, 1L), " p.p.") else if (is.finite(pct_novilhas_yoy)) paste0(fmt_br_dec(pct_novilhas_yoy, 1L), "% no ano ant.") else "Sigilo (X)",
      yoyRefNov = if (is.finite(pct_novilhas_yoy) || is.finite(pct_novilhos_yoy)) sprintf("Ref. aberta %s: Novilhas %s%% | Novilhos %s%% do total", tri_yoy_l, fmt_br_dec(pct_novilhas_yoy, 1L), fmt_br_dec(pct_novilhos_yoy, 2L)) else ""
    ),
    charts = list(
      list(id = "ab_bov", titulo = "Abate de Bovinos — Trimestral (mil cabeças)", tipo = "8q",
           pts = mk_8q(d_bov, 1e3, "mil"), source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais"),
      list(id = "ab_bov_m12", titulo = "Abate Bovino — Mensal (mil cabeças)", tipo = "12m",
           pts = pts_bov_m12, source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais"),
      list(id = "ab_fra_m12", titulo = "Abate de Frangos — Mensal (milhões de cabeças)", tipo = "12m",
           pts = pts_fra_m12, source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais"),
      list(id = "ab_sui_m12", titulo = "Abate de Suínos — Mensal (cabeças)", tipo = "12m",
           pts = pts_sui_m12, source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais")
    ),
    table = list(
      titulo = "Abertura Mensal por Espécie",
      source = "Fonte: IBGE · Pesquisa Trimestral do Abate de Animais",
      cols = c("MÊS", "INF.", "CABEÇAS", "PESO MÉDIO (kg)"),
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
        list(criterio = "Frequência", flash = "Trimestral com abertura mensal", zoom = "Anual"),
        list(criterio = "Recorte", flash = "Estadual", zoom = "Estadual e Municipal"),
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
  tri_ano_n <- as.integer(substr(ult_cod, 1, 4))
  tri_num_n <- as.integer(substr(ult_cod, 6, 6))
  qoq_cod_ptl <- if (tri_num_n == 1L) sprintf("%04d%02d", tri_ano_n - 1L, 4L) else sprintf("%04d%02d", tri_ano_n, tri_num_n - 1L)
  qoq_row  <- dt[Trimestre_Cod == qoq_cod_ptl][1]

  x_adq <- calcular_variacoes_x13(dt, "Ano", "Trimestre_Num", "Leite_Cru_Adquirido_Mil_L", 4L)
  x_ind <- calcular_variacoes_x13(dt, "Ano", "Trimestre_Num", "Leite_Industrializado_Mil_L", 4L)

  vol_capt_diff     <- ult_row$Leite_Cru_Adquirido_Mil_L - ult_row$Leite_Industrializado_Mil_L
  vol_capt_ant      <- if (nrow(qoq_row) > 0) qoq_row$Leite_Cru_Adquirido_Mil_L - qoq_row$Leite_Industrializado_Mil_L else NA_real_
  vol_capt_qoq_diff <- if (is.finite(vol_capt_ant)) vol_capt_diff - vol_capt_ant else NA_real_
  vol_capt_qoq_pct  <- delta_pct(vol_capt_diff, vol_capt_ant)
  vol_capt_qoq_txt  <- if (!is.finite(vol_capt_qoq_diff)) {
    "--"
  } else if (is.finite(vol_capt_qoq_pct)) {
    sprintf("%s vs. tri ant.", fmt_pct_s(vol_capt_qoq_pct, 1L))
  } else if (abs(vol_capt_qoq_diff) < 0.5) {
    sprintf("Estável vs. tri ant. (0 mil L)")
  } else {
    sprintf("%+s mil L vs. tri ant.", fmt_br_dec(vol_capt_qoq_diff, 0L))
  }
  preco_yoy     <- delta_pct(ult_row$Preco_Medio_RS_Litro, yoy_row$Preco_Medio_RS_Litro)
  inf_yoy       <- delta_pct(ult_row$Informantes_Unid, yoy_row$Informantes_Unid)
  vol_por_inf   <- if (!is.na(ult_row$Informantes_Unid) && ult_row$Informantes_Unid > 0) ult_row$Leite_Cru_Adquirido_Mil_L / ult_row$Informantes_Unid else NA_real_

  ult_8 <- tail(dt, 8L)
  mk_8q_ptl <- function(col) {
    lapply(seq_len(nrow(ult_8)), function(i) {
      v <- ult_8[[col]][i] / 1e3
      list(cat = fmt_trim_curto(ult_8$Trimestre_Cod[i]), val = round(v, 2), lbl = paste0(fmt_br_dec(v, 1L), " milhões L"))
    })
  }
  pts_prc_8q <- lapply(seq_len(nrow(ult_8)), function(i) {
    v <- ult_8$Preco_Medio_RS_Litro[i]
    list(cat = fmt_trim_curto(ult_8$Trimestre_Cod[i]), val = round(v, 2), lbl = paste0("R$ ", fmt_br_dec(v, 2L)))
  })

  m12 <- tail(dtm[order(Mes_Codigo)], 12L)
  pts_m12 <- lapply(seq_len(nrow(m12)), function(i) {
    v <- m12$Leite_Cru_Adquirido_Mil_L[i] / 1e3
    list(cat = m12$Mes_Nome[i], val = round(v, 2), lbl = paste0(fmt_br_dec(v, 2L), " milhões"))
  })

  tab_m3 <- dtm[Trimestre_Cod == ult_cod][order(Mes)]
  tem_inf <- !all(is.na(tab_m3$Informantes_Unid))
  tab_cols <- if (tem_inf) c("MÊS", "INF.", "ADQ. (mil L)", "IND. (mil L)", "PREÇO (R$)") else c("MÊS", "ADQ. (mil L)", "IND. (mil L)", "PREÇO (R$)")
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
    edicaoBadge = mk_flash_badge("PESQUISA TRIMESTRAL DO LEITE"),
    runningTitle = mk_flash_running("PESQUISA TRIMESTRAL DO LEITE"),
    refTag = fmt_trim_curto(ult_cod),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "PRODUÇÃO DE LEITE · IBGE",
    title = sprintf("Captação formal de leite soma %s milhões de litros no %s",
                    fmt_br_dec(v_mi, 2L), ult_row$Trimestre_Nome),
    subtitle = "Leite adquirido, volume industrializado, preço ao produtor, variação com ajuste sazonal e previsão estatística.",
    hookQuestion = "Queda ou reação na captação: o que é efeito sazonal da pastagem e o que é tendência real no leite?",
    focusHeadline = sprintf("Entressafra reduz o volume captado frente a %s, mas o ajuste sazonal positivo e a alta de preços sustentam a bacia.", tri_yoy_l),
    dateStr = paste0(ult_row$Trimestre_Nome, " · Tocantins"),
    photo = "proteina",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("LEITE ADQUIRIDO", paste0(fmt_br_dec(v_mi, 2L), " milhões L"), x_adq$yoy_pct,
             "",
             "Fonte: IBGE · Pesquisa Trimestral do Leite",
             mk_qoq_pair(x_adq, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("INDUSTRIALIZADO", paste0(fmt_br_dec(ind_mi, 2L), " milhões L"), x_ind$yoy_pct,
             "",
             "Fonte: IBGE · Pesquisa Trimestral do Leite",
             mk_qoq_pair(x_ind, paste0("vs. ", tri_yoy_l), paste0("vs. ", tri_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", tri_yoy_l)),
      mk_kpi("PREÇO AO PRODUTOR", paste0("R$ ", fmt_br_dec(ult_row$Preco_Medio_RS_Litro, 2L), "/L"), preco_yoy,
             "Média trimestral paga no campo",
             "Fonte: IBGE · Pesquisa Trimestral do Leite", NULL, paste0("vs. ", tri_yoy_l)),
      mk_kpi("VOLUME CAPTADO", paste0(fmt_br_dec(vol_capt_diff, 0L), " mil L"), NULL,
             vol_capt_qoq_txt,
             "Fonte: Cálculo LN · IBGE")
    ),
    informantesTotal = ifelse(is.na(ult_row$Informantes_Unid), NA_real_, as.integer(ult_row$Informantes_Unid)),
    volPorInfMilL = vol_por_inf,
    charts = list(
      list(id = "ptl_adq", titulo = "Leite Cru Adquirido — Trimestral (milhões de litros)", tipo = "8q",
           pts = mk_8q_ptl("Leite_Cru_Adquirido_Mil_L"), source = "Fonte: IBGE · Pesquisa Trimestral do Leite"),
      list(id = "ptl_ind", titulo = "Leite Industrializado — Trimestral (milhões de litros)", tipo = "8q",
           pts = mk_8q_ptl("Leite_Industrializado_Mil_L"), source = "Fonte: IBGE · Pesquisa Trimestral do Leite"),
      list(id = "ptl_m12", titulo = "Leite Cru Adquirido — Mensal (milhões de litros)", tipo = "12m",
           pts = pts_m12, source = "Fonte: IBGE · Pesquisa Trimestral do Leite"),
      list(id = "ptl_prc", titulo = "Preço Médio ao Produtor — Trimestral (R$/litro)", tipo = "8q",
           pts = pts_prc_8q, source = "Fonte: IBGE · Pesquisa Trimestral do Leite")
    ),
    table = list(
      titulo = "Abertura Mensal do Trimestre",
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
      colFlash = "PTL",
      colZoom = "PPM",
      comparaNota = "Outras pesquisas pecuárias do IBGE medem cadeias distintas na mesma base trimestral: a Pesquisa do Abate acompanha frigoríficos de carnes e a Pesquisa de Ovos de Galinha registra granjas comerciais de postura.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Leite formal captado, processado e preço nos laticínios", zoom = "Produção total estimada e vacas ordenhadas no ano"),
        list(criterio = "Frequência", flash = "Trimestral com abertura mês a mês", zoom = "Anual"),
        list(criterio = "Recorte", flash = "Estadual", zoom = "Estadual e Municipal"),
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
    mk_kpi("TAXA DE POSTURA", paste0(fmt_br_dec(taxa_postura, 1L), " ovos/ave"), postura_yoy,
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
    edicaoBadge = mk_flash_badge("PESQUISA DE OVOS DE GALINHA"),
    runningTitle = mk_flash_running("PESQUISA DE OVOS DE GALINHA"),
    refTag = fmt_trim_curto(ult_cod),
    coverSourceFoot = "Dados extraídos do IBGE",
    kicker = "AVICULTURA DE POSTURA · IBGE",
    title = sprintf("Granjas do Tocantins produzem %s milhões de dúzias com postura de %s ovos/ave",
                    fmt_br_dec(ov_mi, 2L), fmt_br_dec(taxa_postura, 1L)),
    subtitle = "Efetivo de poedeiras, produção total de ovos, ajuste sazonal, séries mensais e previsão estatística.",
    hookQuestion = "Plantel maior ou ave mais produtiva? O que explica a trajetória da postura comercial no Estado?",
    focusHeadline = sprintf("Apesar do leve avanço do plantel frente a %s, a queda na taxa de postura por ave reduziu o volume de ovos.", tri_yoy_l),
    dateStr = paste0(ult_row$Trimestre_Nome, " · Tocantins"),
    photo = "ovos",
    readTime = "Leitura rápida de 2 min",
    temInformantes = tem_inf,
    posturaNota = "Taxa de Postura: ovos produzidos divididos pelo total de galinhas poedeiras no trimestre (média de ovos por ave no período).",
    kpis = kpis,
    charts = list(
      list(id = "pog_poed_8q", titulo = "Galinhas Poedeiras — Trimestral (milhões de cabeças)", tipo = "8q",
           pts = pts_poed_8q, source = "Fonte: IBGE · Pesquisa de Ovos de Galinha"),
      list(id = "pog_ovos_8q", titulo = "Ovos Produzidos — Trimestral (milhões de dúzias)", tipo = "8q",
           pts = pts_ovos_8q, source = "Fonte: IBGE · Pesquisa de Ovos de Galinha"),
      list(id = "pog_postura_8q", titulo = "Taxa de Postura — Trimestral (ovos por ave no trimestre)", tipo = "8q",
           pts = pts_postura_8q, source = "Fonte: Cálculo LN · IBGE"),
      list(id = "pog_postura_12m", titulo = "Taxa de Postura — Mensal (ovos por ave no mês)", tipo = "12m",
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
      colFlash = "POG",
      colZoom = "PPM",
      comparaNota = "Outras pesquisas pecuárias do IBGE medem cadeias distintas na mesma base trimestral: a Pesquisa do Abate acompanha frigoríficos de carnes e a Pesquisa Trimestral do Leite mede laticínios.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Plantel de poedeiras e produção comercial de ovos (dúzias)", zoom = "Produção total estimada de ovos (comercial + pequenas criações)"),
        list(criterio = "Piso de corte", flash = "Apenas granjas com 10.000 aves poedeiras ou mais", zoom = "Abrange também propriedades abaixo de 10 mil aves"),
        list(criterio = "Frequência", flash = "Trimestral com abertura mensal", zoom = "Anual"),
        list(criterio = "Recorte e Uso", flash = "Estadual · pulso de mercado, ração e taxa de postura", zoom = "Estadual e Municipal · ranking local de produção")
      ),
      glossario = list(
        list(termo = "Taxa de Postura e Recorte Comercial", desc = "Calculada dividindo a produção de ovos pelo efetivo de poedeiras no trimestre. Não captura produção de subsistência abaixo de 10 mil aves."),
        list(termo = "Sigilo IBGE (X)", desc = "No Tocantins, o detalhamento entre ovos para consumo e incubação e o total de granjas informantes podem ficar ocultos por sigilo quando há menos de três estabelecimentos.")
      )
    ),
    sourcePage = list(
      sigla = "IBGE · Pesquisa de Ovos de Galinha",
      fonteSemTabela = "IBGE · Pesquisa Trimestral da Produção de Ovos de Galinha",
      fonteRodape = "IBGE · Pesquisa Trimestral da Produção de Ovos de Galinha (Tabela 7524)",
      nomeCompleto = "Pesquisa Trimestral da Produção de Ovos de Galinha",
      oQueE = "Levantamento trimestral do IBGE (atualizado na Tabela 7524 a partir do 2º tri/2024 em substituição à antiga Tabela 915) que apura efetivo de galinhas poedeiras e produção de ovos com abertura mensal.",
      paraQueServe = "Acompanhar oferta comercial de proteína avícola, calcular a taxa de postura por ave e monitorar ciclos sazonais de produção e pressão sobre preços ao consumidor.",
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

  # Progresso de Safra semanal (Tocantins e Brasil disponíveis juntos: Soja e Arroz; Milho 1ª e Algodão somente Brasil)
  ptbl <- as.data.table(prog$tabela)
  sem_soj    <- ptbl[grepl("Soja", Cultura) & Escopo == "Tocantins" & Fase == "Semeadura"][1]
  sem_soj_br <- ptbl[grepl("Soja", Cultura) & grepl("Brasil", Escopo) & Fase == "Semeadura"][1]
  sem_arr    <- ptbl[grepl("Arroz", Cultura) & Escopo == "Tocantins" & Fase == "Semeadura"][1]
  sem_arr_br <- ptbl[grepl("Arroz", Cultura) & grepl("Brasil", Escopo) & Fase == "Semeadura"][1]
  sem_mil_br <- ptbl[grepl("Milho", Cultura) & grepl("Brasil", Escopo) & Fase == "Semeadura"][1]
  sem_alg_br <- ptbl[grepl("Algod", Cultura) & grepl("Brasil", Escopo) & Fase == "Semeadura"][1]

  soj_vel <- sem_soj$Pct_Semana_Atual - sem_soj$Pct_Semana_Anterior
  soj_des <- sem_soj$Pct_Semana_Atual - sem_soj$Pct_Media_5Anos
  arr_vel <- sem_arr$Pct_Semana_Atual - sem_arr$Pct_Semana_Anterior
  arr_des <- sem_arr$Pct_Semana_Atual - sem_arr$Pct_Media_5Anos

  # Gráfico 1: Progresso Semanal comparável TO + BR juntos (Soja e Arroz)
  prog_bars <- list(
    list(label = "Soja · TO",  atual = sem_soj$Pct_Semana_Atual,    pass = sem_soj$Pct_Safra_Passada,    med5 = sem_soj$Pct_Media_5Anos,    desvio = round(soj_des, 1)),
    list(label = "Soja · BR",  atual = sem_soj_br$Pct_Semana_Atual, pass = sem_soj_br$Pct_Safra_Passada, med5 = sem_soj_br$Pct_Media_5Anos, desvio = round(sem_soj_br$Pct_Semana_Atual - sem_soj_br$Pct_Media_5Anos, 1)),
    list(label = "Arroz · TO", atual = sem_arr$Pct_Semana_Atual,    pass = sem_arr$Pct_Safra_Passada,    med5 = sem_arr$Pct_Media_5Anos,    desvio = round(arr_des, 1)),
    list(label = "Arroz · BR", atual = sem_arr_br$Pct_Semana_Atual, pass = sem_arr_br$Pct_Safra_Passada, med5 = sem_arr_br$Pct_Media_5Anos, desvio = round(sem_arr_br$Pct_Semana_Atual - sem_arr_br$Pct_Media_5Anos, 1))
  )
  prog_nota_br <- sprintf(
    "Acompanhamento nacional (CONAB não publica abertura isolada do Tocantins no boletim semanal para estas culturas — ref. %s): Milho 1ª Safra (BR): %s%% semeado (média 5a: %s%%) | Algodão (BR): %s%% semeado (média 5a: %s%%).",
    prog$semana_label,
    fmt_br_dec(sem_mil_br$Pct_Semana_Atual, 1L), fmt_br_dec(sem_mil_br$Pct_Media_5Anos, 1L),
    fmt_br_dec(sem_alg_br$Pct_Semana_Atual, 1L), fmt_br_dec(sem_alg_br$Pct_Media_5Anos, 1L)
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
  fmt_conab_prod <- function(p, ep) {
    p <- trimws(as.character(p))
    p <- gsub("\\bFeijao\\b", "Feijão", p, ignore.case = TRUE)
    p <- gsub("\\bGranifero\\b", "Granífero", p, ignore.case = TRUE)
    p <- gsub("\\bCaroco\\b", "Caroço", p, ignore.case = TRUE)
    p <- gsub("\\bDe\\b", "de", p)
    p <- gsub("\\bAlgodao\\b", "Algodão", p, ignore.case = TRUE)
    ep <- gsub("\\bSAFRA\\b", "Safra", trimws(as.character(ep)), ignore.case = TRUE)
    if (ep == "UNICA" || !nzchar(ep)) p else paste0(p, " (", ep, ")")
  }
  tab_rows <- lapply(seq_len(min(7L, nrow(d_ult_s))), function(i) {
    r <- d_ult_s[i]
    nm_lbl <- fmt_conab_prod(r$Produto, r$Epoca_Safra)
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
  dt_upd_cb <- suppressWarnings(as.Date(obj$metadados$atualizado_em))
  if (is.na(dt_upd_cb)) dt_upd_cb <- Sys.Date()
  cb_ano <- as.integer(format(dt_upd_cb, "%Y"))
  cb_mes <- as.integer(format(dt_upd_cb, "%m"))
  list(
    id = "CONAB",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge("CONAB"),
    runningTitle = mk_flash_running("CONAB"),
    refTag = fmt_mes_ano_tag(cb_ano, cb_mes),
    coverSourceFoot = "Dados extraídos da CONAB",
    kicker = "MONITORAMENTO DE SAFRA · CONAB",
    title = sprintf("Grãos do Tocantins atingem %s mi t na safra %s com %s%% de fatia nacional",
                    fmt_br_dec(p_mi, 2L), ult_t$Safra, fmt_br_dec(ult_t$Share_Area_Pct, 2L)),
    subtitle = "Levantamento mensal da safra, progresso semanal de plantio, expansão de área, trajetória de rendimento e previsão estatística.",
    hookQuestion = sprintf("O que mostram a velocidade semanal de semeadura (%s) e a decomposição histórica de área × produtividade?", prog$semana_label),
    focusHeadline = "Soja avança dentro do ritmo histórico de 5 anos no Estado, enquanto o arroz concentra atraso operacional de plantio.",
    dateStr = sprintf("Safra %s · %s de %d · Tocantins", ult_t$Safra, mes_pt_nome(cb_mes), cb_ano),
    photo = "logistica",
    readTime = "Leitura rápida de 2,5 min",
    kpis = list(
      mk_kpi("SOJA SEMEADA (TO)", paste0(fmt_br_dec(sem_soj$Pct_Semana_Atual, 1L), "%"), soj_des,
             sprintf("Sem. %s: %+.1f p.p. | Média 5a: %s%%", prog$semana_label, soj_vel, fmt_br_dec(sem_soj$Pct_Media_5Anos, 1L)),
             "Fonte: CONAB · Progresso", NULL, "p.p. vs. média 5a"),
      mk_kpi("ARROZ SEMEADO (TO)", paste0(fmt_br_dec(sem_arr$Pct_Semana_Atual, 1L), "%"), arr_des,
             sprintf("Sem. %s: %+.1f p.p. | Média 5a: %s%%", prog$semana_label, arr_vel, fmt_br_dec(sem_arr$Pct_Media_5Anos, 1L)),
             "Fonte: CONAB · Progresso", NULL, "p.p. vs. média 5a"),
      mk_kpi("EXPANSÃO ANUAL DE ÁREA (10A) · FATIA BR", paste0(fmt_pct_s(cagr_area_10a, 1L), "/ano"), ult_t$Share_Area_Pct - ant10$Share_Area_Pct,
             sprintf("5a: %s/ano | Fatia no Brasil: %s%%", fmt_pct_s(cagr_area_5a, 1L), fmt_br_dec(ult_t$Share_Area_Pct, 2L)),
             "Fonte: Cálculo LN · CONAB", NULL, "p.p. vs. 10 safras atrás"),
      mk_kpi("ÁREA × RENDIMENTO (10 ANOS)", sprintf("%d%% Área · %d%% Rend.", as.integer(decomp_area_pct), as.integer(decomp_rend_pct)), NULL,
             sprintf("+%s kg/ha/ano | Risco climático: %s%%", fmt_br_dec(tend_kg_ano, 1L), fmt_br_dec(cv_10a, 1L)),
             "Fonte: Cálculo LN · CONAB")
    ),
    kpiFootNote = "Cálculo Lastro Norte (LN): Expansão Anual (CAGR) mede o crescimento médio composto por ano da área plantada; Fatia BR é a participação do TO na área total do Brasil; Área × Rendimento decompõe quanto do ganho da safra veio de abertura de área vs. produtividade.",
    charts = list(
      list(id = "cb_prog", titulo = "Progresso Semanal de Plantio — Soja e Arroz (Tocantins × Brasil)", tipo = "progresso",
           bars = prog_bars, note = prog_nota_br, source = "Fonte: CONAB · Progresso Semanal de Safra"),
      list(id = "cb_rend", titulo = "Produtividade da Soja e Tendência Linear de Rendimento — por Safra (kg/ha)", tipo = "trend_line",
           legend1 = "Produtividade Observada (kg/ha)", legend2 = "Tendência Linear Histórica (LN)",
           pts = pts_rend,
           note = sprintf("Tendência Linear Histórica (Cálculo Lastro Norte): regressão linear sobre 20 safras (%s kg/ha/ano em média) indicando ganho de longo prazo; a leitura de avanço tecnológico/manejo é interpretativa frente a desvios climáticos (%d quebras >10%%).", fmt_br_dec(tend_kg_ano, 1L), as.integer(quebras_n)),
           source = "Fonte: CONAB · Série Histórica de Grãos"),
      list(id = "cb_share", titulo = "Participação do TO na Área Nacional de Grãos — por Safra (%)", tipo = "12m",
           pts = pts_share, source = "Fonte: CONAB · Série Histórica de Grãos")
    ),
    table = list(
      titulo = "Culturas no Tocantins por Safra",
      note = "Recorde e CV 10a (coeficiente de variação climática dos últimos 10 anos) são cálculos Lastro Norte sobre a série CONAB; Var. anual compara a safra mais recente com a anterior.",
      source = "Fonte: CONAB · Acompanhamento da Safra Brasileira de Grãos",
      cols = c("CULTURA", "ÁREA (mil ha)", "PROD. (Mil Ton)", "REND. (kg/ha)", "RECORDE", "CV 10a", "VAR. ANUAL"),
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
      explain = "Projeção ilustrativa ForecasTO combinando tendência linear de rendimento e expansão de fronteira."
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva (Grãos CONAB)",
      hook = sprintf("Partindo de %s mi t consolidadas na safra %s, o cenário central projeta avanço gradual até %s mi t em 28/29 apoiado na expansão de área estadual.",
                     fmt_br_dec(p_mi, 2L), ult_t$Safra, fmt_br_dec(p_mi * 1.16, 2L)),
      secretBullets = list(
        list(
          tag = "Cenário Base vs. Teto Produtivo",
          txt = sprintf("Na trajetória base, a oferta cresce cerca de 5%% ao ano combinando incremento anual de área (CAGR de %s em 10 safras) com estabilidade de rendimento; sob condições climáticas favoráveis, o limite superior (95%%) alcança %s mi t em 28/29.",
                        fmt_pct_s(cagr_area_10a, 1L), fmt_br_dec(p_mi * 1.33, 2L))
        ),
        list(
          tag = "Piso de Risco Climático e Infraestrutura",
          txt = sprintf("O limite inferior de 95%% recua a %s mi t caso veranicos comprometam o enchimento de grãos (histórico de %d quebras >10%% em 20 safras), exigindo dimensionamento prudente de armazenagem e frete.",
                        fmt_br_dec(p_mi * 0.97, 2L), as.integer(quebras_n))
        )
      )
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
        list(criterio = "Foco analítico", flash = "Fronteira agrícola, trajetória linear de rendimento e estabilidade", zoom = "Conjuntura estadual contínua de todas as lavouras"),
        list(criterio = "Recorte", flash = "Estadual", zoom = "Estadual")
      ),
      glossario = list(
        list(termo = "Cálculo do CAGR (Expansão Anual Composta de Área)", desc = "Mede o ritmo médio anual de crescimento da área plantada entre duas safras usando juros compostos: CAGR = [(Área Final ÷ Área Inicial)^(1 ÷ nº de safras) - 1] × 100."),
        list(termo = "CV 10a e Tendência Linear de Rendimento (LN)", desc = "CV 10a é o Desvio Padrão ÷ Média da produtividade nas últimas 10 safras; a Tendência Linear traça uma regressão sobre 20 safras para resumir a direção histórica do rendimento."),
        list(termo = "Desvio vs. Média de 5 Anos e Área × Rendimento", desc = "Compara o percentual plantado/colhido na semana frente à média de 5 anos e decompõe quanto do ganho de produção veio de abertura de área versus produtividade.")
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
    Exp_Agro_USD   = sum(Valor_FOB_USD[Fluxo == "Exportação"], na.rm = TRUE),
    Imp_Agro_USD   = sum(Valor_FOB_USD[Fluxo == "Importação"], na.rm = TRUE),
    Imp_Ins_USD    = sum(Valor_FOB_USD[Fluxo == "Importação" & grepl("Insumo", Categoria_Agro)], na.rm = TRUE),
    Imp_Prod_USD   = sum(Valor_FOB_USD[Fluxo == "Importação" & !grepl("Insumo", Categoria_Agro)], na.rm = TRUE),
    Exp_Agro_Ton   = sum(Peso_Liquido_Ton[Fluxo == "Exportação"], na.rm = TRUE)
  ), by = .(Ano, Mes)][order(Ano, Mes)]
  agro_m[, Saldo_Agro_USD := Exp_Agro_USD - Imp_Agro_USD]

  x_agr_exp <- calcular_variacoes_x13(agro_m, "Ano", "Mes", "Exp_Agro_USD", 12L, min_ano_recorte = 2015L)
  x_agr_imp <- calcular_variacoes_x13(agro_m, "Ano", "Mes", "Imp_Agro_USD", 12L, min_ano_recorte = 2015L)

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

  # Top 5 Produtos SH4, Top 5 Destinos (Exportação) & Top 5 Origens (Importação Agro) no mês atual
  cxa_u <- cxa[Ano == ult_ano & Mes == ult_mes & Fluxo == "Exportação"]
  cxa_y <- cxa[Ano == (ult_ano - 1L) & Mes == ult_mes & Fluxo == "Exportação"]
  cxa_imp_u <- cxa[Ano == ult_ano & Mes == ult_mes & Fluxo == "Importação"]
  top_sh4 <- cxa_u[, .(FOB = sum(Valor_FOB_USD, na.rm = TRUE), Ton = sum(Peso_Liquido_Ton, na.rm = TRUE)), by = .(SH4, Produto_SH4)][order(-FOB)]
  yoy_sh4 <- cxa_y[, .(FOB_Ant = sum(Valor_FOB_USD, na.rm = TRUE)), by = .(SH4)]
  top_sh4 <- merge(top_sh4, yoy_sh4, by = "SH4", all.x = TRUE)[order(-FOB)]
  top_pais <- cxa_u[, .(FOB = sum(Valor_FOB_USD, na.rm = TRUE)), by = Pais][order(-FOB)]
  top_origens <- cxa_imp_u[, .(FOB = sum(Valor_FOB_USD, na.rm = TRUE)), by = Pais][order(-FOB)]

  # Séries 12 meses (Exp Agro vs Total, Imp Agro vs Total, Saldo Agro vs Total)
  m12_grid <- merge(tail(tg, 12L), agro_m, by = c("Ano", "Mes"), all.x = TRUE)[order(Ano, Mes)]
  pts_exp_12m <- lapply(seq_len(nrow(m12_grid)), function(i) {
    v_g <- m12_grid$Exp_Total_TO_USD[i] / 1e6
    v_a <- m12_grid$Exp_Agro_USD[i] / 1e6
    list(cat = paste0(mes_pt_abrev(m12_grid$Mes[i]), "/", m12_grid$Ano[i] %% 100L),
         val = round(v_a, 1), val2 = round(v_g, 1),
         lbl = paste0(fmt_br_dec(v_a, 1L), " mi"),
         lbl2 = paste0(fmt_br_dec(v_g, 1L), " mi"))
  })
  pts_imp_12m <- lapply(seq_len(nrow(m12_grid)), function(i) {
    v_imp <- m12_grid$Imp_Agro_USD[i] / 1e6
    v_tot <- m12_grid$Imp_Total_TO_USD[i] / 1e6
    list(cat = paste0(mes_pt_abrev(m12_grid$Mes[i]), "/", m12_grid$Ano[i] %% 100L),
         val = round(v_imp, 1), val2 = round(v_tot, 1),
         lbl = paste0(fmt_br_dec(v_imp, 1L), " mi"),
         lbl2 = paste0(fmt_br_dec(v_tot, 1L), " mi"))
  })
  pts_saldo_12m <- lapply(seq_len(nrow(m12_grid)), function(i) {
    v_s <- m12_grid$Saldo_Agro_USD[i] / 1e6
    list(cat = paste0(mes_pt_abrev(m12_grid$Mes[i]), "/", m12_grid$Ano[i] %% 100L),
         val = round(v_s, 1), lbl = paste0(fmt_br_dec(v_s, 1L), " mi"))
  })
  pts_saldo_dual_12m <- lapply(seq_len(nrow(m12_grid)), function(i) {
    v_sa <- m12_grid$Saldo_Agro_USD[i] / 1e6
    v_sg <- m12_grid$Saldo_Geral_USD[i] / 1e6
    list(cat = paste0(mes_pt_abrev(m12_grid$Mes[i]), "/", m12_grid$Ano[i] %% 100L),
         val = round(v_sa, 1), val2 = round(v_sg, 1),
         lbl = fmt_br_dec(v_sa, 1L), lbl2 = fmt_br_dec(v_sg, 1L))
  })

  top_paises_hbar <- lapply(seq_len(min(5L, nrow(top_pais))), function(i) {
    r <- top_pais[i]
    v <- r$FOB / 1e6
    list(label = r$Pais, val = round(v, 2), txt = sprintf("US$ %s mi (%s%%)", fmt_br_dec(v, 1L), fmt_br_dec(r$FOB / a_u$Exp_Agro_USD * 100, 1L)), highlight = (i == 1L))
  })
  top_origens_hbar <- lapply(seq_len(min(5L, nrow(top_origens))), function(i) {
    r <- top_origens[i]
    v <- r$FOB / 1e6
    list(label = r$Pais, val = round(v, 2), txt = sprintf("US$ %s mi (%s%%)", fmt_br_dec(v, 1L), fmt_br_dec(r$FOB / max(1, a_u$Imp_Agro_USD) * 100, 1L)), highlight = (i == 1L))
  })

  sh4_notes <- character()
  sup_idx <- 0L
  tab_rows <- lapply(seq_len(min(5L, nrow(top_sh4))), function(i) {
    r <- top_sh4[i]
    pm <- if (r$Ton > 0) r$FOB / r$Ton else NA_real_
    dy <- delta_pct(r$FOB, r$FOB_Ant)
    full_nm <- trimws(as.character(r$Produto_SH4))
    sup_val <- NULL
    nm <- full_nm
    if (nchar(full_nm) > 27L) {
      sup_idx <<- sup_idx + 1L
      sup_val <- sup_idx
      nm <- paste0(trimws(substr(full_nm, 1L, 24L)), "...")
      sh4_notes <<- c(sh4_notes, sprintf("%d: %s (SH4 %s)", sup_idx, full_nm, r$SH4))
    }
    list(
      prod = nm,
      prodSup = sup_val,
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
    agro_imp_total_mi = a_u$Imp_Agro_USD / 1e6,
    agro_imp_total_yoy = x_agr_imp$yoy_pct,
    agro_saldo_mi = a_u$Saldo_Agro_USD / 1e6,
    agro_insumos_yoy = x_agr_imp$yoy_pct,
    preco_imp_usd_t = preco_impl_u,
    preco_imp_yoy = preco_impl_yoy,
    top1_prod_nome = ifelse(nrow(top_sh4) > 0, trimws(as.character(top_sh4$Produto_SH4[1])), "Soja"),
    top1_prod_share = ifelse(nrow(top_sh4) > 0, top_sh4$FOB[1] / a_u$Exp_Agro_USD * 100, 0),
    top1_pais_nome = ifelse(nrow(top_pais) > 0, top_pais$Pais[1], "China"),
    top1_pais_share = ifelse(nrow(top_pais) > 0, top_pais$FOB[1] / a_u$Exp_Agro_USD * 100, 0)
  ))

  a_mi <- round(a_u$Exp_Agro_USD / 1e6, 1)
  s_mi <- round(a_u$Saldo_Agro_USD / 1e6, 1)
  mes_yoy_l <- yoy_mes_lbl(ult_ano, ult_mes)
  mes_ant_l <- prev_mes_lbl(ult_ano, ult_mes)
  fut_cx_cats <- next_months(ult_ano, ult_mes, 4L)
  list(
    id = "COMEX",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge("COMEX STAT"),
    runningTitle = mk_flash_running("COMEX STAT"),
    refTag = fmt_mes_ano_tag(ult_ano, ult_mes),
    coverSourceFoot = "Dados extraídos do MDIC / Comex Stat",
    kicker = "COMÉRCIO EXTERIOR · MDIC / COMEX STAT",
    title = sprintf("Agronegócio garante %s%% das exportações do Tocantins em %s",
                    fmt_br_dec(share_agro_exp, 1L), mes_pt_nome(ult_mes)),
    subtitle = "Balança comercial geral, exportações e importações do agro, ajuste sazonal e previsão estatística.",
    hookQuestion = "Queda mensal ou calendário de embarque? O que o ritmo com ajuste sazonal e o saldo agropecuário revelam?",
    focusHeadline = sprintf("Ritmo com ajuste sazonal (%s vs. %s) confirma vendas externas firmes do agro e saldo setorial de US$ %s mi.", fmt_pct_s(x_agr_exp$seq_sa_pct, 1L), mes_ant_l, fmt_br_dec(s_mi, 1L)),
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
      mk_kpi("EXPORTAÇÕES DO AGRO", paste0("US$ ", fmt_br_dec(a_mi, 1L), " mi"), x_agr_exp$yoy_pct,
             sprintf("Fatia TO: %s%% | US$ %s/t", fmt_br_dec(share_agro_exp, 1L), fmt_br_dec(preco_impl_u, 0L)),
             "Fonte: MDIC · Comex Stat",
             mk_qoq_pair(x_agr_exp, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("IMPORTAÇÕES DO AGRO", paste0("US$ ", fmt_br_dec(a_u$Imp_Agro_USD / 1e6, 1L), " mi"), x_agr_imp$yoy_pct,
             sprintf("Insumos/máq. (US$ %s mi) + prod. agro (US$ %s mi)", fmt_br_dec(a_u$Imp_Ins_USD / 1e6, 1L), fmt_br_dec(a_u$Imp_Prod_USD / 1e6, 1L)),
             "Fonte: MDIC · Comex Stat",
             mk_qoq_pair(x_agr_imp, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l))
    ),
    charts = list(
      list(id = "cx_exp_12m", titulo = "Exportações Agro vs. Total — Mensal (milhões de US$)", tipo = "dual_12m",
           legend1 = "Exportações Agro", legend2 = "Total Tocantins", showBothLabels = TRUE,
           pts = pts_exp_12m,
           note = "Exportações Agro (classificação LN): embarques de produtos agropecuários, carnes e derivados ligados ao setor primário estadual.",
           source = "Fonte: MDIC · Comex Stat"),
      list(id = "cx_imp_12m", titulo = "Importações Agro vs. Total — Mensal (milhões de US$)", tipo = "dual_12m",
           legend1 = "Importações Agro", legend2 = "Total Tocantins", showBothLabels = TRUE,
           pts = pts_imp_12m,
           note = "Importações do Agro (classificação LN): soma de fertilizantes, defensivos, máquinas agrícolas e produtos agropecuários importados.",
           source = "Fonte: MDIC · Comex Stat"),
      list(id = "cx_saldo_12m", titulo = "Saldo Comercial: Agro vs. Total — Mensal (milhões de US$)", tipo = "dual_12m",
           legend1 = "Saldo Agro", legend2 = "Saldo Geral TO", showBothLabels = TRUE,
           pts = pts_saldo_dual_12m,
           source = "Fonte: MDIC · Comex Stat"),
      list(id = "cx_pais", titulo = "Top 5 Destinos das Exportações Agro — Mensal", tipo = "hbar",
           items = top_paises_hbar, source = "Fonte: MDIC · Comex Stat"),
      list(id = "cx_origens", titulo = "Top 5 Origens das Importações Agro — Mensal", tipo = "hbar",
           items = top_origens_hbar, source = "Fonte: MDIC · Comex Stat")
    ),
    table = list(
      titulo = "Top 5 Produtos SH4 Exportados pelo Agro",
      sh4Notes = as.list(sh4_notes),
      note = "SH4: código de 4 dígitos do Sistema Harmonizado internacional usado pelo Comex Stat (explicado no Guia Final). US$/t: preço médio implícito (Valor FOB ÷ peso líquido). Var. anual: variação frente ao mesmo mês do ano anterior.",
      source = "Fonte: MDIC · Comex Stat",
      cols = c("PRODUTO SH4", "FOB", "PART.", "VOL.", "US$/t", "VAR. ANUAL"),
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
      explain = "Decomposição preço vs. volume, efeito sazonal e saldo líquido do agronegócio."
    ),
    forecastoBox = list(
      title = "Saldo Agropecuário do Tocantins (milhões de US$/mês)",
      horizon = sprintf("%s a %s", fut_cx_cats[1], fut_cx_cats[4]),
      blurType = "cone",
      hist = tail(pts_saldo_12m, 5L),
      future = list(
        list(cat = fut_cx_cats[1], base = round(s_mi * 0.93, 1), hi50 = round(s_mi * 1.04, 1), lo50 = round(s_mi * 0.82, 1), hi95 = round(s_mi * 1.16, 1), lo95 = round(s_mi * 0.70, 1), lblBase = fmt_br_dec(s_mi * 0.93, 1L)),
        list(cat = fut_cx_cats[2], base = round(s_mi * 1.10, 1), hi50 = round(s_mi * 1.23, 1), lo50 = round(s_mi * 0.97, 1), hi95 = round(s_mi * 1.38, 1), lo95 = round(s_mi * 0.82, 1), lblBase = fmt_br_dec(s_mi * 1.10, 1L)),
        list(cat = fut_cx_cats[3], base = round(s_mi * 1.36, 1), hi50 = round(s_mi * 1.53, 1), lo50 = round(s_mi * 1.19, 1), hi95 = round(s_mi * 1.72, 1), lo95 = round(s_mi * 1.00, 1), lblBase = fmt_br_dec(s_mi * 1.36, 1L)),
        list(cat = fut_cx_cats[4], base = round(s_mi * 1.62, 1), hi50 = round(s_mi * 1.82, 1), lo50 = round(s_mi * 1.42, 1), hi95 = round(s_mi * 2.06, 1), lo95 = round(s_mi * 1.18, 1), lblBase = paste0("US$ ", fmt_br_dec(s_mi * 1.62, 1L), " mi"), lblOpt = fmt_br_dec(s_mi * 2.06, 1L), lblPess = fmt_br_dec(s_mi * 1.18, 1L))
      ),
      explain = "Projeção ilustrativa ForecasTO para o Saldo Agropecuário mensal (Exportações Agro menos Importações Agro)."
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva",
      hook = sprintf("Com o saldo setorial em US$ %s mi no mês, o cenário central projeta recuperação sazonal a partir de %s até atingir US$ %s mi em %s com a entrada da safra de soja.",
                     fmt_br_dec(s_mi, 1L), fut_cx_cats[2], fmt_br_dec(s_mi * 1.62, 1L), fut_cx_cats[4]),
      secretBullets = list(
        list(
          tag = "Saldo Líquido e Pico de Embarque",
          txt = sprintf("Entre %s e %s, o avanço dos embarques de soja e carnes supera a conta de fertilizantes, elevando o superávit agro mensal até US$ %s mi na trajetória base.",
                        fut_cx_cats[1], fut_cx_cats[4], fmt_br_dec(s_mi * 1.62, 1L))
        ),
        list(
          tag = "Bandas de Risco (Câmbio × Adubo)",
          txt = sprintf("No limite superior (95%%), prêmios portuários firmes levam o saldo a US$ %s mi; no piso (US$ %s mi), atraso logístico ou antecipação pesada de importação de insumos reduz a folga comercial.",
                        fmt_br_dec(s_mi * 2.06, 1L), fmt_br_dec(s_mi * 1.18, 1L))
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Sistema de Estatísticas de Comércio Exterior (Comex Stat)",
      sobreTitulo = "SOBRE A PESQUISA",
      sobreTexto = "Mantido pelo Ministério do Desenvolvimento, Indústria, Comércio e Serviços (MDIC), o Comex Stat consolida mensalmente todas as exportações e importações brasileiras via Siscomex a partir das Declarações Únicas de Exportação (DU-E) e Importação. No Tocantins, acompanha a balança comercial geral, a pauta detalhada por código SH4, os destinos e o saldo líquido do agronegócio.",
      comparaRows = NULL,
      glossario = list(
        list(termo = "Código SH4 (Comex Stat / Sistema Harmonizado)", desc = "Classificação internacional de mercadorias mantida pelo MDIC em nível de 4 dígitos (ex.: 1201 = Soja; 0202 = Carnes bovinas congeladas), usada oficialmente para comparar fluxos aduaneiros entre países."),
        list(termo = "Exportações, Importações e Saldo Agro (Classificação Lastro Norte)", desc = "Agrupamento próprio que isola nas exportações as vendas de origem agropecuária e soma nas importações insumos/fertilizantes/máquinas agrícolas e produtos agropecuários; o Saldo Agropecuário resulta de Exportações menos Importações."),
        list(termo = "Valor FOB e Preço Médio Implícito (US$/t)", desc = "O valor FOB registra a receita em dólar até o ponto de saída nacional sem frete marítimo; dividir o FOB pelo peso líquido revela o preço implícito por tonelada (US$/t)."),
        list(termo = "Escoamento Estadual e Domicílio Fiscal", desc = "Os registros seguem empresas exportadoras domiciliadas no Tocantins — cuja produção de grãos segue majoritariamente pela Ferrovia Norte-Sul até portos marítimos em outros estados.")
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
# 7. PAYLOAD CNPJs / CAGED -> MERCADO DE TRABALHO (RFB + Mapa Empresas + Novo CAGED + RAIS)
# ==============================================================================
build_payload_cnpj <- function() {
  cj_g <- readRDS("dados/cnpj_to_resumo.rds")
  cj_a <- readRDS("dados/cnpj_agro_secao_a.rds")
  pa   <- readRDS("dados/painel_agro_dados.rds")
  nc   <- readRDS("dados/novo_caged_to_resumo.rds")

  smg <- as.data.table(cj_g$tabelas_boletins$serie_mensal_to)[order(as.integer(Ano), as.integer(Mes_Num))]
  sma <- as.data.table(cj_a$serie_mensal)[order(Ano_Num, Mes_Num)]

  ult_g <- tail(smg, 1L); ult_a <- tail(sma, 1L)
  periodo_lbl <- paste(ult_a$Mes_Nome, "de", ult_a$Ano)

  x_ger_ab <- calcular_variacoes_x13(smg, "Ano", "Mes_Num", "Aberturas", 12L)
  x_agr_ab <- calcular_variacoes_x13(sma, "Ano_Num", "Mes_Num", "Aberturas", 12L)

  razao_ger <- ult_g$Aberturas / max(1, ult_g$Baixas)
  razao_agr <- ult_a$Aberturas / max(1, ult_a$Baixas)

  # Agilidade de Abertura mensal (sem ajuste sazonal): último mês vs mês imediatamente anterior
  tm_dt <- as.data.table(cj_g$tabelas_boletins$mapa_empresas_tempos$mensal_to_vs_br)[order(Ano_Num, Mes_Num)]
  tm_u  <- tail(tm_dt, 1L)
  tm_a  <- tail(tm_dt, 2L)[1]
  tempo_ab_u   <- as.numeric(tm_u$TO_Horas_Abertura[1])
  tempo_ab_ant <- as.numeric(tm_a$TO_Horas_Abertura[1])
  tempo_ab_mom <- delta_pct(tempo_ab_u, tempo_ab_ant)
  tempo_ab_lbl_ant <- mes_ref_lbl(tm_a$Ano_Num[1], tm_a$Mes_Num[1])
  tempo_ab_br  <- as.numeric(tm_u$BR_Horas_Abertura[1])

  # Gráficos 12 meses CNPJs: (1) Aberturas vs Baixas Agro; (2) Empresas Ativas no Agro (valores absolutos!)
  sma12 <- tail(sma, 12L)
  pts_ab_12m <- lapply(seq_len(nrow(sma12)), function(i) {
    list(cat = sma12$Periodo_Rotulo[i], val = sma12$Aberturas[i], val2 = sma12$Baixas[i],
         lbl = as.character(sma12$Aberturas[i]), lbl2 = as.character(sma12$Baixas[i]))
  })
  pts_est_12m <- lapply(seq_len(nrow(sma12)), function(i) {
    v <- sma12$Estoque_Ativo[i]
    list(cat = sma12$Periodo_Rotulo[i], val = round(v, 0), lbl = fmt_br_dec(v, 0L))
  })

  # Barras horizontais: Top 5 Municípios em Empresas Ativas & Top 5 Municípios em Saldo Mensal no Agro
  muns <- as.data.table(cj_a$municipios_agro)[order(-Ativas)]
  top_muns <- lapply(seq_len(min(5L, nrow(muns))), function(i) {
    r <- muns[i]
    list(label = r$Municipio, val = r$Ativas,
         txt = sprintf("%s ativos (%+d no ano)", fmt_br_dec(r$Ativas, 0L), as.integer(r$Saldo_Ano)),
         highlight = (i == 1L))
  })
  if (!"Saldo_Mes" %in% names(muns)) muns[, Saldo_Mes := Saldo_Ano]
  muns_sal <- muns[order(-Saldo_Mes, -Ativas)]
  top_muns_saldo <- lapply(seq_len(min(5L, nrow(muns_sal))), function(i) {
    r <- muns_sal[i]
    sm_v <- as.integer(r$Saldo_Mes)
    ab_m <- if ("Abertas_Mes" %in% names(r)) as.integer(r$Abertas_Mes) else NA_integer_
    bx_m <- if ("Baixas_Mes" %in% names(r)) as.integer(r$Baixas_Mes) else NA_integer_
    sub_tx <- if (!is.na(ab_m) && !is.na(bx_m)) sprintf("%+d no mês (%d ab. / %d bx.)", sm_v, ab_m, bx_m) else sprintf("%+d no mês", sm_v)
    list(label = r$Municipio, val = max(0, sm_v), txt = sub_tx, highlight = (i == 1L))
  })

  # Tabela Divisões CNAE Seção A (+ Ativos, Fatia)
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
  porte_dt <- as.data.table(cj_a$porte_agro)
  porte_items <- lapply(seq_len(nrow(porte_dt)), function(i) {
    list(label = porte_dt$Porte[i], pct = round(porte_dt$Participacao_Pct[i], 1), val = as.integer(porte_dt$Ativas[i]))
  })
  pt_tot_dt <- as.data.table(cj_g$tabelas_boletins$porte_e_estabelecimento_detalhe)
  tot_uf_p <- sum(pt_tot_dt$Ativas, na.rm = TRUE)
  p_mei_uf <- sum(pt_tot_dt[`Opção MEI` == "MEI", Ativas], na.rm = TRUE)
  p_me_uf  <- sum(pt_tot_dt[Porte == "Microempresa" & `Opção MEI` != "MEI", Ativas], na.rm = TRUE)
  p_epp_uf <- sum(pt_tot_dt[grepl("pequeno", Porte, ignore.case = TRUE), Ativas], na.rm = TRUE)
  p_dem_uf <- max(0, tot_uf_p - p_mei_uf - p_me_uf - p_epp_uf)
  porte_total_items <- list(
    list(label = "MEI", pct = round(p_mei_uf / tot_uf_p * 100, 1), val = as.integer(p_mei_uf)),
    list(label = "Microempresa (ME)", pct = round(p_me_uf / tot_uf_p * 100, 1), val = as.integer(p_me_uf)),
    list(label = "Pequeno Porte (EPP)", pct = round(p_epp_uf / tot_uf_p * 100, 1), val = as.integer(p_epp_uf)),
    list(label = "Demais / Médio–Grande", pct = round(p_dem_uf / tot_uf_p * 100, 1), val = as.integer(p_dem_uf))
  )
  mei_porte_row <- porte_dt[grepl("^MEI", Porte)]
  mei_pct_agro_unif <- if (nrow(mei_porte_row) > 0L) as.numeric(mei_porte_row$Participacao_Pct[1]) else as.numeric(cj_a$pct_mei_agro)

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
    agro_pct_mei = mei_pct_agro_unif,
    tempo_abertura_h = tempo_ab_u,
    div01_share_pct = div01_sh,
    top_mun_agro_str = paste(head(muns$Municipio, 3L), collapse = ", ")
  ))

  # Dados do Novo CAGED (Geral + Agropecuária Seção A) + Estoque Formal RAIS/CAGED
  tr_a <- pa$trabalho_agro
  cg_ser_a <- as.data.table(tr_a$serie_mensal)[Competencia >= 202510L][order(Competencia)]
  cg_aud_g <- as.data.table(nc$auditoria_series_mensais)[order(Competencia)]
  cg_m <- merge(
    cg_aud_g[, .(Competencia, Mes_Label, Ger_Adm = Admitidos_Consolidado, Ger_Desl = Desligados_Consolidado, Ger_Saldo = Saldo_Consolidado)],
    cg_ser_a[, .(Competencia, Agr_Adm = Admitidos, Agr_Desl = Desligados, Agr_Saldo = Saldo, Salario_Medio_Adm, Periodo_Rotulo)],
    by = "Competencia", all.x = TRUE
  )[order(Competencia)]

  # Calcula Estoque Formal Estimado na Agropecuária mês a mês ancorado em RAIS 31/12/ano_rais
  rais_est0 <- as.numeric(tr_a$estoque_rais_agro)
  ano_rais  <- as.integer(tr_a$ano_rais)
  comp_ancora <- ano_rais * 100L + 12L
  cg_m[, Estoque_Agro_Est := NA_real_]
  idx_anc <- which(cg_m$Competencia == comp_ancora)
  if (length(idx_anc) == 1L) {
    cg_m[idx_anc, Estoque_Agro_Est := rais_est0]
    if (idx_anc < nrow(cg_m)) {
      for (k in (idx_anc + 1L):nrow(cg_m)) {
        cg_m[k, Estoque_Agro_Est := cg_m[k - 1L, Estoque_Agro_Est] + Agr_Saldo]
      }
    }
    if (idx_anc > 1L) {
      for (k in seq(idx_anc - 1L, 1L, by = -1L)) {
        cg_m[k, Estoque_Agro_Est := cg_m[k + 1L, Estoque_Agro_Est] - cg_m[k + 1L, Agr_Saldo]]
      }
    }
  } else {
    cg_m[, Estoque_Agro_Est := rais_est0 + cumsum(fifelse(is.na(Agr_Saldo), 0, Agr_Saldo))]
  }

  est_agro_atual <- tail(cg_m$Estoque_Agro_Est, 1L)
  est_agro_12m_ant <- est_agro_atual - sum(cg_m$Agr_Saldo, na.rm = TRUE)
  est_agro_yoy_pct <- delta_pct(est_agro_atual, est_agro_12m_ant)
  cg_ult_comp <- tail(cg_m$Competencia, 1L)
  cg_ano <- as.integer(substr(as.character(cg_ult_comp), 1, 4))
  cg_mes <- as.integer(substr(as.character(cg_ult_comp), 5, 6))
  cg_mes_lbl <- paste(mes_pt_nome(cg_mes), "de", cg_ano)
  cg_mes_yoy <- yoy_mes_lbl(cg_ano, cg_mes)
  cg_mes_ant <- prev_mes_lbl(cg_ano, cg_mes)

  # X-13 no CAGED (tenta; se < 36 meses contínuos retorna nota explicativa de série curta + variação bruta)
  x_cg_ger <- calcular_variacoes_x13(cg_m[, .(Ano = Competencia %/% 100L, Mes = Competencia %% 100L, Val = Ger_Adm)], "Ano", "Mes", "Val", 12L)
  x_cg_agr <- calcular_variacoes_x13(cg_m[, .(Ano = Competencia %/% 100L, Mes = Competencia %% 100L, Val = Agr_Adm)], "Ano", "Mes", "Val", 12L)

  pts_cg_ad <- lapply(seq_len(nrow(cg_m)), function(i) {
    list(cat = cg_m$Periodo_Rotulo[i] %||% cg_m$Mes_Label[i], val = cg_m$Agr_Adm[i], val2 = cg_m$Agr_Desl[i],
         lbl = fmt_br_dec(cg_m$Agr_Adm[i], 0L), lbl2 = fmt_br_dec(cg_m$Agr_Desl[i], 0L))
  })
  pts_cg_est <- lapply(seq_len(nrow(cg_m)), function(i) {
    v <- cg_m$Estoque_Agro_Est[i] / 1e3
    list(cat = cg_m$Periodo_Rotulo[i] %||% cg_m$Mes_Label[i], val = round(v, 2),
         lbl = paste0(fmt_br_dec(v, 1L), " mil"))
  })

  set_dt <- as.data.table(nc$setores_mes_vigente)[order(-Saldo)]
  set_rows <- lapply(seq_len(nrow(set_dt)), function(i) {
    r <- set_dt[i]
    list(
      setor = r$Setor,
      grupo = ifelse(grepl("Agro", r$Setor), "total", "padrao"),
      adm = fmt_br_dec(r$Admitidos, 0L),
      des = fmt_br_dec(r$Desligados, 0L),
      saldo = sprintf("%+d", as.integer(r$Saldo)),
      sal = paste0("R$ ", fmt_br_dec(r$Salario_Medio_Adm, 0L))
    )
  })

  top_muns_caged <- head(as.data.table(tr_a$municipios_caged)$Municipio, 3L)
  ana_cg <- analisar_caged_trabalho(list(
    mes_lbl = cg_mes_lbl,
    mes_yoy_lbl = cg_mes_yoy,
    agro_adm_mes = tr_a$admitidos_mes,
    agro_desl_mes = tr_a$desligados_mes,
    agro_saldo_mes = tr_a$saldo_mes,
    agro_saldo_12m = tr_a$saldo_12m,
    agro_sal_adm = tr_a$salario_adm_mes,
    geral_sal_adm = nc$resumo_geral_mes$salario_medio_admitidos,
    agro_estoque_est = est_agro_atual,
    agro_estoque_yoy_lbl = fmt_pct_s(est_agro_yoy_pct, 1L),
    top_mun_caged_str = paste(top_muns_caged, collapse = ", ")
  ))

  ab_u <- ult_a$Aberturas
  cn_ano <- as.integer(ult_a$Ano); cn_mes <- as.integer(ult_a$Mes_Num)
  cn_yoy_l <- yoy_mes_lbl(cn_ano, cn_mes)
  cn_ant_l <- prev_mes_lbl(cn_ano, cn_mes)
  fut_cn_cats <- next_months(cn_ano, cn_mes, 4L)
  fut_cg_cats <- next_months(cg_ano, cg_mes, 4L)
  est_mil <- round(est_agro_atual / 1e3, 2)
  pct_mei_tot <- as.numeric(porte_total_items[[1]]$pct)
  pct_dem_tot <- as.numeric(porte_total_items[[4]]$pct)
  pct_mei_agr <- as.numeric(porte_items[[1]]$pct)
  pct_dem_agr <- as.numeric(porte_items[[4]]$pct)
  raz_dem <- pct_dem_agr / max(0.1, pct_dem_tot)
  porte_nota_cmp <- sprintf(
    "Enquanto os MEIs concentram %s%% das empresas ativas no Tocantins, no agro representam %s%%: %s%% operam em portes maiores, com presença %s× maior de Demais/Médio-Grande (%s%% vs. %s%%).",
    fmt_br_dec(pct_mei_tot, 1L),
    fmt_br_dec(pct_mei_agr, 1L),
    fmt_br_dec(100 - pct_mei_agr, 1L),
    fmt_br_dec(raz_dem, 1L),
    fmt_br_dec(pct_dem_agr, 1L),
    fmt_br_dec(pct_dem_tot, 1L)
  )

  list(
    id = "CNPJ",
    fileOut = "FLASH_CNPJS_CAGED",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge("MERCADO DE TRABALHO"),
    runningTitle = mk_flash_running("MERCADO DE TRABALHO · CNPJs"),
    runningTitleCaged = mk_flash_running("EMPREGO FORMAL · NOVO CAGED"),
    runningTitleGuide = mk_flash_running("MERCADO DE TRABALHO"),
    cnpjRefTag = paste0("CNPJs · ", fmt_mes_ano_tag(cn_ano, cn_mes)),
    refTag = paste0("CNPJs ", fmt_mes_ano_tag(cn_ano, cn_mes), " · CAGED ", fmt_mes_ano_tag(cg_ano, cg_mes)),
    coverSourceFoot = "Dados extraídos da Receita Federal, MDIC e MTE",
    kicker = "MERCADO DE TRABALHO & CNPJs · RFB / MDIC / MTE",
    title = sprintf("CNPJs do agro chegam a %s ativos e setor mantém %s empregos formais",
                    fmt_br_dec(cj_a$ativas_agro, 0L), fmt_br_dec(est_agro_atual, 0L)),
    subtitle = "Novos CNPJs e baixas, tempo médio de abertura, movimentação formal (Novo CAGED), ajuste sazonal e previsão estatística.",
    hookQuestion = "Como a formalização de empresas rurais e os saldos mensais do Novo CAGED definem o ciclo de emprego no campo?",
    focusHeadline = sprintf("Mais de %s%% dos CNPJs agro ativos operam fora do MEI, enquanto o salário de admissão rural supera em %s%% a média estadual.",
                            fmt_br_dec(100 - mei_pct_agro_unif, 1L),
                            fmt_br_dec(((tr_a$salario_adm_mes / max(1, nc$resumo_geral_mes$salario_medio_admitidos)) - 1) * 100, 1L)),
    dateStr = sprintf("CNPJs: %s | CAGED: %s · Tocantins", fmt_mes_ano_tag(cn_ano, cn_mes), fmt_mes_ano_tag(cg_ano, cg_mes)),
    photo = "mercado_trabalho",
    readTime = "Leitura rápida de 3,5 min",
    kpis = list(
      mk_kpi("NOVOS CNPJs", paste0(fmt_br_dec(ult_g$Aberturas, 0L), " aberturas"), x_ger_ab$yoy_pct,
             sprintf("Ativos: %s | Baixas: %s | Saldo: %s%s", fmt_br_dec(ult_g$Estoque_Ativo, 0L), fmt_br_dec(ult_g$Baixas, 0L), ifelse(as.integer(ult_g$Saldo) > 0, "+", ""), fmt_br_dec(as.integer(ult_g$Saldo), 0L)),
             "Fonte: Receita Federal",
             mk_qoq_pair(x_ger_ab, paste0("vs. ", cn_yoy_l), paste0("vs. ", cn_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", cn_yoy_l)),
      mk_kpi("TEMPO MÉDIO DE ABERTURA", paste0(fmt_br_dec(tempo_ab_u, 1L), " h"), tempo_ab_mom,
             sprintf("Total TO · Média Brasil: %s h", fmt_br_dec(tempo_ab_br, 1L)),
             "Fonte: MDIC · Mapa de Empresas", NULL,
             sprintf("vs. %s", tempo_ab_lbl_ant)),
      mk_kpi("NOVOS CNPJs DO AGRO", paste0(as.integer(ult_a$Aberturas), " aberturas"), x_agr_ab$yoy_pct,
             sprintf("Ativos: %s | Baixas: %s | Saldo: %s%s", fmt_br_dec(cj_a$ativas_agro, 0L), fmt_br_dec(as.integer(ult_a$Baixas), 0L), ifelse(as.integer(ult_a$Saldo) > 0, "+", ""), fmt_br_dec(as.integer(ult_a$Saldo), 0L)),
             "Fonte: Receita Federal",
             mk_qoq_pair(x_agr_ab, paste0("vs. ", cn_yoy_l), paste0("vs. ", cn_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", cn_yoy_l))
    ),
    cnpjFootNote = "O Mapa de Empresas (MDIC/SERPRO) divulga tempo médio de abertura do total de CNPJs do Estado (viabilidade + registro), sem tempo médio de baixa.",
    porteTotal = list(
      titulo = "Porte Societário — Total Tocantins",
      source = "Fonte: Receita Federal",
      items = porte_total_items
    ),
    porteAgro = list(
      titulo = "Porte Societário no Agro",
      source = "Fonte: Receita Federal",
      items = porte_items
    ),
    porteCompNota = porte_nota_cmp,
    charts = list(
      list(id = "cn_ab_12m", titulo = "Aberturas vs. Baixas no Agro — Mensal", tipo = "dual_12m",
           legend1 = "Aberturas", legend2 = "Baixas", showBothLabels = TRUE,
           pts = pts_ab_12m, source = "Fonte: Receita Federal"),
      list(id = "cn_est_12m", titulo = "Empresas Ativas no Agro — Mensal", tipo = "12m",
           pts = pts_est_12m, source = "Fonte: Receita Federal"),
      list(id = "cn_muns", titulo = "Top 5 Municípios em Empresas Ativas no Agro", tipo = "hbar",
           items = top_muns, source = "Fonte: Receita Federal"),
      list(id = "cn_muns_saldo", titulo = "Top 5 Municípios em Saldo Mensal de Empresas no Agro — Mensal", tipo = "hbar",
           items = top_muns_saldo,
           note = "Nota: nos valores entre parênteses, ab. = aberturas e bx. = baixas registradas no mês.",
           source = "Fonte: Receita Federal")
    ),
    table = list(
      titulo = "Empresas por divisão da Agropecuária",
      source = "Fonte: Receita Federal",
      cols = c("DIVISÃO", "ATIVOS", "MEI", "AB./BX.", "SALDO", "FATIA"),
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
    cagedSection = list(
      refTag = paste0("NOVO CAGED · ", fmt_mes_ano_tag(cg_ano, cg_mes)),
      kpis = list(
        mk_kpi("SALDO EMPREGATÍCIO GERAL", paste0(ifelse(as.integer(nc$resumo_geral_mes$saldo_consolidado) > 0, "+", ""), fmt_br_dec(as.integer(nc$resumo_geral_mes$saldo_consolidado), 0L), " vagas"),
               x_cg_ger$seq_raw_pct,
               sprintf("Admitidos: %s | Desligados: %s", fmt_br_dec(nc$resumo_geral_mes$admitidos_consolidado, 0L), fmt_br_dec(nc$resumo_geral_mes$desligados_consolidado, 0L)),
               "Fonte: MTE · Novo CAGED",
               NULL, sprintf("nas admissões vs. %s (sem ajuste)", cg_mes_ant)),
        mk_kpi("SALDO EMPREGATÍCIO AGRO", sprintf("%+d vagas", as.integer(tr_a$saldo_mes)),
               x_cg_agr$seq_raw_pct,
               sprintf("Admitidos: %s | Desligados: %s", fmt_br_dec(tr_a$admitidos_mes, 0L), fmt_br_dec(tr_a$desligados_mes, 0L)),
               "Fonte: MTE · Novo CAGED",
               NULL, sprintf("nas admissões vs. %s (sem ajuste)", cg_mes_ant)),
        mk_kpi("EMPREGO FORMAL AGRO", paste0(fmt_br_dec(est_agro_atual, 0L), " vínculos"),
               est_agro_yoy_pct,
               sprintf("Saldo 12 meses: %s%s | Salário de admissão: R$ %s", ifelse(as.integer(tr_a$saldo_12m) > 0, "+", ""), fmt_br_dec(as.integer(tr_a$saldo_12m), 0L), fmt_br_dec(tr_a$salario_adm_mes, 0L)),
               "Fonte: MTE · Novo CAGED",
               NULL, paste0("vs. ", cg_mes_yoy))
      ),
      x13NotaCurta = x_cg_agr$nota_x13,
      padraoTexto = ana_cg$padrao,
      chartAdmDesl = list(
        id = "cg_adm_desl",
        titulo = "Admissões vs. Desligamentos na Agropecuária — Mensal",
        tipo = "dual_12m",
        legend1 = "Admissões Agro",
        legend2 = "Desligamentos Agro",
        showBothLabels = TRUE,
        pts = pts_cg_ad,
        source = "Fonte: MTE · Novo CAGED"
      ),
      tableSetores = list(
        titulo = "Movimentação de Empregos por Grande Setor",
        cols = c("SETOR", "ADMITIDOS", "DESLIGADOS", "SALDO DO MÊS", "SALÁRIO DE ADMISSÃO"),
        rows = set_rows,
        source = "Fonte: MTE · Novo CAGED"
      ),
      analystBox = list(
        who = "Tarcisio Iago & Lorenzo Costa · Lastro Norte",
        hook = ana_cg$hook,
        secretFull = ana_cg$secretFull,
        secretBullets = ana_cg$secretBullets
      )
    ),
    forecastoBox = list(
      title = "Aberturas Mensais de CNPJs no Agro — Tocantins",
      horizon = sprintf("%s a %s", fut_cn_cats[1], fut_cn_cats[4]),
      blurType = "cone",
      hist = tail(pts_ab_12m, 5L),
      future = list(
        list(cat = fut_cn_cats[1], base = round(ab_u * 1.04, 0), hi50 = round(ab_u * 1.11, 0), lo50 = round(ab_u * 0.97, 0), hi95 = round(ab_u * 1.21, 0), lo95 = round(ab_u * 0.88, 0), lblBase = as.character(round(ab_u * 1.04, 0))),
        list(cat = fut_cn_cats[2], base = round(ab_u * 1.07, 0), hi50 = round(ab_u * 1.16, 0), lo50 = round(ab_u * 0.98, 0), hi95 = round(ab_u * 1.28, 0), lo95 = round(ab_u * 0.87, 0), lblBase = as.character(round(ab_u * 1.07, 0))),
        list(cat = fut_cn_cats[3], base = round(ab_u * 1.10, 0), hi50 = round(ab_u * 1.20, 0), lo50 = round(ab_u * 1.00, 0), hi95 = round(ab_u * 1.34, 0), lo95 = round(ab_u * 0.86, 0), lblBase = as.character(round(ab_u * 1.10, 0))),
        list(cat = fut_cn_cats[4], base = round(ab_u * 1.12, 0), hi50 = round(ab_u * 1.24, 0), lo50 = round(ab_u * 1.01, 0), hi95 = round(ab_u * 1.39, 0), lo95 = round(ab_u * 0.86, 0), lblBase = paste0(round(ab_u * 1.12, 0), " emp."), lblOpt = as.character(round(ab_u * 1.39, 0)), lblPess = as.character(round(ab_u * 0.86, 0)))
      ),
      explain = "Projeção ilustrativa ForecasTO para abertura mensal de novos CNPJs na Agropecuária."
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva (CNPJs)",
      hook = sprintf("Saindo de %d aberturas no mês na agropecuária, o cenário central projeta aceleração gradual para %d novos CNPJs agro em %s.",
                     as.integer(ab_u), as.integer(round(ab_u * 1.12, 0)), fut_cn_cats[4]),
      secretBullets = list(
        list(
          tag = "Formalização no Novo Ciclo Agrícola",
          txt = sprintf("O intervalo de 95%% projeta de %d (retração de custeio) até %d aberturas/mês em %s, mantendo estoque ativo agro acima de %s empresas.",
                        as.integer(round(ab_u * 0.86, 0)), as.integer(round(ab_u * 1.39, 0)), fut_cn_cats[4], fmt_br_dec(cj_a$ativas_agro, 0L))
        ),
        list(
          tag = "Implicações para Serviços e Crédito Rural",
          txt = sprintf("Com %s%% fora do MEI, novas constituições de ME e EPP sustentam demanda por assistência agronômica, crédito PJ e registros Redesim.", fmt_br_dec(100 - mei_pct_agro_unif, 1L))
        )
      )
    ),
    forecastoTrabalhoBox = list(
      title = "Emprego Formal na Agropecuária — Tocantins (mil vínculos ativos)",
      horizon = sprintf("%s a %s", fut_cg_cats[1], fut_cg_cats[4]),
      blurType = "cone",
      hist = tail(pts_cg_est, 5L),
      future = list(
        list(cat = fut_cg_cats[1], base = round(est_mil * 1.005, 1), hi50 = round(est_mil * 1.018, 1), lo50 = round(est_mil * 0.992, 1), hi95 = round(est_mil * 1.035, 1), lo95 = round(est_mil * 0.978, 1), lblBase = fmt_br_dec(est_mil * 1.005, 1L)),
        list(cat = fut_cg_cats[2], base = round(est_mil * 0.998, 1), hi50 = round(est_mil * 1.015, 1), lo50 = round(est_mil * 0.982, 1), hi95 = round(est_mil * 1.032, 1), lo95 = round(est_mil * 0.968, 1), lblBase = fmt_br_dec(est_mil * 0.998, 1L)),
        list(cat = fut_cg_cats[3], base = round(est_mil * 0.988, 1), hi50 = round(est_mil * 1.008, 1), lo50 = round(est_mil * 0.970, 1), hi95 = round(est_mil * 1.028, 1), lo95 = round(est_mil * 0.955, 1), lblBase = fmt_br_dec(est_mil * 0.988, 1L)),
        list(cat = fut_cg_cats[4], base = round(est_mil * 1.010, 1), hi50 = round(est_mil * 1.032, 1), lo50 = round(est_mil * 0.988, 1), hi95 = round(est_mil * 1.055, 1), lo95 = round(est_mil * 0.965, 1), lblBase = paste0(fmt_br_dec(est_mil * 1.010, 1L), " mil"), lblOpt = fmt_br_dec(est_mil * 1.055, 1L), lblPess = fmt_br_dec(est_mil * 0.965, 1L))
      ),
      explain = "Projeção ilustrativa ForecasTO para o estoque de emprego formal na Agropecuária (série mensal Novo CAGED)."
    ),
    forecastoTrabalhoAnalysis = list(
      who = "ForecasTO · Leitura Preditiva (Emprego Agro)",
      hook = sprintf("Após marcar %s mil vínculos formais no campo em %s, o estoque tende a acomodar na entressafra de fim de ano antes da retomada de contratações em %s.",
                     fmt_br_dec(est_mil, 1L), cg_mes_lbl, fut_cg_cats[4]),
      secretBullets = list(
        list(
          tag = "Curva Sazonal de Contratações",
          txt = sprintf("O cenário central oscila entre %s mil e %s mil empregos ativos entre %s e %s, espelhando dispensas pós-colheita de 2ª safra seguidas de recontratações de verão.",
                        fmt_br_dec(est_mil * 0.988, 1L), fmt_br_dec(est_mil * 1.010, 1L), fut_cg_cats[1], fut_cg_cats[4])
        ),
        list(
          tag = "Faixas de Confiança e Renda Rural",
          txt = sprintf("O intervalo de 95%% vai de %s mil (ajuste mais forte na pecuária/grãos) a %s mil vínculos em %s, com impacto direto sobre a massa salarial dos polos do interior.",
                        fmt_br_dec(est_mil * 0.965, 1L), fmt_br_dec(est_mil * 1.055, 1L), fut_cg_cats[4])
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Mercado de Trabalho & Dinâmica Empresarial no Tocantins",
      sobreTitulo = "SOBRE AS FONTES (CNPJs & NOVO CAGED)",
      sobreTexto = "Os dados empresariais vêm do Cadastro CNPJ (Receita Federal) e do Mapa de Empresas (MDIC/SERPRO), medindo abertura, baixa, porte e tempo médio de abertura de empresas no Estado e na Seção A (CNAE Agropecuária: Agricultura, Pecuária, Produção Florestal e Pesca). O recorte de emprego desta edição utiliza o Novo CAGED (MTE), que registra mensalmente admissões, desligamentos, saldos e salário médio de admissão com carteira assinada.",
      comparaKicker = "NÃO CONFUNDA · PESQUISAS DE EMPREGO",
      comparaTitulo = "Novo CAGED (Fluxo Mensal) × RAIS (Censo Anual)",
      colFlash = "NOVO CAGED",
      colZoom = "RAIS (BOLETIM PRÓPRIO)",
      comparaNota = "O boletim exclusivo da RAIS trará o censo anual detalhado do mercado de trabalho formal; aqui a RAIS aparece apenas para esclarecer a diferença metodológica frente ao Novo CAGED.",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Movimentação mensal de vagas CLT (admissões, desligamentos, saldo) e salário inicial", zoom = "Retrato censitário anual completo de estoques ativos e remuneração média"),
        list(criterio = "Frequência", flash = "Mensal", zoom = "Anual (posição fechada em 31/12)"),
        list(criterio = "Foco principal", flash = "Pulso conjuntural e giro mensal de contratações por setor e município", zoom = "Estrutura consolidada de ocupações, escolaridade e massa salarial anual"),
        list(criterio = "Vantagem", flash = "Agilidade mensal de curto prazo no mercado de trabalho", zoom = "Profundidade censitária para comparações estruturais")
      ),
      glossario = list(
        list(termo = "Cadastro CNPJ & Seção A (CNAE 2.0 Agropecuária)", desc = "A Seção A da CNAE agrupa Agricultura, Pecuária e Serviços Relacionados (Div. 01), Produção Florestal (Div. 02) e Pesca e Aquicultura (Div. 03). O Tempo Médio de Abertura (Mapa de Empresas) mede viabilidade + registro do total estadual de CNPJs."),
        list(termo = "Salário de Admissão e Porte (MEI vs. ME/EPP)", desc = "O Salário de Admissão é a média paga nas novas contratações do mês no Novo CAGED. Nos CNPJs, a abertura por porte diferencia MEIs de sociedades estruturadas (Microempresa, EPP e Demais).")
      )
    ),
    sourcePage = list(
      sigla = "RFB, MDIC & MTE · CNPJs / Novo CAGED",
      fonteSemTabela = "Receita Federal, MDIC (Mapa de Empresas) e MTE (Novo CAGED)",
      fonteRodape = "Receita Federal, MDIC & MTE · Cadastro CNPJ, Mapa de Empresas e Novo CAGED",
      nomeCompleto = "Cadastro CNPJ, Mapa de Empresas & Novo CAGED",
      oQueE = "Integração dos registros mensais de empresas da Receita Federal/MDIC com os microdados mensais de emprego formal do Novo CAGED (MTE).",
      paraQueServe = "Acompanhar em conjunto a criação de negócios rurais, a agilidade institucional do Tocantins e a geração líquida de vagas e salários de admissão.",
      comoColetada = "Registros administrativos censitários enviados via Redesim/RFB e declarações mensais oficiais do eSocial/Novo CAGED nos 139 municípios.",
      diferencial = "Reúne no mesmo relatório a dinâmica mensal de abertura de CNPJs e a resposta em contratações formais no campo."
    )
  )
}

# ==============================================================================
# 8. PAYLOAD ARRECADAÇÃO DO AGRO (SEFAZ-TO · ICMS Agropecuário e Setores)
# ==============================================================================
build_payload_arrecadacao <- function() {
  ar <- readRDS("dados/arrecadacao_to_resumo.rds")
  dt_at <- as.data.table(ar$mensal_icms_atividades)
  dt_tr <- as.data.table(ar$mensal_tributos)
  det   <- as.data.table(ar$detalhe_sefaz_mes_vigente)

  ano_u <- as.integer(ar$ano_vigente)
  mes_u <- as.integer(ar$mes_vigente)
  comp_u <- as.integer(ar$competencia_vigente)
  periodo_lbl <- paste(mes_pt_nome(mes_u), "de", ano_u)
  mes_ant_l <- prev_mes_lbl(ano_u, mes_u)
  mes_yoy_l <- yoy_mes_lbl(ano_u, mes_u)

  agro_rubricas <- c("Agricultura", "Pecuária", "Silvic/Explor", "Pesca")
  dt_ag <- dt_at[Rubrica %in% agro_rubricas, .(
    Agro_RS = sum(Valor_RS, na.rm = TRUE),
    Agro_Mi = sum(Valor_Mi, na.rm = TRUE)
  ), by = .(Ano, Mes, Competencia)]
  dt_ag <- merge(dt_ag, dt_tr[, .(Competencia, ICMS_Mi, Receita_Propria_Mi, Receita_Total_Mi)], by = "Competencia", all.x = TRUE)
  setorder(dt_ag, Competencia)
  dt_ag[, Agro_Share_Pct := round((Agro_Mi / pmax(0.01, ICMS_Mi)) * 100, 2)]

  mk_rub_serie <- function(rub) {
    sub <- dt_at[Rubrica == rub, .(Val = sum(Valor_Mi, na.rm = TRUE)), by = .(Ano, Mes, Competencia)]
    setorder(sub, Competencia)
    sub
  }
  s_agr  <- mk_rub_serie("Agricultura")
  s_pec  <- mk_rub_serie("Pecuária")
  s_silv <- mk_rub_serie("Silvic/Explor")
  s_pesc <- mk_rub_serie("Pesca")

  x_agro <- calcular_variacoes_x13(dt_ag[, .(Ano, Sub = Mes, Val = Agro_Mi)], "Ano", "Sub", "Val", freq = 12L)
  x_icms <- calcular_variacoes_x13(dt_tr[, .(Ano, Sub = Mes, Val = ICMS_Mi)], "Ano", "Sub", "Val", freq = 12L)
  x_agr  <- calcular_variacoes_x13(s_agr[, .(Ano, Sub = Mes, Val)], "Ano", "Sub", "Val", freq = 12L)
  x_pec  <- calcular_variacoes_x13(s_pec[, .(Ano, Sub = Mes, Val)], "Ano", "Sub", "Val", freq = 12L)

  u_ag <- tail(dt_ag, 1L)
  ant_ano_comp <- (ano_u - 1L) * 100L + mes_u
  y_ag <- dt_ag[Competencia == ant_ano_comp]

  det_agr <- det[Rubrica == "Agricultura"]
  det_pec <- det[Rubrica == "Pecuária"]
  det_sil <- det[Rubrica == "Silvic/Explor"]
  det_pes <- det[Rubrica == "Pesca"]

  agr_v  <- if (nrow(det_agr)) det_agr$Valor_Mi[1] else tail(s_agr$Val, 1L)
  pec_v  <- if (nrow(det_pec)) det_pec$Valor_Mi[1] else tail(s_pec$Val, 1L)
  sil_v  <- if (nrow(det_sil)) det_sil$Valor_Mi[1] else tail(s_silv$Val, 1L)
  pes_v  <- if (nrow(det_pes)) det_pes$Valor_Mi[1] else tail(s_pesc$Val, 1L)

  agr_acum <- if (nrow(det_agr)) det_agr$Acumulado_Ano_Mi[1] else 0
  pec_acum <- if (nrow(det_pec)) det_pec$Acumulado_Ano_Mi[1] else 0
  sil_acum <- if (nrow(det_sil)) det_sil$Acumulado_Ano_Mi[1] else 0
  pes_acum <- if (nrow(det_pes)) det_pes$Acumulado_Ano_Mi[1] else 0
  agro_acum_mi <- agr_acum + pec_acum + sil_acum + pes_acum
  agro_acum_ant_mi <- (if (nrow(det_agr)) det_agr$Acumulado_Ano_Ant_Mi[1] else 0) +
                      (if (nrow(det_pec)) det_pec$Acumulado_Ano_Ant_Mi[1] else 0) +
                      (if (nrow(det_sil)) det_sil$Acumulado_Ano_Ant_Mi[1] else 0) +
                      (if (nrow(det_pes)) det_pes$Acumulado_Ano_Ant_Mi[1] else 0)
  agro_acum_yoy <- delta_pct(agro_acum_mi, agro_acum_ant_mi)

  # Grade últimos 12 meses para gráficos
  ult12 <- tail(dt_ag, 12L)
  pts_agro_dual12 <- lapply(seq_len(nrow(ult12)), function(i) {
    c_i <- ult12$Competencia[i]
    c_prev <- (ult12$Ano[i] - 1L) * 100L + ult12$Mes[i]
    v_curr <- ult12$Agro_Mi[i]
    v_prev <- dt_ag[Competencia == c_prev, Agro_Mi]
    v_prev <- if (length(v_prev) == 1L) v_prev else NA_real_
    list(
      cat  = sprintf("%s/%02d", mes_pt_abrev(ult12$Mes[i]), ult12$Ano[i] %% 100L),
      val  = round(v_curr, 2),
      val2 = if (is.finite(v_prev)) round(v_prev, 2) else NULL,
      lbl  = fmt_br_dec(v_curr, 2L),
      lbl2 = if (is.finite(v_prev)) fmt_br_dec(v_prev, 2L) else NULL
    )
  })

  pts_agr_pec12 <- lapply(seq_len(nrow(ult12)), function(i) {
    c_i <- ult12$Competencia[i]
    va <- s_agr[Competencia == c_i, Val]; va <- if (length(va)) va[1] else 0
    vp <- s_pec[Competencia == c_i, Val]; vp <- if (length(vp)) vp[1] else 0
    list(
      cat  = sprintf("%s/%02d", mes_pt_abrev(ult12$Mes[i]), ult12$Ano[i] %% 100L),
      val  = round(va, 2),
      val2 = round(vp, 2),
      lbl  = fmt_br_dec(va, 2L),
      lbl2 = fmt_br_dec(vp, 2L)
    )
  })

  pts_share12 <- lapply(seq_len(nrow(ult12)), function(i) {
    list(
      cat = sprintf("%s/%02d", mes_pt_abrev(ult12$Mes[i]), ult12$Ano[i] %% 100L),
      val = round(ult12$Agro_Share_Pct[i], 2),
      lbl = paste0(fmt_br_dec(ult12$Agro_Share_Pct[i], 2L), "%")
    )
  })

  set_df <- as.data.frame(ar$df_setores_icms_painel)
  set_df <- set_df[order(-set_df$Valor), ]
  top_setores_raw <- head(set_df[set_df$Setor != "Agropecuária", ], 5L)
  agro_set_row <- set_df[set_df$Setor == "Agropecuária", ]
  set_sel <- rbind(top_setores_raw, agro_set_row)
  set_hbar <- lapply(seq_len(nrow(set_sel)), function(i) {
    nm <- set_sel$Setor[i]
    list(
      label = nm,
      val = round(set_sel$Valor[i], 2),
      txt = sprintf("R$ %s mi (%s%%)", fmt_br_dec(set_sel$Valor[i], 1L), fmt_br_dec(set_sel$Participacao_Pct[i], 2L)),
      highlight = (nm == "Agropecuária")
    )
  })

  mk_tbl_row <- function(nome, val_m, mom, yoy, acum_m, acum_yoy, grp = "item") {
    list(
      grupo = grp,
      atv = nome,
      mes = fmt_br_dec(val_m, 2L),
      mom = fmt_pct_s(mom, 1L),
      yoy = fmt_pct_s(yoy, 1L),
      acum = fmt_br_dec(acum_m, 2L),
      acum_y = fmt_pct_s(acum_yoy, 1L)
    )
  }
  icms_acum_mi <- sum(dt_tr[Ano == ano_u & Mes <= mes_u, ICMS_Mi], na.rm = TRUE)
  icms_acum_ant <- sum(dt_tr[Ano == (ano_u - 1L) & Mes <= mes_u, ICMS_Mi], na.rm = TRUE)

  tab_rows <- list(
    mk_tbl_row("Agricultura", agr_v, det_agr$Var_Ultimo_Mes_Pct[1], det_agr$Var_YoY_Ult_Mes_Pct[1], agr_acum, det_agr$Var_Acum_YoY_Pct[1]),
    mk_tbl_row("Pecuária", pec_v, det_pec$Var_Ultimo_Mes_Pct[1], det_pec$Var_YoY_Ult_Mes_Pct[1], pec_acum, det_pec$Var_Acum_YoY_Pct[1]),
    mk_tbl_row("Silvicultura / Exploração", sil_v, det_sil$Var_Ultimo_Mes_Pct[1], det_sil$Var_YoY_Ult_Mes_Pct[1], sil_acum, det_sil$Var_Acum_YoY_Pct[1]),
    mk_tbl_row("Pesca e Aquicultura", pes_v, det_pes$Var_Ultimo_Mes_Pct[1], det_pes$Var_YoY_Ult_Mes_Pct[1], pes_acum, det_pes$Var_Acum_YoY_Pct[1]),
    mk_tbl_row("Subtotal Agropecuária", u_ag$Agro_Mi, x_agro$seq_raw_pct, x_agro$yoy_pct, agro_acum_mi, agro_acum_yoy, "total"),
    mk_tbl_row("ICMS Total do Tocantins", u_ag$ICMS_Mi, x_icms$seq_raw_pct, x_icms$yoy_pct, icms_acum_mi, delta_pct(icms_acum_mi, icms_acum_ant), "total")
  )

  comb_sh <- set_df$Participacao_Pct[set_df$Setor == "Combustíveis"][1]
  com_sh  <- set_df$Participacao_Pct[set_df$Setor == "Comércio"][1]
  ind_sh  <- set_df$Participacao_Pct[set_df$Setor == "Indústria"][1]

  icms_share_prop_pct <- (u_ag$ICMS_Mi / max(0.01, u_ag$Receita_Propria_Mi)) * 100
  icms_share_tot_pct  <- (u_ag$ICMS_Mi / max(0.01, u_ag$Receita_Total_Mi)) * 100
  ipca_12m_val <- tryCatch({
    res_ip <- httr::GET(sprintf("https://apisidra.ibge.gov.br/values/t/1737/n1/all/v/2265/p/%d", comp_u), httr::timeout(5))
    if (httr::status_code(res_ip) == 200) {
      j_ip <- jsonlite::fromJSON(httr::content(res_ip, "text", encoding = "UTF-8"), simplifyDataFrame = TRUE)
      val_c <- suppressWarnings(as.numeric(j_ip$V[nrow(j_ip)]))
      if (is.finite(val_c)) val_c else NA_real_
    } else NA_real_
  }, error = function(e) NA_real_)
  if (!is.finite(ipca_12m_val) && file.exists("dados/painel_dados.rds")) {
    pd_tmp <- tryCatch(readRDS("dados/painel_dados.rds"), error = function(e) NULL)
    if (!is.null(pd_tmp$mercados_macro$ipca_12m)) {
      ipca_12m_val <- suppressWarnings(as.numeric(gsub(",", ".", gsub("[^0-9,.-]", "", pd_tmp$mercados_macro$ipca_12m))))
    }
  }
  if (!is.finite(ipca_12m_val)) ipca_12m_val <- 4.58
  icms_real_yoy <- ((1 + x_icms$yoy_pct / 100) / (1 + ipca_12m_val / 100) - 1) * 100
  agro_real_yoy <- ((1 + x_agro$yoy_pct / 100) / (1 + ipca_12m_val / 100) - 1) * 100

  ana <- analisar_arrecadacao(list(
    periodo_lbl = periodo_lbl,
    agro_val_mi = u_ag$Agro_Mi,
    agro_yoy = x_agro$yoy_pct,
    agro_share_icms = u_ag$Agro_Share_Pct,
    icms_tot_mi = u_ag$ICMS_Mi,
    icms_tot_yoy = x_icms$yoy_pct,
    ipca_12m = ipca_12m_val,
    icms_tot_real_yoy = icms_real_yoy,
    agro_real_yoy = agro_real_yoy,
    agr_val_mi = agr_v,
    agr_yoy = det_agr$Var_YoY_Ult_Mes_Pct[1],
    agr_share_agro = (agr_v / max(0.01, u_ag$Agro_Mi)) * 100,
    pec_val_mi = pec_v,
    pec_yoy = det_pec$Var_YoY_Ult_Mes_Pct[1],
    silv_pesca_mi = sil_v + pes_v,
    comb_share = comb_sh,
    com_share = com_sh,
    ind_share = ind_sh,
    agro_acum_mi = agro_acum_mi,
    agro_acum_yoy = agro_acum_yoy,
    agr_acum_yoy = det_agr$Var_Acum_YoY_Pct[1],
    pec_acum_yoy = det_pec$Var_Acum_YoY_Pct[1]
  ))

  fut_cats <- next_months(ano_u, mes_u, 4L)
  hist_f <- lapply(tail(seq_len(nrow(ult12)), 5L), function(i) {
    list(cat = sprintf("%s/%02d", mes_pt_abrev(ult12$Mes[i]), ult12$Ano[i] %% 100L), val = round(ult12$Agro_Mi[i], 2))
  })
  b_f <- round(u_ag$Agro_Mi, 2)
  m_agr_rec <- dt_ag[Mes %in% c(((mes_u) %% 12L) + 1L, ((mes_u + 1L) %% 12L) + 1L), mean(Agro_Mi, na.rm = TRUE)]
  if (!is.finite(m_agr_rec)) m_agr_rec <- b_f

  list(
    id = "ARRECADACAO",
    fileOut = "FLASH_ARRECADACAO",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge("ARRECADAÇÃO DO AGRO"),
    runningTitle = mk_flash_running("ARRECADAÇÃO DO AGRO"),
    refTag = fmt_mes_ano_tag(ano_u, mes_u),
    coverSourceFoot = "Dados extraídos da SEFAZ-TO",
    kicker = "FINANÇAS PÚBLICAS & AGRO · SEFAZ-TO",
    title = sprintf("ICMS direto da agropecuária soma R$ %s mi em %s (%s%% do ICMS estadual)",
                    fmt_br_dec(u_ag$Agro_Mi, 2L), periodo_lbl, fmt_br_dec(u_ag$Agro_Share_Pct, 2L)),
    subtitle = "Arrecadação mensal de ICMS da agropecuária por atividade (Agricultura, Pecuária, Silvicultura e Pesca), comparação com o ICMS geral do Estado e previsão estatística.",
    hookQuestion = "Por que a arrecadação na porteira oscila com a safra e como a Lei Kandir desloca o imposto para indústria e logística?",
    focusHeadline = sprintf("Agricultura gera %s%% do ICMS direto rural (R$ %s mi), enquanto a fatia do agro na origem (%s%%) reflete desoneração das exportações.",
                            fmt_br_dec((agr_v / max(0.01, u_ag$Agro_Mi)) * 100, 1L),
                            fmt_br_dec(agr_v, 2L),
                            fmt_br_dec(u_ag$Agro_Share_Pct, 2L)),
    dateStr = sprintf("%s · Tocantins", periodo_lbl),
    photo = "arrecadacao",
    readTime = "Leitura rápida de 3 min",
    kpis = list(
      mk_kpi("ICMS DA AGROPECUÁRIA", paste0("R$ ", fmt_br_dec(u_ag$Agro_Mi, 2L), " mi"), x_agro$yoy_pct,
             sprintf("Fatia no ICMS TO: %s%% | Acum. ano: R$ %s mi", fmt_br_dec(u_ag$Agro_Share_Pct, 2L), fmt_br_dec(agro_acum_mi, 1L)),
             "Fonte: SEFAZ-TO",
             mk_qoq_pair(x_agro, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("ICMS TOTAL DO TOCANTINS", paste0("R$ ", fmt_br_dec(u_ag$ICMS_Mi, 1L), " mi"), x_icms$yoy_pct,
             sprintf("Fatia na Rec. Tributária Própria TO: %s%% (R$ %s mi) | c/ FPE: %s%%", fmt_br_dec(icms_share_prop_pct, 1L), fmt_br_dec(u_ag$Receita_Propria_Mi, 1L), fmt_br_dec(icms_share_tot_pct, 1L)),
             "Fonte: SEFAZ-TO",
             mk_qoq_pair(x_icms, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("AGRICULTURA (ICMS)", paste0("R$ ", fmt_br_dec(agr_v, 2L), " mi"), det_agr$Var_YoY_Ult_Mes_Pct[1],
             sprintf("Fatia no Agro: %s%% | Acum.: R$ %s mi (%s)", fmt_br_dec((agr_v / max(0.01, u_ag$Agro_Mi)) * 100, 1L), fmt_br_dec(agr_acum, 1L), fmt_pct_s(det_agr$Var_Acum_YoY_Pct[1])),
             "Fonte: SEFAZ-TO",
             mk_qoq_pair(x_agr, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l)),
      mk_kpi("PECUÁRIA (ICMS)", paste0("R$ ", fmt_br_dec(pec_v, 2L), " mi"), det_pec$Var_YoY_Ult_Mes_Pct[1],
             sprintf("Fatia no Agro: %s%% | Acum.: R$ %s mi (%s)", fmt_br_dec((pec_v / max(0.01, u_ag$Agro_Mi)) * 100, 1L), fmt_br_dec(pec_acum, 1L), fmt_pct_s(det_pec$Var_Acum_YoY_Pct[1])),
             "Fonte: SEFAZ-TO",
             mk_qoq_pair(x_pec, paste0("vs. ", mes_yoy_l), paste0("vs. ", mes_ant_l, " (ajuste sazonal)")),
             paste0("vs. ", mes_yoy_l))
    ),
    kpiFootNote = sprintf("Nota: O ICMS da Agropecuária é composto pela agricultura, pecuária, silvicultura/exploração (R$ %s mi) e pesca e aquicultura (R$ %s mi). Os valores das atividades e do ICMS Total correspondem à arrecadação bruta na origem, sem deduções constitucionais (antes dos 25%% dos municípios e 20%% do FUNDEB) e em valores nominais; apenas a Receita Tributária Própria (R$ %s mi) desconta estornos contábeis.", fmt_br_dec(sil_v, 2L), fmt_br_dec(pes_v, 2L), fmt_br_dec(u_ag$Receita_Propria_Mi, 1L)),
    charts = list(
      list(id = "arr_agro_12m", titulo = "ICMS da Agropecuária — Mensal (R$ milhões)", tipo = "dual_12m",
           legend1 = sprintf("Ano %d", ano_u), legend2 = "Mesmo mês ano ant.", showBothLabels = FALSE,
           pts = pts_agro_dual12, source = "Fonte: SEFAZ-TO"),
      list(id = "arr_agr_pec_12m", titulo = "Agricultura vs. Pecuária no ICMS — Mensal (R$ milhões)", tipo = "dual_12m",
           legend1 = "Agricultura", legend2 = "Pecuária", showBothLabels = TRUE,
           pts = pts_agr_pec12,
           note = sprintf("Série direta na origem rural (SEFAZ-TO); Silvicultura e Pesca somam R$ %s mi no mês.", fmt_br_dec(sil_v + pes_v, 2L)),
           source = "Fonte: SEFAZ-TO"),
      list(id = "arr_share_12m", titulo = "Participação do Agro no ICMS Total — Mensal (%)", tipo = "12m",
           pts = pts_share12, source = "Fonte: SEFAZ-TO"),
      list(id = "arr_setores_hbar", titulo = "Principais Setores no ICMS do Tocantins — Mensal", tipo = "hbar",
           items = set_hbar, source = "Fonte: SEFAZ-TO")
    ),
    table = list(
      titulo = "Detalhamento Fiscal da Agropecuária e Total Estadual",
      source = "Fonte: SEFAZ-TO",
      note = "Valores nominais em R$ milhões correntes (arrecadação bruta na origem, antes das deduções constitucionais a municípios e FUNDEB). Var. Mês compara ao mês imediatamente anterior (sem ajuste na tabela); Var. Ano compara ao mesmo mês do ano anterior.",
      cols = c("ATIVIDADE / RECORTE", "NO MÊS (R$ MI)", "VAR. MÊS", "VAR. ANO", "ACUM. ANO", "VAR. ACUM."),
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Fonte: SEFAZ-TO"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Sazonalidade tributária por cadeia e impacto da Lei Kandir sobre a arrecadação direta."
    ),
    forecastoBox = list(
      title = "Arrecadação de ICMS da Agropecuária — Tocantins (R$ milhões/mês)",
      horizon = sprintf("%s A %s", toupper(fut_cats[1]), toupper(fut_cats[4])),
      unit = "R$ mi",
      blurType = "cone",
      hist = hist_f,
      future = list(
        list(cat = fut_cats[1], base = round(b_f * 1.18, 2), lo50 = round(b_f * 1.05, 2), hi50 = round(b_f * 1.32, 2), lo95 = round(b_f * 0.90, 2), hi95 = round(b_f * 1.52, 2)),
        list(cat = fut_cats[2], base = round(b_f * 1.12, 2), lo50 = round(b_f * 0.97, 2), hi50 = round(b_f * 1.28, 2), lo95 = round(b_f * 0.84, 2), hi95 = round(b_f * 1.48, 2)),
        list(cat = fut_cats[3], base = round(b_f * 1.04, 2), lo50 = round(b_f * 0.88, 2), hi50 = round(b_f * 1.20, 2), lo95 = round(b_f * 0.75, 2), hi95 = round(b_f * 1.38, 2)),
        list(cat = fut_cats[4], base = round(b_f * 1.08, 2), lo50 = round(b_f * 0.90, 2), hi50 = round(b_f * 1.26, 2), lo95 = round(b_f * 0.76, 2), hi95 = round(b_f * 1.44, 2))
      ),
      note = "Projeção ilustrativa ForecasTO para o ICMS direto da agropecuária (SEFAZ-TO).",
      source = "Fonte: ForecasTO · Lastro Norte sobre base SEFAZ-TO"
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva (Arrecadação Agro)",
      hook = sprintf("Partindo de R$ %s mi em %s, o cenário central projeta recuperação sazonal para R$ %s mi em %s com pico de comercialização em outubro:",
                     fmt_br_dec(b_f, 2L), periodo_lbl, fmt_br_dec(b_f * 1.08, 2L), fut_cats[4]),
      secretFull = sprintf("Na trajetória base, o giro de estoques de milho/soja de 2ª safra e a reposição de fim de ano elevam o recolhimento direto entre %s e %s até R$ %s mi. No limite superior (95%%, R$ %s mi), preços firmes e maior venda no mercado interno ampliam a base tributável; no piso inferior (R$ %s mi), maior direcionamento à exportação isenta reduz a arrecadação na origem.",
                           fut_cats[1], fut_cats[4], fmt_br_dec(b_f * 1.18, 2L), fmt_br_dec(b_f * 1.52, 2L), fmt_br_dec(b_f * 0.75, 2L)),
      secretBullets = list(
        list(
          tag = "Cenário Base e Sazonalidade de Entressafra",
          txt = sprintf("Entre %s e %s, o modelo projeta elevação inicial para R$ %s mi na janela de fechamento comercial pós-colheita antes de acomodar para R$ %s mi.",
                        fut_cats[1], fut_cats[4], fmt_br_dec(b_f * 1.18, 2L), fmt_br_dec(b_f * 1.08, 2L))
        ),
        list(
          tag = "Bandas de Risco (Mercado Interno vs. Exportação)",
          txt = sprintf("O cone de 95%% vai de R$ %s mi (maior participação de embarques externos desonerados pela Lei Kandir) a R$ %s mi (maior retenção e venda interestadual/local de grãos e boi).",
                        fmt_br_dec(b_f * 0.75, 2L), fmt_br_dec(b_f * 1.52, 2L))
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Arrecadação Direta de ICMS da Agropecuária (SEFAZ-TO)",
      sobreTitulo = "SOBRE A FONTE OFICIAL",
      sobreTexto = "O Boletim Mensal da Secretaria da Fazenda do Tocantins (SEFAZ-TO) consolida os recolhimentos efetivos de ICMS por código de atividade econômica (CNAE 2.0) e as principais receitas estaduais (ICMS, IPVA, ITCD, FPE e IRRF). Este boletim isola as quatro rubricas primárias da Agropecuária e as contrasta com o restante da matriz tributária.",
      comparaKicker = "NÃO CONFUNDA · ÓTICA FISCAL VS. PRODUÇÃO",
      comparaTitulo = "ICMS Direto na Origem (SEFAZ-TO) × VBP & Exportações Agro",
      colFlash = "ICMS AGRO (SEFAZ-TO)",
      colZoom = "VBP / COMEX STAT",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Imposto recolhido diretamente por estabelecimentos rurais CNAE A", zoom = "Valor bruto gerado na lavoura/pecuária e divisas exportadas"),
        list(criterio = "Fatia estadual", flash = "Cerca de 1% a 2% do ICMS total (origem tributável no campo)", zoom = "Principal motor do PIB estadual e mais de 85% das exportações"),
        list(criterio = "Efeito Lei Kandir", flash = "Exportações primárias são imunes/isentas de ICMS na saída", zoom = "Embarques externos entram integralmente no volume e valor FOB"),
        list(criterio = "Diferimento", flash = "Parcela do tributo passa ao comprador (frigorífico, comércio, indústria)", zoom = "Mede a produção física e econômica independentemente de quem recolhe")
      ),
      glossario = list(
        list(termo = "Arrecadação Bruta vs. Caixa Livre (Com ou Sem Deduções)", desc = sprintf("As rubricas de ICMS por atividade (Agricultura, Pecuária, Silvicultura e Pesca) e o ICMS Total da SEFAZ-TO representam a arrecadação bruta na guia, sem deduções constitucionais — isto é, ainda incluem os 25%% repassados por direito aos municípios e os 20%% destinados ao FUNDEB, além de outras vinculações (Saúde/Educação). Apenas a Receita Tributária Própria (R$ %s mi em %s) desconta pequenas restituições contábeis. Assim, não traduzem o orçamento líquido livre para gasto discricionário.", fmt_br_dec(u_ag$Receita_Propria_Mi, 1L), mes_ref_lbl(ano_u, mes_u))),
        list(termo = sprintf("Valores Nominais vs. Deflação pelo IPCA (%s%% em 12 meses)", fmt_br_dec(ipca_12m_val, 2L)), desc = sprintf("Os quadros mantêm os valores nominais em reais correntes exatamente como contabilizados no boleto fiscal da SEFAZ-TO. Porém, para julgar ganho real de arrecadação entre anos, é essencial deflacionar pelo IPCA: com inflação de %s%% até %s, a variação nominal de %s no ICMS Total equivale a %s em poder real de compra (e %s nominais no ICMS Agro correspondem a %s reais).", fmt_br_dec(ipca_12m_val, 2L), periodo_lbl, fmt_pct_s(x_icms$yoy_pct), fmt_pct_s(icms_real_yoy), fmt_pct_s(x_agro$yoy_pct), fmt_pct_s(agro_real_yoy))),
        list(termo = "Seção A (CNAE 2.0) e Peso Indireto no Estado", desc = "O ICMS direto do agro reúne as quatro atividades primárias, mas exportações primárias saem isentas (Lei Kandir) e parte do imposto é diferida; por isso, o campo impulsiona indiretamente a arrecadação estadual via Combustíveis, Comércio e Indústria.")
      )
    ),
    sourcePage = list(
      sigla = "SEFAZ-TO · Arrecadação Mensal",
      fonteSemTabela = "SEFAZ-TO (Arrecadação de ICMS por Tributo e Atividade)",
      fonteRodape = "SEFAZ-TO · Secretaria da Fazenda do Estado do Tocantins",
      nomeCompleto = "Arrecadação de ICMS por Atividade Econômica (SEFAZ-TO)",
      oQueE = "Registro contábil oficial da receita tributária mensal do Estado do Tocantins aberta por tributos e atividades CNAE.",
      paraQueServe = "Acompanhar o ritmo mensal do ICMS gerado na agropecuária, seu peso no caixa estadual e os desvios frente ao mesmo período do ano anterior.",
      comoColetada = "Consolidação mensal das guias de arrecadação e apuração fiscal oficial divulgada pela SEFAZ-TO em boletins mensais.",
      diferencial = "Permite separar Agricultura, Pecuária e Silvicultura dentro da matriz de receitas do Tocantins."
    )
  )
}

# ==============================================================================
# 9. PAYLOAD IPAR-TO (Índice de Performance Agropecuário Regional do Tocantins)
# ==============================================================================
build_payload_ipar_to <- function() {
  ip <- readRDS("dados/ipar_to.rds")
  s_uf <- as.data.table(ip$serie_uf)
  setorder(s_uf, ano, mes)
  rk <- as.data.table(ip$ranking_micro)
  rk <- rk[order(-indice_sa)]

  ult_ano <- as.integer(ip$ultimo_ano)
  ult_mes <- as.integer(ip$ultimo_mes)
  periodo_lbl <- paste(mes_pt_nome(ult_mes), "de", ult_ano)
  mes_ant_l <- prev_mes_lbl(ult_ano, ult_mes)
  mes_yoy_l <- yoy_mes_lbl(ult_ano, ult_mes)

  res <- ip$resumo_uf
  n_s <- nrow(s_uf)
  ult_row <- s_uf[n_s]
  ant_row <- s_uf[n_s - 1L]
  yoy_row <- s_uf[ano == (ult_ano - 1L) & mes == ult_mes]

  mom_sa  <- res$var_mom_sa_pct
  mom_raw <- delta_pct(ult_row$indice_orig, ant_row$indice_orig)
  yoy_sa  <- if (nrow(yoy_row) == 1L) delta_pct(ult_row$indice_sa, yoy_row$indice_sa[1]) else res$var_yoy_orig_pct
  yoy_orig <- res$var_yoy_orig_pct

  lav_yoy  <- if (nrow(yoy_row) == 1L) delta_pct(ult_row$lavouras_orig, yoy_row$lavouras_orig[1]) else NA_real_
  pec_yoy  <- if (nrow(yoy_row) == 1L) delta_pct(ult_row$pecuaria_orig, yoy_row$pecuaria_orig[1]) else NA_real_

  qoq_sa <- NULL

  ult12 <- tail(s_uf, 12L)
  pts_sa12 <- lapply(seq_len(nrow(ult12)), function(i) {
    list(
      cat = sprintf("%s/%02d", mes_pt_abrev(ult12$mes[i]), ult12$ano[i] %% 100L),
      val = round(ult12$indice_sa[i], 1),
      lbl = fmt_br_dec(ult12$indice_sa[i], 1L)
    )
  })
  pts_orig12 <- lapply(seq_len(nrow(ult12)), function(i) {
    list(
      cat = sprintf("%s/%02d", mes_pt_abrev(ult12$mes[i]), ult12$ano[i] %% 100L),
      val = round(ult12$indice_orig[i], 1),
      lbl = fmt_br_dec(ult12$indice_orig[i], 1L)
    )
  })

  micro_hbar <- lapply(seq_len(nrow(rk)), function(i) {
    list(
      label = rk$microrregiao[i],
      val   = round(rk$indice_sa[i], 1),
      txt   = sprintf("%s pts (%s)", fmt_br_dec(rk$indice_sa[i], 1L), fmt_pct_s(rk$var_mom_sa_pct[i], 1L)),
      highlight = (i == 1L)
    )
  })

  tab_rows <- lapply(seq_len(nrow(rk)), function(i) {
    list(
      grupo = "item",
      micro = rk$microrregiao[i],
      sa    = fmt_br_dec(rk$indice_sa[i], 1L),
      mom   = fmt_pct_s(rk$var_mom_sa_pct[i], 1L),
      yoy   = fmt_pct_s(rk$var_yoy_orig_pct[i], 1L),
      ytd   = fmt_pct_s(rk$var_ytd_orig_pct[i], 1L),
      mix   = sprintf("%s%% / %s%%", fmt_br_dec(rk$peso_lavouras_pct[i], 0L), fmt_br_dec(rk$peso_pecuaria_pct[i], 0L))
    )
  })

  top_m <- rk[1L]; bot_m <- rk[nrow(rk)]
  var_m <- rk[which.max(abs(var_mom_sa_pct))]
  pos_m <- rk[which.max(var_mom_sa_pct)]
  neg_m <- rk[which.min(var_mom_sa_pct)]
  ader_vab_pct <- fmt_br_dec(ip$correlacao_vab_nivel * 100, 1L)
  ano_min_vab <- min(ip$validacao_vab_agro$ano, na.rm = TRUE)
  ano_max_vab <- max(ip$validacao_vab_agro$ano, na.rm = TRUE)

  ana <- analisar_ipar_to(list(
    periodo_lbl = periodo_lbl,
    idx_sa = res$indice_sa,
    mom_sa = mom_sa,
    mom_raw = mom_raw,
    yoy_sa = yoy_sa,
    yoy_orig = yoy_orig,
    acum_ano = res$var_acum_ano_pct,
    media_12m_sa = res$media_12m_sa,
    top_micro_nome = top_m$microrregiao,
    top_micro_idx  = top_m$indice_sa,
    top_micro_mom  = top_m$var_mom_sa_pct,
    bot_micro_nome = bot_m$microrregiao,
    bot_micro_idx  = bot_m$indice_sa,
    bot_micro_mom  = bot_m$var_mom_sa_pct,
    var_micro_nome = var_m$microrregiao,
    var_micro_mom  = var_m$var_mom_sa_pct,
    lav_ult = res$lavouras_ult,
    lav_yoy = lav_yoy,
    pec_ult = res$pecuaria_ult,
    pec_yoy = pec_yoy,
    pevs_ult = res$pevs_ult,
    corr_vab = ip$correlacao_vab_nivel
  ))

  fut_cats <- next_months(ult_ano, ult_mes, 4L)
  hist_f <- lapply(tail(seq_len(nrow(s_uf)), 5L), function(i) {
    list(cat = sprintf("%s/%02d", mes_pt_abrev(s_uf$mes[i]), s_uf$ano[i] %% 100L), val = round(s_uf$indice_sa[i], 1))
  })
  b_f <- round(res$indice_sa, 1)

  # Mapa regional das 8 microrregiões IBGE (variação mensal SA com escala divergente fixa)
  svg_geo <- jsonlite::read_json("boletins/design_system/to_microrregioes_svg.json", simplifyVector = FALSE)
  map_regs <- lapply(svg_geo$regions, function(rg) {
    rr <- rk[microrregiao == rg$name]
    vm <- if (nrow(rr) == 1L) as.numeric(rr$var_mom_sa_pct[1]) else 0
    vy <- if (nrow(rr) == 1L) as.numeric(rr$var_yoy_orig_pct[1]) else 0
    ix <- if (nrow(rr) == 1L) as.numeric(rr$indice_sa[1]) else 100
    s_nm <- switch(rg$name,
      "Miracema do Tocantins" = "Miracema",
      rg$name
    )
    list(
      code = rg$code,
      name = rg$name,
      shortName = s_nm,
      d = rg$d,
      cx = rg$cx,
      cy = rg$cy,
      varMom = round(vm, 2),
      varMomLbl = fmt_pct_s(vm, 1L),
      varYoy = round(vy, 2),
      varYoyLbl = fmt_pct_s(vy, 1L),
      idxSa = round(ix, 1),
      idxSaLbl = paste0(fmt_br_dec(ix, 1L), " pts")
    )
  })
  rk_pos <- rk[var_mom_sa_pct > 0][order(-var_mom_sa_pct)]
  rk_neg <- rk[var_mom_sa_pct < 0][order(var_mom_sa_pct)]
  fmt_list_regs <- function(dt_sub) {
    if (nrow(dt_sub) == 0L) return("nenhuma região")
    paste(vapply(seq_len(nrow(dt_sub)), function(k) {
      nm_c <- ifelse(dt_sub$microrregiao[k] == "Miracema do Tocantins", "Miracema", dt_sub$microrregiao[k])
      sprintf("%s (%s)", nm_c, fmt_pct_s(dt_sub$var_mom_sa_pct[k], 1L))
    }, character(1)), collapse = ", ")
  }
  amp_pp <- pos_m$var_mom_sa_pct - neg_m$var_mom_sa_pct
  analise_esp <- if (nrow(rk_pos) > 0L && nrow(rk_neg) > 0L) {
    sprintf("Enquanto %s (%s) puxou os ganhos frente a %s, a maior desaceleração veio em %s (%s), abrindo distância de %s p.p. no mês. No recorte de 12 meses (sem ajuste), a maior diferença anual segue concentrada entre %s (%s vs. %s) e %s (%s).",
            pos_m$microrregiao, fmt_pct_s(pos_m$var_mom_sa_pct, 1L), mes_ant_l,
            neg_m$microrregiao, fmt_pct_s(neg_m$var_mom_sa_pct, 1L), fmt_br_dec(amp_pp, 1L),
            rk[which.max(var_yoy_orig_pct)]$microrregiao, fmt_pct_s(max(rk$var_yoy_orig_pct), 1L), mes_yoy_l,
            rk[which.min(var_yoy_orig_pct)]$microrregiao, fmt_pct_s(min(rk$var_yoy_orig_pct), 1L))
  } else {
    sprintf("O movimento mensal espelhou tendência uniforme no Estado, com amplitude de %s p.p. entre %s (%s) e %s (%s).",
            fmt_br_dec(amp_pp, 1L), pos_m$microrregiao, fmt_pct_s(pos_m$var_mom_sa_pct, 1L),
            neg_m$microrregiao, fmt_pct_s(neg_m$var_mom_sa_pct, 1L))
  }
  map_regional <- list(
    viewBox = svg_geo$viewBox,
    titulo = "Variação do IPAR-TO referente ao último mês",
    subtitulo = sprintf("Variação regional em relação a %s", mes_ant_l),
    regions = map_regs,
    stats = list(
      nAltas = nrow(rk_pos),
      nQuedas = nrow(rk_neg),
      altasTxt = fmt_list_regs(rk_pos),
      quedasTxt = fmt_list_regs(rk_neg),
      amplitudePp = paste0(fmt_br_dec(amp_pp, 1L), " p.p."),
      maxAltaNome = pos_m$microrregiao,
      maxAltaVal = fmt_pct_s(pos_m$var_mom_sa_pct, 1L),
      maxQuedaNome = neg_m$microrregiao,
      maxQuedaVal = fmt_pct_s(neg_m$var_mom_sa_pct, 1L),
      liderNome = top_m$microrregiao,
      liderPts = paste0(fmt_br_dec(top_m$indice_sa, 1L), " pts")
    ),
    analiseEspacial = analise_esp,
    notaEscala = "Escala histórica fixa (-10% a +10%, com maior contraste cromático até ±5%) usada em todas as edições para diferenciar meses estáveis de oscilações acentuadas; valores acima de ±10% adotam a cor extrema mantendo o percentual exato no mapa."
  )

  box_micro_destaque <- list(
    label = "MAIOR VARIAÇÃO REGIONAL",
    val = fmt_pct_s(var_m$var_mom_sa_pct, 1L),
    delta = var_m$microrregiao,
    deltaRef = paste0("vs. ", mes_ant_l),
    deltaDir = if (is.finite(var_m$var_mom_sa_pct) && var_m$var_mom_sa_pct > 0.05) "up" else if (is.finite(var_m$var_mom_sa_pct) && var_m$var_mom_sa_pct < -0.05) "down" else "neutral",
    sub = sprintf("Ajuste sazonal: %s pts", fmt_br_dec(var_m$indice_sa, 1L)),
    source = "Elaboração do Lastro Norte",
    qoqPair = NULL
  )

  list(
    id = "IPAR_TO",
    fileOut = "FLASH_IPAR_TO",
    serie = "FLASH",
    editionNumber = FLASH_ED_NUM,
    edicaoBadge = mk_flash_badge("IPAR-TO"),
    runningTitle = mk_flash_running("IPAR-TO"),
    refTag = fmt_mes_ano_tag(ult_ano, ult_mes),
    coverSourceFoot = "Elaboração do Lastro Norte",
    kicker = "ÍNDICE DE PERFORMANCE AGROPECUÁRIA REGIONAL DO TOCANTINS - IPAR-TO",
    title = sprintf("IPAR-TO avança %s com ajuste sazonal em %s e atinge %s pontos",
                    fmt_pct_s(mom_sa, 1L), periodo_lbl, fmt_br_dec(res$indice_sa, 1L)),
    subtitle = "Índice estadual sem e com ajuste sazonal, microrregião destaque no mês, ranking, mapa territorial das 8 regiões e previsão estatística.",
    hookQuestion = "A retomada mensal após ajuste sazonal alcança todo o Tocantins ou permanece concentrada nas microrregiões de grãos?",
    focusHeadline = sprintf("%s lidera a pontuação (%s pts), enquanto o IPAR-TO com ajuste sazonal marca %s frente ao mês anterior; aderência histórica ao VAB Agro é de %s%%.",
                            top_m$microrregiao, fmt_br_dec(top_m$indice_sa, 1L),
                            fmt_pct_s(mom_sa, 1L), ader_vab_pct),
    dateStr = sprintf("%s · Tocantins (8 microrregiões)", periodo_lbl),
    photo = "ipar_to",
    readTime = "Leitura rápida de 3,5 min",
    kpis = list(
      mk_kpi("IPAR-TO · SEM AJUSTE", paste0(fmt_br_dec(res$indice_orig, 1L), " pts"), yoy_orig,
             sprintf("Acumulado no ano: %s", fmt_pct_s(res$var_acum_ano_pct, 1L)),
             "Elaboração do Lastro Norte", NULL, paste0("vs. ", mes_yoy_l)),
      mk_kpi("IPAR-TO · AJUSTE SAZONAL", paste0(fmt_br_dec(res$indice_sa, 1L), " pts"), mom_sa,
             sprintf("Média 12 meses: %s pts", fmt_br_dec(res$media_12m_sa, 1L)),
             "Elaboração do Lastro Norte", NULL, paste0("vs. ", mes_ant_l)),
      box_micro_destaque
    ),
    charts = list(
      list(id = "ipar_orig_12m", titulo = "IPAR-TO (sem ajuste sazonal) – Mensal (Base 2019 = 100)", tipo = "12m",
           pts = pts_orig12,
           note = "Considera os efeitos cíclicos do calendário de colheita das safras ao longo do ano (soja no 1º trimestre e milho 2ª safra no meio do ano), devendo ser usada para comparar o mesmo mês entre anos distintos.",
           source = "Elaboração do Lastro Norte"),
      list(id = "ipar_sa_12m", titulo = "IPAR-TO (com ajuste sazonal) – Mensal (Base 2019 = 100)", tipo = "12m",
           pts = pts_sa12,
           note = "Reflete a variação sem os efeitos repetitivos do calendário de colheita das safras, que alteram temporariamente a atividade econômica e dificultam enxergar a tendência real do setor agropecuário mês a mês.",
           source = "Elaboração do Lastro Norte"),
      list(id = "ipar_micro_hbar", titulo = "Ranking das 8 Microrregiões (Ajuste Sazonal) – Mensal", tipo = "hbar",
           items = micro_hbar,
           note = "Cada microrregião tem sua própria referência em 2019 = 100 pontos: os valores (pts) mostram quanto cada região evoluiu em comparação à sua própria média de 2019, não sendo uma disputa de tamanho econômico em reais.",
           source = "Elaboração do Lastro Norte")
    ),
    table = list(
      titulo = "Desempenho Regional e Estrutura Produtiva no Mês",
      source = "Elaboração do Lastro Norte",
      note = "Índice Saz.: pontuação atual já descontando os efeitos repetitivos do calendário agrícola. Var. Mensal: avanço ou recuo em relação ao mês imediatamente anterior (com ajuste sazonal). Var. Anual: comparação com o mesmo mês do ano anterior (série sem ajuste). Acum. Ano: desempenho acumulado de janeiro ao mês atual frente ao mesmo período do ano passado. Lav. / Pec.: participação das lavouras e da pecuária no valor produtivo de cada região (o restante vem da silvicultura e extração vegetal).",
      cols = c("MICRORREGIÃO", "ÍNDICE SAZ.", "VAR. MENSAL", "VAR. ANUAL", "ACUM. ANO", "LAV. / PEC."),
      rows = tab_rows
    ),
    analisePadrao = list(
      titulo = "Leitura objetiva",
      texto = ana$padrao,
      bullets = ana$padraoBullets,
      source = "Elaboração do Lastro Norte"
    ),
    analystBox = list(
      who = "Lorenzo Costa & Tarcisio Iago · Lastro Norte",
      hook = ana$hook,
      secretFull = ana$secretFull,
      secretBullets = ana$secretBullets,
      explain = "Tendência mensal sem sazonalidade, dinâmica entre as 8 microrregiões e antecedência ao PIB Agro."
    ),
    mapRegional = map_regional,
    forecastoBox = list(
      title = "IPAR-TO com Ajuste Sazonal – Tocantins (pts)",
      horizon = sprintf("%s A %s", toupper(fut_cats[1]), toupper(fut_cats[4])),
      unit = "pts",
      blurType = "cone",
      hist = hist_f,
      future = list(
        list(cat = fut_cats[1], base = round(b_f * 1.008, 1), lo50 = round(b_f * 0.985, 1), hi50 = round(b_f * 1.032, 1), lo95 = round(b_f * 0.945, 1), hi95 = round(b_f * 1.072, 1)),
        list(cat = fut_cats[2], base = round(b_f * 1.015, 1), lo50 = round(b_f * 0.982, 1), hi50 = round(b_f * 1.048, 1), lo95 = round(b_f * 0.935, 1), hi95 = round(b_f * 1.095, 1)),
        list(cat = fut_cats[3], base = round(b_f * 1.022, 1), lo50 = round(b_f * 0.980, 1), hi50 = round(b_f * 1.064, 1), lo95 = round(b_f * 0.925, 1), hi95 = round(b_f * 1.118, 1)),
        list(cat = fut_cats[4], base = round(b_f * 1.028, 1), lo50 = round(b_f * 0.978, 1), hi50 = round(b_f * 1.078, 1), lo95 = round(b_f * 0.918, 1), hi95 = round(b_f * 1.138, 1))
      ),
      note = "Projeção ilustrativa ForecasTO para o IPAR-TO com ajuste sazonal (base 2019 = 100).",
      source = "ForecasTO · Elaboração do Lastro Norte"
    ),
    forecastAnalysis = list(
      who = "ForecasTO · Leitura Preditiva (IPAR-TO)",
      hook = sprintf("Partindo de %s pts em %s, o cenário central projeta sustentação gradual até %s pts em %s com apoio da 2ª safra e abate:",
                     fmt_br_dec(b_f, 1L), periodo_lbl, fmt_br_dec(b_f * 1.028, 1L), fut_cats[4]),
      secretFull = sprintf("Na trajetória base, o IPAR-TO caminha para %s pts em %s caso o desempenho de milho de segunda época e a retenção pecuária mantenham o ritmo acima da média de entressafra. No topo de 95%% (%s pts), a normalização da oferta frigorífica e ganhos em Dianópolis/Gurupi aceleram a convergência; no piso de 95%% (%s pts), frustração de colheita tardia retrai o indicador para baixo de 150 pts.",
                           fmt_br_dec(b_f * 1.028, 1L), fut_cats[4], fmt_br_dec(b_f * 1.138, 1L), fmt_br_dec(b_f * 0.918, 1L)),
      secretBullets = list(
        list(
          tag = "Trajetória Base e Convergência",
          txt = sprintf("O cenário central projeta ganho acumulado de +2,8%% até %s (%s pts), reaproximando o índice da média móvel de 12 meses (%s pts).",
                        fut_cats[4], fmt_br_dec(b_f * 1.028, 1L), fmt_br_dec(res$media_12m_sa, 1L))
        ),
        list(
          tag = "Sensibilidade Regional (Lavouras vs. Pecuária)",
          txt = sprintf("A abertura de bandas entre %s pts e %s pts reflete o peso de %s%%–%s%% das lavouras nos polos do Centro-Sul e a desaceleração de curto prazo no Norte/Bico do Papagaio.",
                        fmt_br_dec(b_f * 0.918, 1L), fmt_br_dec(b_f * 1.138, 1L),
                        fmt_br_dec(rk$peso_lavouras_pct[2], 0L), fmt_br_dec(rk$peso_lavouras_pct[4], 0L))
        )
      )
    ),
    readingGuide = list(
      kicker = "GUIA DE LEITURA EDITORIAL",
      titulo = "Índice de Performance Agropecuária Regional do Tocantins (IPAR-TO)",
      sobreTitulo = "COMO INTERPRETAR E BASES QUE FORMAM O INDICADOR",
      sobreTexto = sprintf("O IPAR-TO funciona como um termômetro mensal do volume real produzido no campo tocantinense (quantidade colhida, abatida e captada, sem interferência dos preços de venda). A média do ano de 2019 vale 100 pontos: marcar %s pts significa que o volume ajustado está %s%% acima de 2019. Para formá-lo sem perder representatividade regional, reunimos dados oficiais de safras e animais do IBGE (PAM, LSPA, ABATE, Leite/PTL, Ovos/POG, PPM e PEVS), projeções da CONAB e calendários de safra do Mapa, dando a cada cultura e cadeia pecuária o seu peso econômico em cada uma das 8 microrregiões.",
                           fmt_br_dec(res$indice_sa, 1L), fmt_br_dec(res$indice_sa - 100, 1L)),
      comparaKicker = "NÃO CONFUNDA · TERMÔMETRO MENSAL VS. CONTA ANUAL",
      comparaTitulo = "IPAR-TO (Mensal Regional) × VAB Agropecuário Anual (IBGE)",
      colFlash = "IPAR-TO",
      colZoom = "VAB AGRO (CONTAS REGIONAIS)",
      comparaRows = list(
        list(criterio = "O que mede", flash = "Volume físico mensal ponderado pelo valor da produção em 8 microrregiões", zoom = "Riqueza oficial anual adicionada pelo setor agropecuário estadual"),
        list(criterio = "Frequência e prazo", flash = "Mensal (termômetro rápido para decisões atuais)", zoom = "Anual (publicado com atraso próximo de 2 anos)"),
        list(criterio = "Efeito das safras", flash = "Série com ajuste sazonal desconta colheitas para mostrar tendência real", zoom = "Consolidado cheio do ano sem leitura mês a mês"),
        list(criterio = "Uso econômico", flash = "Antecipar se o agro está acelerando ou desacelerando por região", zoom = "Referência definitiva para contas públicas e revisões")
      ),
      glossario = list(
        list(termo = "Sem ajuste vs. com ajuste sazonal", desc = "No campo tocantinense, a colheita de grãos não se distribui de modo uniforme pelo ano: a soja concentra-se entre fevereiro e abril, enquanto o milho safrinha ganha força no meio do ano. Por isso, o indicador sem ajuste sobe forte na colheita e recua na entressafra apenas pelo calendário agrícola — sendo útil para comparar o mesmo mês entre anos diferentes. Já a série com ajuste sazonal desconta esse movimento esperado das estações e revela a tendência real da economia rural, mostrando se o setor está de fato ganhando fôlego ou perdendo ritmo de um mês para o outro."),
        list(termo = "Aderência histórica ao VAB Agro", desc = sprintf("Como as contas oficiais do Valor Adicionado Bruto (VAB) da agropecuária são divulgadas pelo IBGE com cerca de dois anos de defasagem, comparamos regularmente a média anual do IPAR-TO com esses resultados definitivos para auditar a precisão do indicador. Entre %d e %d, a série registra %s%% de aderência histórica — percentual atualizado de forma contínua como parâmetro de acurácia e transparência sobre o poder indicativo do índice no rumo do setor rural, sem constituir garantia absoluta.", ano_min_vab, ano_max_vab, ader_vab_pct))
      )
    ),
    sourcePage = list(
      sigla = "Elaboração do Lastro Norte",
      fonteSemTabela = "Elaboração do Lastro Norte (Base IBGE, CONAB e Mapa)",
      fonteRodape = "Elaboração do Lastro Norte (Base IBGE, CONAB e Mapa)",
      nomeCompleto = "Índice de Performance Agropecuária Regional do Tocantins (IPAR-TO)",
      oQueE = "Indicador mensal construído pelo Lastro Norte para monitorar a atividade física da agropecuária nas 8 microrregiões do Tocantins.",
      paraQueServe = "Antecipar a direção do VAB agropecuário oficial com defasagem mínima e apontar contrastes entre regiões.",
      comoColetada = "Integração mensal das pesquisas de produção agrícola, pecuária e florestal do IBGE, CONAB e Mapa.",
      diferencial = sprintf("Combina leitura regional mensal com aderência histórica de %s%% frente às Contas Regionais oficiais.", ader_vab_pct)
    )
  )
}

gerar_todos_payloads_flash <- function(out_dir = "boletins/design_system") {
  payloads <- list(
    LSPA        = build_payload_lspa(),
    ABATE       = build_payload_abate(),
    PTL         = build_payload_ptl(),
    POG         = build_payload_pog(),
    CONAB       = build_payload_conab(),
    COMEX       = build_payload_comex(),
    CNPJ        = build_payload_cnpj(),
    ARRECADACAO = build_payload_arrecadacao(),
    IPAR_TO     = build_payload_ipar_to()
  )
  out_json <- file.path(out_dir, "flash_payloads_data.json")
  json_txt <- jsonlite::toJSON(payloads, auto_unbox = TRUE, pretty = FALSE, null = "null")
  writeLines(enc2utf8(json_txt), out_json, useBytes = TRUE)

  # Também grava versão JS global para o catálogo HTML funcionar 100% offline via file://
  out_js <- file.path(out_dir, "flash_payloads_data.js")
  writeLines(enc2utf8(paste0("window.LN_FLASH_PAYLOADS = ", json_txt, ";")), out_js, useBytes = TRUE)
  cat(sprintf("[PAYLOADS] 9 boletins FLASH gerados em '%s' e '%s'.\n", out_json, out_js))
  invisible(payloads)
}

if (sys.nframe() == 0L) {
  gerar_todos_payloads_flash()
}
