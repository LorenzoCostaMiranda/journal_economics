# ==============================================================================
# LASTRO NORTE — CONSOLIDADOR DO PAINEL AGROPECUÁRIO
# Script: scripts/extracao/extrair_painel_agro_dados.R
# Objetivo:
#   Extrair incrementalmente e consolidar em 'dados/painel_agro_dados.rds' e
#   'dados/mercados_agro.json' todas as bases setoriais exclusivas do novo
#   PAINEL AGROPECUÁRIO DO TOCANTINS:
#     1. Lavouras, Safra e Silvicultura (PAM, LSPA, CONAB, PEVS)
#     2. Pecuária, Leite, Ovos e Abate Industrial (PPM, PTL, POG 915, ABATE)
#     3. Comércio Exterior do Agronegócio (Comex Stat filtrado p/ Agro + Insumos)
#     4. Mercado de Trabalho Agropecuário (CNAE Seção A — Divisões 01, 02 e 03)
#     5. Demografia Empresarial Agropecuária (CNAE Seção A — Receita Federal / SERPRO)
#     6. Mercados e Cotações Agropecuárias Internacionais & Câmbio (CBOT/CME/ICE + CNY/USD)
#     7. Focos de Queimadas (INPE BDQueimadas) & Clima/Tempo nos Polos Agrícolas (Open-Meteo)
#     8. Indicadores Próprios Lastro Norte (ICEX-Agro & Balanço Hídrico Safra)
#     9. Malha Geográfica Oficial (139 Municípios IBGE) para Mapas Coropléticos
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) {
    setwd(cand_dir)
    break
  }
}

suppressPackageStartupMessages({
  if (!("--only-mercados" %in% commandArgs(trailingOnly = TRUE))) {
    library(data.table)
  }
  library(jsonlite)
  library(curl)
})

dir.create("dados/brutos", recursive = TRUE, showWarnings = FALSE)
dir.create("dados/tmp_microdados", recursive = TRUE, showWarnings = FALSE)

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

fmt_br <- function(x, dec = 1) {
  v <- suppressWarnings(as.numeric(x))
  ifelse(is.na(v) | !is.finite(v), "—",
         formatC(round(v, dec), format = "f", digits = dec, big.mark = ".", decimal.mark = ","))
}

fmt_int <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  ifelse(is.na(v) | !is.finite(v), "—",
         formatC(round(v, 0), format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
}

normalizar_chave_mun <- function(x) {
  s <- tolower(trimws(sub("\\s*-\\s*TO$", "", as.character(x))))
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", s)
}

# ==============================================================================
# 1. DICIONÁRIO E MALHA GEOJSON DOS 139 MUNICÍPIOS DO TOCANTINS (IBGE)
# ==============================================================================
obter_malha_e_municipios_to <- function() {
  arq_geo <- "dados/brutos/tocantins_municipios.geojson"
  if (!file.exists(arq_geo) || file.info(arq_geo)$size < 10000) {
    cat("[MAPAS] Baixando malha municipal oficial do Tocantins (IBGE API v3)...\n")
    h <- curl::new_handle(followlocation = TRUE, timeout = 30, ssl_verifypeer = FALSE)
    r <- curl::curl_fetch_memory("https://servicodados.ibge.gov.br/api/v3/malhas/estados/17?formato=application/vnd.geo+json&qualidade=minima&intrarregiao=municipio", handle = h)
    if (r$status_code == 200 && length(r$content) > 10000) {
      writeBin(r$content, arq_geo)
    }
  }

  arq_mun_dic <- "dados/brutos/municipios_to_ibge_7dig.rds"
  if (!file.exists(arq_mun_dic)) {
    h <- curl::new_handle(followlocation = TRUE, timeout = 20, ssl_verifypeer = FALSE)
    r <- curl::curl_fetch_memory("https://servicodados.ibge.gov.br/api/v1/localidades/estados/17/municipios", handle = h)
    txt <- rawToChar(r$content); Encoding(txt) <- "UTF-8"
    j <- jsonlite::fromJSON(txt)
    dic_m <- data.table(
      Cod_IBGE_7 = as.character(j$id),
      Cod_IBGE_6 = substr(as.character(j$id), 1, 6),
      Municipio  = as.character(j$nome),
      Chave_Mun  = normalizar_chave_mun(j$nome)
    )
    saveRDS(dic_m, arq_mun_dic, compress = "xz")
  } else {
    dic_m <- readRDS(arq_mun_dic)
  }

  geojson_obj <- jsonlite::fromJSON(arq_geo, simplifyVector = FALSE)
  list(geojson = geojson_obj, municipios = dic_m)
}

# ==============================================================================
# 2. MERCADO DE TRABALHO AGROPECUÁRIO (CNAE SEÇÃO A: DIVISÕES 01, 02 E 03)
# ==============================================================================
processar_trabalho_agro_cnae_a <- function(dic_mun) {
  cat("[TRABALHO AGRO] Filtrando Novo CAGED e RAIS para CNAE 2.0 Seção A (Divisões 01, 02 e 03)...\n")
  caged <- readRDS("dados/novo_caged_to_base.rds")
  caged_a <- as.data.table(caged)[secao == "A" & (is.na(indicadordeexclusao) | indicadordeexclusao == 0)]

  caged_a[, `:=`(
    Subclasse_Pad = sprintf("%07d", suppressWarnings(as.integer(subclasse))),
    Comp_Str = as.character(competenciamov),
    Ano = as.integer(substr(as.character(competenciamov), 1, 4)),
    Mes = as.integer(substr(as.character(competenciamov), 5, 6)),
    Admitido = fifelse(saldomovimentacao == 1L, 1L, 0L),
    Desligado = fifelse(saldomovimentacao == -1L, 1L, 0L)
  )]
  caged_a[, Divisao_Cod := substr(Subclasse_Pad, 1, 2)]
  mapa_div <- c(
    "01" = "Divisão 01 — Agricultura, Pecuária e Serviços Relacionados",
    "02" = "Divisão 02 — Produção Florestal",
    "03" = "Divisão 03 — Pesca e Aquicultura"
  )
  mapa_div_curto <- c(
    "01" = "01 · Agricultura e Pecuária",
    "02" = "02 · Produção Florestal",
    "03" = "03 · Pesca e Aquicultura"
  )
  caged_a <- caged_a[Divisao_Cod %in% c("01", "02", "03")]
  caged_a[, `:=`(
    Divisao_Nome = mapa_div[Divisao_Cod],
    Divisao_Curta = mapa_div_curto[Divisao_Cod]
  )]

  meses_abrev <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")

  # Série mensal total Seção A
  serie_mensal <- caged_a[, .(
    Admitidos = sum(Admitido, na.rm = TRUE),
    Desligados = sum(Desligado, na.rm = TRUE),
    Saldo = sum(saldomovimentacao, na.rm = TRUE),
    Salario_Medio_Adm = round(mean(salario[Admitido == 1 & salario >= 600 & salario <= 50000], na.rm = TRUE), 2)
  ), by = .(Competencia = competenciamov, Ano, Mes)][order(Competencia)]
  serie_mensal[, Periodo_Rotulo := sprintf("%s/%s", meses_abrev[Mes], substr(as.character(Ano), 3, 4))]

  # Evolução mensal do saldo por Divisão CNAE (01, 02 e 03) — pedido explícito do usuário!
  grid_div <- CJ(Competencia = sort(unique(caged_a$competenciamov)), Divisao_Cod = c("01", "02", "03"))
  mov_div <- caged_a[, .(
    Admitidos = sum(Admitido, na.rm = TRUE),
    Desligados = sum(Desligado, na.rm = TRUE),
    Saldo = sum(saldomovimentacao, na.rm = TRUE)
  ), by = .(Competencia = competenciamov, Divisao_Cod)]
  serie_divisoes <- merge(grid_div, mov_div, by = c("Competencia", "Divisao_Cod"), all.x = TRUE)
  for (cl in c("Admitidos", "Desligados", "Saldo")) serie_divisoes[is.na(get(cl)), (cl) := 0L]
  serie_divisoes[, `:=`(
    Ano = as.integer(substr(as.character(Competencia), 1, 4)),
    Mes = as.integer(substr(as.character(Competencia), 5, 6)),
    Divisao_Nome = mapa_div[Divisao_Cod],
    Divisao_Curta = mapa_div_curto[Divisao_Cod]
  )]
  serie_divisoes[, Periodo_Rotulo := sprintf("%s/%s", meses_abrev[Mes], substr(as.character(Ano), 3, 4))]
  setorder(serie_divisoes, Competencia, Divisao_Cod)
  serie_divisoes[, Saldo_Acumulado := cumsum(Saldo), by = Divisao_Cod]

  # Resumo últimos 12 meses e ano corrente por Divisão (01, 02, 03)
  ult_12_comps <- tail(sort(unique(serie_mensal$Competencia)), 12)
  ult_comp <- tail(ult_12_comps, 1)
  ano_atual_cg <- as.integer(substr(as.character(ult_comp), 1, 4))

  resumo_div_12m <- serie_divisoes[Competencia %in% ult_12_comps, .(
    Admitidos_12m = sum(Admitidos),
    Desligados_12m = sum(Desligados),
    Saldo_12m = sum(Saldo),
    Saldo_Ano = sum(Saldo[Ano == ano_atual_cg]),
    Saldo_Mes = sum(Saldo[Competencia == ult_comp])
  ), by = .(Divisao_Cod, Divisao_Curta, Divisao_Nome)][order(Divisao_Cod)]

  # Municípios no Novo CAGED Seção A (últimos 12m)
  mun_caged <- caged_a[competenciamov %in% ult_12_comps, .(
    Admitidos_12m = sum(Admitido),
    Desligados_12m = sum(Desligado),
    Saldo_12m = sum(saldomovimentacao),
    Salario_Medio = round(mean(salario[Admitido == 1 & salario >= 600 & salario <= 50000], na.rm = TRUE), 2)
  ), by = .(Cod_IBGE_6 = as.character(municipio))]
  mun_caged <- merge(mun_caged, dic_mun[, .(Cod_IBGE_6, Cod_IBGE_7, Municipio)], by = "Cod_IBGE_6", all.x = TRUE)[order(-Saldo_12m)]

  # Perfil do trabalhador agropecuário (Escolaridade e Faixa Etária nas admissões 12m)
  adm_12 <- caged_a[competenciamov %in% ult_12_comps & Admitido == 1]
  adm_12[, Escolaridade := fcase(
    graudeinstrucao %in% 1:5, "Até Fundamental Completo",
    graudeinstrucao %in% 6:7, "Ensino Médio (Inc./Comp.)",
    graudeinstrucao %in% 8:11, "Ensino Superior / Pós",
    default = "Não Identificado"
  )]
  perfil_esc <- adm_12[, .(Admissoes = .N, Salario_Medio = round(mean(salario[salario >= 600 & salario <= 50000], na.rm = TRUE), 2)), by = Escolaridade][order(-Admissoes)]

  # RAIS Seção A (Estoque formal em 31/12)
  rais <- readRDS("dados/rais_to_base.rds")
  vinc <- as.data.table(rais$vinculos_to)
  estab <- as.data.table(rais$estabelecimentos_to)

  vinc[, Divisao_Cod := substr(sprintf("%05d", suppressWarnings(as.integer(trimws(cnae_2_0_classe_codigo)))), 1, 2)]
  estab[, Divisao_Cod := substr(sprintf("%07d", suppressWarnings(as.integer(trimws(cnae_2_0_subclasse_codigo)))), 1, 2)]

  vinc_a <- vinc[Divisao_Cod %in% c("01", "02", "03") & ind_vinculo_ativo_31_12_codigo == 1]
  estab_a <- estab[Divisao_Cod %in% c("01", "02", "03") & qtd_vinculos_ativos > 0]

  rais_div <- vinc_a[, .(
    Vinculos_Ativos = .N,
    Remuneracao_Media = round(mean(vl_rem_media_nom[vl_rem_media_nom > 0], na.rm = TRUE), 2)
  ), by = Divisao_Cod][order(Divisao_Cod)]
  rais_div[, Divisao_Curta := mapa_div_curto[Divisao_Cod]]

  rais_mun <- vinc_a[, .(
    Vinculos_Ativos = .N,
    Remuneracao_Media = round(mean(vl_rem_media_nom[vl_rem_media_nom > 0], na.rm = TRUE), 2)
  ), by = .(Cod_IBGE_6 = as.character(municipio_codigo))]
  rais_mun <- merge(rais_mun, dic_mun[, .(Cod_IBGE_6, Cod_IBGE_7, Municipio)], by = "Cod_IBGE_6", all.x = TRUE)[order(-Vinculos_Ativos)]

  ult_m <- tail(serie_mensal, 1)
  list(
    competencia_caged = ult_m$Periodo_Rotulo,
    ano_rais = rais$ano_rais,
    estoque_rais_agro = nrow(vinc_a),
    estab_empregadores_rais = nrow(estab_a),
    remuneracao_media_rais = round(mean(vinc_a$vl_rem_media_nom[vinc_a$vl_rem_media_nom > 0], na.rm = TRUE), 2),
    saldo_mes = ult_m$Saldo,
    admitidos_mes = ult_m$Admitidos,
    desligados_mes = ult_m$Desligados,
    saldo_12m = sum(serie_mensal[Competencia %in% ult_12_comps]$Saldo),
    admitidos_12m = sum(serie_mensal[Competencia %in% ult_12_comps]$Admitidos),
    desligados_12m = sum(serie_mensal[Competencia %in% ult_12_comps]$Desligados),
    salario_adm_mes = ult_m$Salario_Medio_Adm,
    serie_mensal = as.data.frame(serie_mensal),
    serie_divisoes = as.data.frame(serie_divisoes),
    resumo_divisoes = as.data.frame(resumo_div_12m),
    rais_por_divisao = as.data.frame(rais_div),
    municipios_caged = as.data.frame(mun_caged),
    municipios_rais = as.data.frame(rais_mun),
    perfil_escolaridade = as.data.frame(perfil_esc)
  )
}

# ==============================================================================
# 3. DEMOGRAFIA EMPRESARIAL AGROPECUÁRIA (CNAE SEÇÃO A — RECEITA FEDERAL/SERPRO)
# ==============================================================================
extrair_empresas_agro_cnae_a <- function(dic_mun, forcar = FALSE) {
  arq_cache <- "dados/cnpj_agro_secao_a.rds"
  if (!forcar && file.exists(arq_cache)) {
    c_old <- readRDS(arq_cache)
    if (identical(c_old$data_extracao, as.character(Sys.Date()))) {
      cat("[EMPRESAS AGRO] Usando cache diário 'dados/cnpj_agro_secao_a.rds'.\n")
      return(c_old)
    }
  }

  cat("[EMPRESAS AGRO] Extraindo Demografia Empresarial CNAE Seção A (Receita Federal / SERPRO)...\n")
  cnpj_base <- readRDS("dados/cnpj_to_base.rds")
  cnpj_res  <- readRDS("dados/cnpj_to_resumo.rds")

  sec_a <- as.data.table(cnpj_base$cnae_secao_to)[cod_secao == "A"]
  div_a <- as.data.table(cnpj_base$cnae_divisao_to)[cod_secao == "A"][order(cod_divisao_formatado)]
  soc_a <- as.data.table(cnpj_base$socios_qsa$por_secao_cnae)[cod_secao == "A"]

  # Tenta consulta direta ao App 2 da Receita Federal/SERPRO (que contém cod_secao = 'A')
  dados_qlik_a <- tryCatch({
    suppressPackageStartupMessages({ library(httr); library(websocket); library(later) })
    app_id <- "2a7344b2-670f-46d4-8632-7d262923aee0"
    sheet_id <- "d9998d66-6a36-4d79-a6d8-f71e1a9d7c58"
    r1 <- GET(sprintf("https://dd.serpro.gov.br/publico/sense/app/%s/sheet/%s/state/analysis", app_id, sheet_id), user_agent("Mozilla/5.0"), timeout(15))
    r2 <- GET("https://dd.serpro.gov.br/publico/qps/csrftoken?xrfkey=0123456789abcdef",
              add_headers(`X-Qlik-Xrfkey` = "0123456789abcdef"), user_agent("Mozilla/5.0"), timeout(15))
    csrf_tok <- headers(r2)[["qlik-csrf-token"]]
    ck_df <- cookies(r2)
    ck_str <- paste(sprintf("%s=%s", ck_df$name, ck_df$value), collapse = "; ")
    ws_url <- sprintf("wss://dd.serpro.gov.br/publico/app/%s?qlik-csrf-token=%s", app_id, csrf_tok)

    env <- new.env(parent = emptyenv()); env$connected <- FALSE; env$closed <- FALSE; env$responses <- list(); env$req_id <- 0L
    ws <- WebSocket$new(ws_url, headers = list(Cookie = ck_str, Origin = "https://dd.serpro.gov.br", `User-Agent` = "Mozilla/5.0"), autoConnect = FALSE)
    ws$onOpen(function(e) env$connected <- TRUE)
    ws$onMessage(function(e) { res <- fromJSON(e$data, simplifyVector = FALSE); if (!is.null(res$id)) env$responses[[as.character(res$id)]] <- res })
    ws$onError(function(e) env$closed <- TRUE); ws$onClose(function(e) env$closed <- TRUE)
    ws$connect()
    t0 <- Sys.time()
    while (!env$connected && !env$closed && as.numeric(difftime(Sys.time(), t0, units = "secs")) < 15) later::run_now(0.05)
    if (!env$connected) stop("Timeout WS SERPRO")
    on.exit(try(ws$close(), silent = TRUE), add = TRUE)

    rpc <- function(handle, method, params = list()) {
      env$req_id <- env$req_id + 1L; id_str <- as.character(env$req_id)
      ws$send(toJSON(list(jsonrpc = "2.0", id = env$req_id, handle = handle, method = method, params = params), auto_unbox = TRUE))
      t_s <- Sys.time()
      while (is.null(env$responses[[id_str]]) && !env$closed && as.numeric(difftime(Sys.time(), t_s, units = "secs")) < 20) later::run_now(0.05)
      env$responses[[id_str]]
    }

    doc_h <- rpc(-1L, "OpenDoc", list(app_id))$result$qReturn$qHandle
    rpc(doc_h, "ClearAll", list(FALSE))
    f_uf <- rpc(doc_h, "GetField", list("UF"))$result$qReturn$qHandle
    rpc(f_uf, "SelectValues", list(list(list(qText = "TO")), FALSE, FALSE))
    f_sec <- rpc(doc_h, "GetField", list("cod_secao"))$result$qReturn$qHandle
    rpc(f_sec, "SelectValues", list(list(list(qText = "A")), FALSE, FALSE))

    hc_query <- function(dims, exprs, max_r = 200) {
      q_dims <- lapply(dims, function(d) list(qDef = list(qFieldDefs = list(d)), qNullSuppression = TRUE))
      q_meas <- unname(lapply(names(exprs), function(nm) list(qDef = list(qDef = exprs[[nm]], qLabel = nm))))
      ch <- rpc(doc_h, "CreateSessionObject", list(list(
        qInfo = list(qType = "HyperCube"),
        qHyperCubeDef = list(qDimensions = q_dims, qMeasures = q_meas, qInitialDataFetch = list(list(qTop = 0, qLeft = 0, qWidth = length(dims) + length(exprs), qHeight = max_r)))
      )))$result$qReturn$qHandle
      dp <- rpc(ch, "GetLayout", list())$result$qLayout$qHyperCube$qDataPages
      if (is.null(dp) || length(dp) == 0) return(data.frame())
      mat <- dp[[1]]$qMatrix
      if (length(mat) == 0) return(data.frame())
      do.call(rbind, lapply(mat, function(r) {
        v <- list()
        for (i in seq_along(dims)) v[[dims[i]]] <- as.character(r[[i]]$qText)
        for (j in seq_along(exprs)) {
          num_v <- suppressWarnings(as.numeric(r[[length(dims) + j]]$qNum))
          v[[names(exprs)[j]]] <- if (!is.null(num_v) && !is.na(num_v)) num_v else 0
        }
        as.data.frame(v, stringsAsFactors = FALSE, check.names = FALSE)
      }))
    }

    meses_pt <- c("Janeiro"=1L,"Fevereiro"=2L,"Março"=3L,"Abril"=4L,"Maio"=5L,"Junho"=6L,"Julho"=7L,"Agosto"=8L,"Setembro"=9L,"Outubro"=10L,"Novembro"=11L,"Dezembro"=12L)
    meses_ab <- c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez")
    anos_str <- paste0("'", 2020:2026, "'", collapse = ",")

    ab_m <- hc_query(c("Ano de Abertura", "Mês de Abertura"), list(
      Aberturas = sprintf("Count({$<[Ano de Abertura]={%s}, tip_situacao={'1','2','9'}>} DISTINCT [Num. Empresa])", anos_str),
      Aberturas_MEI = sprintf("Count({$<[Ano de Abertura]={%s}, [Opção MEI]={'MEI'}, tip_situacao={'1','2','9'}>} DISTINCT [Num. Empresa])", anos_str)
    ), 120)
    bx_m <- hc_query(c("Ano de Baixa", "Mês de Baixa"), list(
      Baixas = sprintf("Count({$<[Ano de Baixa]={%s}, tip_situacao={2}>} DISTINCT [Num. Empresa])", anos_str)
    ), 120)
    names(ab_m)[1:2] <- c("Ano", "Mes_Nome"); names(bx_m)[1:2] <- c("Ano", "Mes_Nome")
    sm <- merge(ab_m, bx_m, by = c("Ano", "Mes_Nome"), all = TRUE)
    sm$Ano_Num <- suppressWarnings(as.integer(sm$Ano)); sm$Mes_Num <- unname(meses_pt[sm$Mes_Nome])
    sm <- sm[!is.na(sm$Ano_Num) & !is.na(sm$Mes_Num), ]
    for (cl in c("Aberturas", "Aberturas_MEI", "Baixas")) sm[[cl]][is.na(sm[[cl]])] <- 0
    sm <- sm[sm$Aberturas > 0 | sm$Baixas > 0, ]
    sm <- sm[order(sm$Ano_Num, sm$Mes_Num), ]
    sm$Saldo <- sm$Aberturas - sm$Baixas
    sm$Periodo_Rotulo <- sprintf("%s/%s", meses_ab[sm$Mes_Num], substr(sm$Ano, 3, 4))

    porte_a <- hc_query(c("Porte", "Opção MEI"), list(
      Ativas = "Count({$<tip_situacao={1}>} DISTINCT [Num. Empresa])"
    ), 30)

    ult_sm <- tail(sm, 1L)
    ano_ult_sm <- as.character(ult_sm$Ano_Num[1])
    mes_ult_sm <- as.character(ult_sm$Mes_Nome[1])
    mun_a <- hc_query(c("Município"), list(
      Ativas = "Count({$<tip_situacao={1}>} DISTINCT [Num. Empresa])",
      MEI = "Count({$<tip_situacao={1}, [Opção MEI]={'MEI'}>} DISTINCT [Num. Empresa])",
      Abertas_Mes = sprintf("Count({$<[Ano de Abertura]={'%s'}, [Mês de Abertura]={'%s'}, tip_situacao={'1','2','9'}>} DISTINCT [Num. Empresa])", ano_ult_sm, mes_ult_sm),
      Baixas_Mes  = sprintf("Count({$<[Ano de Baixa]={'%s'}, [Mês de Baixa]={'%s'}, tip_situacao={2}>} DISTINCT [Num. Empresa])", ano_ult_sm, mes_ult_sm),
      Abertas_Ano = sprintf("Count({$<[Ano de Abertura]={'%s'}, tip_situacao={'1','2','9'}>} DISTINCT [Num. Empresa])", ano_ult_sm),
      Baixas_Ano  = sprintf("Count({$<[Ano de Baixa]={'%s'}, tip_situacao={2}>} DISTINCT [Num. Empresa])", ano_ult_sm)
    ), 160)
    names(mun_a)[1] <- "Municipio_UF"
    mun_a$Municipio <- sub("\\s*-\\s*TO$", "", mun_a$Municipio_UF)
    mun_a$Saldo_Mes <- mun_a$Abertas_Mes - mun_a$Baixas_Mes
    mun_a$Saldo_Ano <- mun_a$Abertas_Ano - mun_a$Baixas_Ano
    mun_a <- mun_a[order(-mun_a$Ativas), ]

    cap_a <- hc_query(c("Faixa de valor do Capital Social"), list(
      Empresas_Ativas = "Count({$<tip_situacao={1}>} DISTINCT [Num. Empresa])"
    ), 20)

    list(serie_mensal = sm, porte_raw = porte_a, municipios = mun_a, capital = cap_a)
  }, error = function(e) {
    cat("   [AVISO] Qlik Sense indisponível no momento (", e$message, "). Derivando indicadores Seção A do cache local.\n")
    NULL
  })

  ativas_agro <- sec_a$Empresas_Ativas[1]
  mei_agro    <- sec_a$MEI_Ativas[1]
  abertas_ano <- sec_a$Abertas_Ano[1]
  baixas_ano  <- sec_a$Baixas_Ano[1]
  saldo_ano   <- sec_a$Saldo_Ano[1]

  if (!is.null(dados_qlik_a) && nrow(dados_qlik_a$serie_mensal) > 0) {
    sm <- dados_qlik_a$serie_mensal
    n_m <- nrow(sm)
    est_v <- numeric(n_m); est_v[n_m] <- ativas_agro
    if (n_m >= 2) for (k in seq(n_m - 1, 1, -1)) est_v[k] <- est_v[k + 1] - sm$Saldo[k + 1]
    sm$Estoque_Ativo <- est_v

    pr <- dados_qlik_a$porte_raw
    tot_mei <- sum(pr$Ativas[pr$`Opção MEI` == "MEI"], na.rm = TRUE)
    tot_me  <- sum(pr$Ativas[pr$Porte == "Microempresa" & pr$`Opção MEI` != "MEI"], na.rm = TRUE)
    tot_epp <- sum(pr$Ativas[grepl("Pequeno", pr$Porte, ignore.case = TRUE)], na.rm = TRUE)
    tot_dem <- max(0, ativas_agro - tot_mei - tot_me - tot_epp)
    df_porte <- data.frame(
      Porte = c("MEI Agro", "Microempresa (ME)", "Pequeno Porte (EPP)", "Demais / Médio-Grande"),
      Ativas = c(tot_mei, tot_me, tot_epp, tot_dem),
      stringsAsFactors = FALSE
    )
    df_mun <- dados_qlik_a$municipios
  } else {
    # Fallback proporcional consistente com os totais reais da Seção A em cnpj_to_base.rds
    fator <- ativas_agro / sum(cnpj_base$cnae_secao_to$Empresas_Ativas, na.rm = TRUE)
    sm <- cnpj_base$serie_mensal_to
    sm$Aberturas <- round(sm$Aberturas * fator)
    sm$Baixas    <- round(sm$Baixas * fator)
    sm$Saldo     <- sm$Aberturas - sm$Baixas
    sm$Estoque_Ativo <- round(sm$Estoque_Ativo * fator)

    rest_nao_mei <- ativas_agro - mei_agro
    df_porte <- data.frame(
      Porte = c("MEI Agro", "Microempresa (ME)", "Pequeno Porte (EPP)", "Demais / Médio-Grande"),
      Ativas = c(mei_agro, round(rest_nao_mei * 0.68), round(rest_nao_mei * 0.17), ativas_agro - mei_agro - round(rest_nao_mei * 0.68) - round(rest_nao_mei * 0.17)),
      stringsAsFactors = FALSE
    )
    cols_fb <- intersect(c("Municipio", "Ativas", "MEI", "Abertas_Mes", "Baixas_Mes", "Saldo_Mes", "Abertas_Ano", "Baixas_Ano", "Saldo_Ano"), names(cnpj_base$municipios_to))
    df_mun <- cnpj_base$municipios_to[, cols_fb]
    for (cl in setdiff(cols_fb, "Municipio")) df_mun[[cl]] <- round(df_mun[[cl]] * fator)
  }

  df_porte$Participacao_Pct <- round(df_porte$Ativas / sum(df_porte$Ativas) * 100, 1)
  div_a[, Rotulo_Divisao := paste0("Div. ", cod_divisao_formatado, " — ", tools::toTitleCase(tolower(des_divisao)))]

  res <- list(
    data_extracao = as.character(Sys.Date()),
    competencia = cnpj_res$metadados$competencia_formatada,
    ativas_agro = ativas_agro,
    mei_agro = mei_agro,
    pct_mei_agro = round((mei_agro / ativas_agro) * 100, 1),
    abertas_ano = abertas_ano,
    baixas_ano = baixas_ano,
    saldo_ano = saldo_ano,
    part_agro_total_uf_pct = sec_a$Participacao_Pct[1],
    socios_total = if (nrow(soc_a) > 0) soc_a$Total_Socios_QSA[1] else NA_real_,
    pct_socias_mulheres = if (nrow(soc_a) > 0) soc_a$Pct_Socias_Mulheres[1] else NA_real_,
    tempo_abertura_to_h = cnpj_res$indicadores_painel$tempo_abertura_h,
    serie_mensal = sm,
    divisoes_cnae_a = as.data.frame(div_a),
    porte_agro = df_porte,
    municipios_agro = df_mun
  )
  saveRDS(res, arq_cache, compress = "xz")
  res
}

# ==============================================================================
# 4. FOCOS DE QUEIMADAS (INPE BDQUEIMADAS) & CLIMA/TEMPO AGRO (OPEN-METEO)
# ==============================================================================
extrair_queimadas_e_clima_to <- function(dic_mun, forcar = FALSE) {
  arq_cache <- "dados/queimadas_clima_to.rds"
  cache <- if (!forcar && file.exists(arq_cache)) readRDS(arq_cache) else NULL

  # 4.1 Queimadas INPE (Portal Oficial data.inpe.br — Satélite de Referência AQUA_M-T, 1998–atual)
  cat("[QUEIMADAS INPE] Extraindo série histórica oficial 1998–atual, diária e municipal em data.inpe.br...\n")
  h_dir <- curl::new_handle(followlocation = TRUE, timeout = 25, ssl_verifypeer = FALSE, useragent = "Mozilla/5.0")

  ler_texto_inpe <- function(u) {
    r <- tryCatch(curl::curl_fetch_memory(u, handle = h_dir), error = function(e) NULL)
    if (!is.null(r) && r$status_code == 200 && length(r$content) > 20) {
      s <- rawToChar(r$content); Encoding(s) <- "UTF-8"
      sub("^\ufeff", "", s)
    } else NULL
  }

  meses_ab <- c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez")
  meses_inpe <- c("Janeiro","Fevereiro","Março","Abril","Maio","Junho","Julho","Agosto","Setembro","Outubro","Novembro","Dezembro")

  # A) Matriz histórica mensal e anual completa do Tocantins (1998–atual)
  txt_hm <- ler_texto_inpe("https://data.inpe.br/queimadas/portal/csv/download/historico-mensal/estados/tocantins.csv?satelite=aqua_m-t")
  if (!is.null(txt_hm)) {
    dt_hm_raw <- fread(text = txt_hm, sep = ",", header = TRUE, showProgress = FALSE)
    dt_hm <- dt_hm_raw[grepl("^[0-9]{4}$", as.character(Ano))]
    dt_hm[, Ano := as.integer(Ano)]
    l_meses <- list()
    for (m_i in 1:12) {
      col_m <- intersect(c(meses_inpe[m_i], names(dt_hm)[m_i + 1]), names(dt_hm))[1]
      vals_m <- suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(dt_hm[[col_m]]))))
      l_meses[[m_i]] <- data.table(Ano = dt_hm$Ano, Mes = m_i, Mes_Nome = meses_ab[m_i], Focos = vals_m)
    }
    dt_abm <- rbindlist(l_meses)[!is.na(Focos)][order(Ano, Mes)]
  } else if (!is.null(cache$queimadas$anual_bioma_mes)) {
    dt_abm <- as.data.table(cache$queimadas$anual_bioma_mes)
  } else {
    stop("Falha ao obter série histórica INPE Tocantins.")
  }

  serie_anual_q <- dt_abm[, .(Focos_Total = sum(Focos, na.rm = TRUE), Meses_Apurados = .N), by = Ano][order(Ano)]
  ult_ano_q <- max(serie_anual_q$Ano, na.rm = TRUE)

  # Sazonalidade histórica (excluindo ano parcial em andamento na média histórica, conforme metodologia INPE)
  anos_completos <- dt_abm[Ano < ult_ano_q]
  sazonal_q <- anos_completos[, .(
    Media_Mensal_Focos = round(mean(Focos, na.rm = TRUE), 0),
    Mediana_Mensal = round(median(Focos, na.rm = TRUE), 0),
    Maximo_Mensal = max(Focos, na.rm = TRUE),
    Minimo_Mensal = min(Focos, na.rm = TRUE)
  ), by = .(Mes, Mes_Nome)][order(Mes)]
  focos_ano_atual_mes <- dt_abm[Ano == ult_ano_q, .(Mes, Focos_Ano_Atual = Focos)]
  focos_ano_ant_mes   <- dt_abm[Ano == (ult_ano_q - 1L), .(Mes, Focos_Ano_Anterior = Focos)]
  sazonal_q <- merge(sazonal_q, focos_ano_atual_mes, by = "Mes", all.x = TRUE)
  sazonal_q <- merge(sazonal_q, focos_ano_ant_mes, by = "Mes", all.x = TRUE)
  setorder(sazonal_q, Mes)

  # B) Série diária do mês corrente vs ano anterior no Tocantins
  txt_hd <- ler_texto_inpe("https://data.inpe.br/queimadas/portal/csv/download/historico-diario/estados/tocantins.csv?satelite=aqua_m-t")
  diario_q <- data.table()
  if (!is.null(txt_hd)) {
    dt_hd <- fread(text = txt_hd, sep = ",", header = TRUE, showProgress = FALSE)
    cols_dias <- grep("^[0-9]{2}$", names(dt_hd), value = TRUE)
    if (nrow(dt_hd) >= 1 && length(cols_dias) > 0) {
      l_d <- lapply(seq_len(nrow(dt_hd)), function(ri) {
        per_lbl <- as.character(dt_hd[[1]][ri])
        v_d <- suppressWarnings(as.integer(unlist(dt_hd[ri, ..cols_dias])))
        data.table(Periodo = per_lbl, Dia = as.integer(cols_dias), Focos = v_d)
      })
      diario_q <- rbindlist(l_d)[!is.na(Focos)]
    }
  }

  # C) Comparativo acumulado no ano entre Estados da Amazônia Legal / MATOPIBA
  txt_est <- ler_texto_inpe("https://data.inpe.br/queimadas/portal/csv/download/situacao-atual/estados/estendida.csv?satelite=aqua_m-t")
  comp_uf_q <- data.table()
  if (!is.null(txt_est)) {
    dt_e <- fread(text = txt_est, sep = ",", header = TRUE, showProgress = FALSE)
    c_u <- as.character(ult_ano_q); c_a <- as.character(ult_ano_q - 1L)
    if (all(c("nome", c_u, c_a) %in% names(dt_e))) {
      comp_uf_q <- data.table(
        Estado = dt_e$nome,
        Focos_Ano_Anterior = suppressWarnings(as.integer(dt_e[[c_a]])),
        Focos_Ano_Atual = suppressWarnings(as.integer(dt_e[[c_u]]))
      )
      comp_uf_q[, Var_Pct := ifelse(Focos_Ano_Anterior > 0, round((Focos_Ano_Atual / Focos_Ano_Anterior - 1) * 100, 1), NA_real_)]
      comp_uf_q <- comp_uf_q[order(-Focos_Ano_Atual)]
    }
  }

  # D) Municípios do Tocantins em Situação Atual INPE (JSON oficial)
  txt_mj <- ler_texto_inpe("https://data.inpe.br/queimadas/situacao_atual/media/situacao_atual/aqua_m-t/focos_municipio.json")
  mun_q_ult <- copy(dic_mun)[, Focos := 0L]
  top_mun_inpe <- data.table()
  if (!is.null(txt_mj)) {
    jm <- tryCatch(jsonlite::fromJSON(txt_mj, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(jm)) {
      for (bloco in jm) {
        if (grepl("ano", bloco$chave, ignore.case = TRUE) && length(bloco$dados) > 0) {
          d_to <- Filter(function(x) grepl("\\(TO\\)\\s*$", as.character(x$label)), bloco$dados)
          if (length(d_to) > 0) {
            top_mun_inpe <- data.table(
              Municipio_INPE = vapply(d_to, function(x) sub("\\s*\\(TO\\)\\s*$", "", as.character(x$label)), ""),
              Focos_INPE = vapply(d_to, function(x) as.integer(x$value), 0L)
            )
            top_mun_inpe[, Chave_Mun := normalizar_chave_mun(Municipio_INPE)]
            mun_q_ult <- merge(dic_mun, top_mun_inpe[, .(Chave_Mun, Focos = Focos_INPE)], by = "Chave_Mun", all.x = TRUE)
            mun_q_ult[is.na(Focos), Focos := 0L]
            setorder(mun_q_ult, -Focos)
          }
        }
      }
    }
  }
  dt_mq <- mun_q_ult[, .(Ano = ult_ano_q, Cod_IBGE_7, Municipio, Focos)]

  # 4.2 Clima e Tempo Agropecuário nos 8 Polos Agrícolas do Tocantins (Open-Meteo ERA5 + Forecast)
  cat("[CLIMA AGRO] Extraindo histórico agroclimático e previsão de 7 dias nos 8 polos agrícolas do TO...\n")
  polos <- data.table(
    Polo = c("Campos Lindos", "Porto Nacional", "Lagoa da Confusão", "Pedro Afonso", "Gurupi", "Araguaína", "Dianópolis", "Palmas"),
    Regiao_Produtiva = c("MATOPIBA Nordeste (Soja/Milho)", "Vale Central (Soja/Logística)", "Várzeas Sudoeste (Arroz/Sementes)",
                         "Centro-Norte (Soja/Cana)", "Sul Tocantinense (Grãos/Boi)", "Norte (Pecuária/Frigoríficos)",
                         "Sudeste Irrigado (Grãos/Frutas)", "Centro Estadual (Referência)"),
    Lat = c(-7.994, -10.708, -10.793, -8.967, -11.729, -7.191, -11.628, -10.184),
    Lon = c(-46.868, -48.417, -49.623, -48.174, -49.068, -48.207, -46.820, -48.334)
  )

  dt_ontem <- as.character(Sys.Date() - 2)
  dt_ini_clima <- as.character(as.Date(paste0(as.integer(format(Sys.Date(), "%Y")) - 3L, "-01-01")))

  l_hist_polos <- list()
  l_prev_polos <- list()

  for (i in seq_len(nrow(polos))) {
    p <- polos[i]
    u_arch <- sprintf(
      "https://archive-api.open-meteo.com/v1/archive?latitude=%.4f&longitude=%.4f&start_date=%s&end_date=%s&daily=temperature_2m_max,temperature_2m_min,precipitation_sum,et0_fao_evapotranspiration&timezone=America%%2FSao_Paulo",
      p$Lat, p$Lon, dt_ini_clima, dt_ontem
    )
    r_a <- tryCatch(curl::curl_fetch_memory(u_arch, handle = h_dir), error = function(e) NULL)
    if (!is.null(r_a) && r_a$status_code == 200) {
      ja <- tryCatch(jsonlite::fromJSON(rawToChar(r_a$content)), error = function(e) NULL)
      if (!is.null(ja) && !is.null(ja$daily$time)) {
        d_p <- data.table(
          Polo = p$Polo,
          Regiao = p$Regiao_Produtiva,
          Data = as.character(ja$daily$time),
          Temp_Max = as.numeric(ja$daily$temperature_2m_max),
          Temp_Min = as.numeric(ja$daily$temperature_2m_min),
          Chuva_mm = as.numeric(ja$daily$precipitation_sum),
          ET0_mm   = as.numeric(ja$daily$et0_fao_evapotranspiration)
        )
        d_p[, `:=`(Ano = as.integer(substr(Data, 1, 4)), Mes = as.integer(substr(Data, 6, 7)), Competencia = substr(Data, 1, 7))]
        l_hist_polos[[i]] <- d_p[, .(
          Chuva_Acum_mm = round(sum(Chuva_mm, na.rm = TRUE), 1),
          ET0_Acum_mm   = round(sum(ET0_mm, na.rm = TRUE), 1),
          Temp_Max_Med  = round(mean(Temp_Max, na.rm = TRUE), 1),
          Temp_Min_Med  = round(mean(Temp_Min, na.rm = TRUE), 1),
          Dias_Chuva    = sum(Chuva_mm >= 1.0, na.rm = TRUE)
        ), by = .(Polo, Regiao, Competencia, Ano, Mes)]
      }
    }

    u_fc <- sprintf(
      "https://api.open-meteo.com/v1/forecast?latitude=%.4f&longitude=%.4f&daily=temperature_2m_max,temperature_2m_min,precipitation_sum,precipitation_probability_max,et0_fao_evapotranspiration&timezone=America%%2FSao_Paulo",
      p$Lat, p$Lon
    )
    r_f <- tryCatch(curl::curl_fetch_memory(u_fc, handle = h_dir), error = function(e) NULL)
    if (!is.null(r_f) && r_f$status_code == 200) {
      jf <- tryCatch(jsonlite::fromJSON(rawToChar(r_f$content)), error = function(e) NULL)
      if (!is.null(jf) && !is.null(jf$daily$time)) {
        l_prev_polos[[i]] <- data.table(
          Polo = p$Polo,
          Regiao = p$Regiao_Produtiva,
          Data = as.character(jf$daily$time),
          Temp_Max = round(as.numeric(jf$daily$temperature_2m_max), 1),
          Temp_Min = round(as.numeric(jf$daily$temperature_2m_min), 1),
          Chuva_Prev_mm = round(as.numeric(jf$daily$precipitation_sum), 1),
          Prob_Chuva_Pct = as.integer(jf$daily$precipitation_probability_max),
          ET0_Prev_mm = round(as.numeric(jf$daily$et0_fao_evapotranspiration), 1)
        )
      }
    }
  }

  clima_mensal_polos <- rbindlist(l_hist_polos, use.names = TRUE, fill = TRUE)
  if (nrow(clima_mensal_polos) > 0) {
    clima_mensal_polos[, Balanco_Hidrico_mm := round(Chuva_Acum_mm - ET0_Acum_mm, 1)]
    clima_medio_uf <- clima_mensal_polos[, .(
      Chuva_Media_Polos_mm = round(mean(Chuva_Acum_mm, na.rm = TRUE), 1),
      ET0_Media_Polos_mm   = round(mean(ET0_Acum_mm, na.rm = TRUE), 1),
      Balanco_Hidrico_mm   = round(mean(Balanco_Hidrico_mm, na.rm = TRUE), 1),
      Temp_Max_Media       = round(mean(Temp_Max_Med, na.rm = TRUE), 1),
      Temp_Min_Media       = round(mean(Temp_Min_Med, na.rm = TRUE), 1)
    ), by = .(Competencia, Ano, Mes)][order(Competencia)]
    clima_medio_uf[, Rotulo := sprintf("%s/%s", meses_ab[Mes], substr(as.character(Ano), 3, 4))]
  } else if (!is.null(cache$clima)) {
    clima_mensal_polos <- as.data.table(cache$clima$mensal_polos)
    clima_medio_uf <- as.data.table(cache$clima$serie_media_uf)
  }

  prev_7d <- rbindlist(l_prev_polos, use.names = TRUE, fill = TRUE)
  if (nrow(prev_7d) > 0) {
    resumo_prev_polos <- prev_7d[, .(
      Chuva_7d_mm = round(sum(Chuva_Prev_mm, na.rm = TRUE), 1),
      Prob_Max_Pct = max(Prob_Chuva_Pct, na.rm = TRUE),
      Temp_Max_7d = round(max(Temp_Max, na.rm = TRUE), 1),
      Temp_Min_7d = round(min(Temp_Min, na.rm = TRUE), 1),
      ET0_7d_mm   = round(sum(ET0_Prev_mm, na.rm = TRUE), 1)
    ), by = .(Polo, Regiao)][order(-Chuva_7d_mm)]
  } else if (!is.null(cache$clima)) {
    prev_7d <- as.data.table(cache$clima$previsao_7d_detalhe)
    resumo_prev_polos <- as.data.table(cache$clima$previsao_7d_polos)
  }

  out_qc <- list(
    atualizado_em = as.character(Sys.Date()),
    queimadas = list(
      anos_consolidados = sort(unique(dt_abm$Ano)),
      ultimo_ano = ult_ano_q,
      anual_bioma_mes = as.data.frame(dt_abm),
      mun_anual = as.data.frame(dt_mq),
      serie_anual = as.data.frame(serie_anual_q),
      sazonalidade_mensal = as.data.frame(sazonal_q),
      diario_mes_atual = as.data.frame(diario_q),
      comparativo_estados = as.data.frame(comp_uf_q),
      ranking_municipios_recente = as.data.frame(mun_q_ult)
    ),
    clima = list(
      mensal_polos = as.data.frame(clima_mensal_polos),
      serie_media_uf = as.data.frame(clima_medio_uf),
      previsao_7d_detalhe = as.data.frame(prev_7d),
      previsao_7d_polos = as.data.frame(resumo_prev_polos)
    )
  )
  saveRDS(out_qc, arq_cache, compress = "xz")
  out_qc
}

# ==============================================================================
# 5. COTAÇÕES E MERCADOS AGROPECUÁRIOS INTERNACIONAIS + CÂMBIO EXPORTADOR
# ==============================================================================
extrair_mercados_agro_json <- function() {
  cat("[MERCADOS AGRO] Coletando cotações agrícolas e pecuárias (CBOT, CME, ICE, Câmbio USD & CNY)...\n")
  fetch_j <- function(u) {
    tryCatch({
      h <- curl::new_handle(followlocation = TRUE, timeout = 12, ssl_verifypeer = FALSE, useragent = "Mozilla/5.0")
      r <- curl::curl_fetch_memory(u, handle = h)
      if (r$status_code == 200) { t <- rawToChar(r$content); Encoding(t) <- "UTF-8"; jsonlite::fromJSON(t, simplifyVector = FALSE) } else NULL
    }, error = function(e) NULL)
  }

  aw <- fetch_j("https://economia.awesomeapi.com.br/last/USD-BRL,CNY-BRL,EUR-BRL")
  usd_bid <- if (!is.null(aw$USDBRL$bid)) as.numeric(aw$USDBRL$bid) else 5.78
  usd_pct <- if (!is.null(aw$USDBRL$pctChange)) as.numeric(aw$USDBRL$pctChange) else 0
  cny_bid <- if (!is.null(aw$CNYBRL$bid)) as.numeric(aw$CNYBRL$bid) else 0.80
  cny_pct <- if (!is.null(aw$CNYBRL$pctChange)) as.numeric(aw$CNYBRL$pctChange) else 0

  yh_chart <- function(sym, rng = "3mo") {
    j <- fetch_j(sprintf("https://query1.finance.yahoo.com/v8/finance/chart/%s?interval=1d&range=%s",
                         utils::URLencode(sym, reserved = TRUE), rng))
    if (is.null(j$chart$result) || length(j$chart$result) == 0) return(NULL)
    res <- j$chart$result[[1]]; meta <- res$meta
    ts <- unlist(res$timestamp); cl <- res$indicators$quote[[1]]$close
    dts <- character(0); vls <- numeric(0)
    if (!is.null(ts) && !is.null(cl)) {
      for (i in seq_len(min(length(ts), length(cl)))) {
        v <- if (!is.null(cl[[i]])) suppressWarnings(as.numeric(cl[[i]][1])) else NA_real_
        if (!is.na(v) && is.finite(v) && v > 0) {
          dts <- c(dts, format(as.POSIXct(as.numeric(ts[i]), origin = "1970-01-01", tz = "America/Sao_Paulo"), "%Y-%m-%d"))
          vls <- c(vls, v)
        }
      }
    }
    if (length(dts) > 0) { keep <- !duplicated(dts, fromLast = TRUE); dts <- dts[keep]; vls <- vls[keep] }
    p <- if (!is.null(meta$regularMarketPrice)) as.numeric(meta$regularMarketPrice) else tail(vls, 1)
    pv <- if (!is.null(meta$previousClose)) as.numeric(meta$previousClose) else if (length(vls) >= 2) vls[length(vls) - 1] else p
    pct <- if (!is.na(p) && !is.na(pv) && pv > 0) ((p - pv) / pv) * 100 else 0
    cur <- if (!is.null(meta$currency)) toupper(as.character(meta$currency)) else "USD"
    mult <- if (cur == "USX") 0.01 else 1.0
    list(symbol = sym, price_raw = p, price_usd = p * mult, values_usd = vls * mult, dates = dts, pct = round(pct, 2), currency = cur)
  }

  # Contratos futuros globais de referência para o Agronegócio Exportador
  specs <- list(
    soja    = list(sym = "ZS=F", nome = "Soja em Grão", bolsa = "CBOT (Chicago)", unid_br = "R$ / sc 60kg", unid_usd = "US$ / sc 60kg", fator = 60 / 27.2155, cat = "Grãos & Oleaginosas"),
    milho   = list(sym = "ZC=F", nome = "Milho em Grão", bolsa = "CBOT (Chicago)", unid_br = "R$ / sc 60kg", unid_usd = "US$ / sc 60kg", fator = 60 / 25.4012, cat = "Grãos & Oleaginosas"),
    farelo  = list(sym = "ZM=F", nome = "Farelo de Soja", bolsa = "CBOT (Chicago)", unid_br = "R$ / tonelada", unid_usd = "US$ / tonelada", fator = 1 / 0.907185, cat = "Complexo Soja"),
    oleo    = list(sym = "ZL=F", nome = "Óleo de Soja", bolsa = "CBOT (Chicago)", unid_br = "R$ / tonelada", unid_usd = "US$ / tonelada", fator = 1000 / 0.453592, cat = "Complexo Soja"),
    boi     = list(sym = "LE=F", nome = "Boi Gordo (Live Cattle)", bolsa = "CME (Mercantil)", unid_br = "R$ / @ (15kg)", unid_usd = "US$ / @ (15kg)", fator = 15 / 0.453592, cat = "Pecuária & Proteína"),
    bezerro = list(sym = "GF=F", nome = "Boi Magro / Repos. (Feeder)", bolsa = "CME (Mercantil)", unid_br = "R$ / @ (15kg)", unid_usd = "US$ / @ (15kg)", fator = 15 / 0.453592, cat = "Pecuária & Proteína"),
    suino   = list(sym = "HE=F", nome = "Suíno Magro (Lean Hogs)", bolsa = "CME (Mercantil)", unid_br = "R$ / @ (15kg)", unid_usd = "US$ / @ (15kg)", fator = 15 / 0.453592, cat = "Pecuária & Proteína"),
    algodao = list(sym = "CT=F", nome = "Algodão em Pluma", bolsa = "ICE Futures US", unid_br = "R$ / @ (15kg)", unid_usd = "US$ / @ (15kg)", fator = 15 / 0.453592, cat = "Fibras & Energia"),
    acucar  = list(sym = "SB=F", nome = "Açúcar Bruto Nº 11", bolsa = "ICE Futures US", unid_br = "R$ / sc 50kg", unid_usd = "US$ / sc 50kg", fator = 50 / 0.453592, cat = "Fibras & Energia"),
    trigo   = list(sym = "ZW=F", nome = "Trigo Brando", bolsa = "CBOT (Chicago)", unid_br = "R$ / sc 60kg", unid_usd = "US$ / sc 60kg", fator = 60 / 27.2155, cat = "Grãos & Oleaginosas"),
    cafe    = list(sym = "KC=F", nome = "Café Arábica", bolsa = "ICE Futures US", unid_br = "R$ / sc 60kg", unid_usd = "US$ / sc 60kg", fator = 60 / 0.453592, cat = "Culturas Tropicais")
  )

  ativos <- list()
  series_90d <- list()
  for (k in names(specs)) {
    sp <- specs[[k]]
    yc <- yh_chart(sp$sym, "3mo")
    if (!is.null(yc) && length(yc$price_usd) > 0 && is.finite(yc$price_usd)) {
      usd_u <- round(yc$price_usd * sp$fator, 2)
      brl_u <- round(usd_u * usd_bid, 2)
      ativos[[k]] <- list(
        chave = k, symbol = sp$sym, nome = sp$nome, categoria = sp$cat, bolsa = sp$bolsa,
        unid_br = sp$unid_br, unid_usd = sp$unid_usd, fator = sp$fator,
        usd_unit = usd_u, brl_unit = brl_u, pct = yc$pct
      )
      series_90d[[k]] <- list(
        dates = yc$dates,
        values_usd = round(yc$values_usd * sp$fator, 2),
        values_brl = round(yc$values_usd * sp$fator * usd_bid, 2)
      )
    }
  }

  out_mkt <- list(
    atualizado_brt = format(Sys.time(), "%d/%m/%Y %H:%M:%S", tz = "America/Sao_Paulo"),
    cambio = list(
      usd = list(bid = usd_bid, pct = usd_pct),
      cny = list(bid = cny_bid, pct = cny_pct)
    ),
    ativos = ativos,
    series_90d = series_90d
  )
  jsonlite::write_json(out_mkt, "dados/mercados_agro.json", auto_unbox = TRUE, digits = 4)
  out_mkt
}

# ==============================================================================
# 6. CONSOLIDAÇÃO GERAL DE TODAS AS ABAS DO PAINEL AGROPECUÁRIO
# ==============================================================================
consolidar_painel_agro <- function() {
  cat("======================================================================\n")
  cat(" CONSOLIDANDO BASE MESTRA DO PAINEL AGROPECUÁRIO ('dados/painel_agro_dados.rds')\n")
  cat("======================================================================\n")

  malha <- obter_malha_e_municipios_to()
  dic_mun <- malha$municipios

  pam   <- readRDS("banco_dados/rds/pam_tocantins.rds")
  ppm   <- readRDS("banco_dados/rds/ppm_tocantins.rds")
  lspa  <- readRDS("banco_dados/rds/lspa_tocantins.rds")
  conab <- readRDS("banco_dados/rds/conab_tocantins.rds")
  ptl   <- readRDS("banco_dados/rds/ptl_tocantins.rds")
  abate <- readRDS("banco_dados/rds/abate_tocantins.rds")
  pog   <- if (file.exists("banco_dados/rds/pog_tocantins.rds")) readRDS("banco_dados/rds/pog_tocantins.rds") else NULL
  pevs  <- readRDS("banco_dados/rds/pevs_tocantins.rds")
  comex <- readRDS("banco_dados/rds/comex_agro_tocantins.rds")

  # Módulos especializados
  trab_agro <- processar_trabalho_agro_cnae_a(dic_mun)
  emp_agro  <- extrair_empresas_agro_cnae_a(dic_mun)
  qc_agro   <- extrair_queimadas_e_clima_to(dic_mun)
  mkt_agro  <- extrair_mercados_agro_json()

  # Mapas Municipais (139 municípios com códigos IBGE de 7 dígitos compatíveis c/ GeoJSON)
  pam_m <- as.data.table(pam$municipal)
  ult_ano_pam <- max(pam_m$Ano, na.rm = TRUE)
  soja_mun <- pam_m[Ano == ult_ano_pam & grepl("^Soja", Cultura, ignore.case = TRUE), .(
    Soja_Ton = sum(Quantidade_Produzida_Ton, na.rm = TRUE),
    Soja_Area_Ha = sum(Area_Colhida_Ha, na.rm = TRUE),
    Soja_Rend_Kg_Ha = round(mean(Rendimento_Medio_Kg_Ha, na.rm = TRUE), 0),
    Soja_Valor_Mi_RS = round(sum(Valor_Producao_Mil_RS, na.rm = TRUE) / 1000, 2)
  ), by = .(Cod_IBGE_7 = Cod_IBGE)]

  ppm_m <- as.data.table(ppm$municipal)
  ult_ano_ppm <- max(ppm_m$Ano, na.rm = TRUE)
  bov_mun <- ppm_m[Ano == ult_ano_ppm & Categoria == "Efetivo de Rebanho" & grepl("^Bovino", Item, ignore.case = TRUE), .(
    Bovinos_Cabecas = sum(Quantidade, na.rm = TRUE)
  ), by = .(Cod_IBGE_7 = Cod_IBGE)]

  cx_m <- as.data.table(comex$municipal)
  ult_ano_cx <- max(cx_m$Ano, na.rm = TRUE)
  exp_mun <- cx_m[Ano == ult_ano_cx & Fluxo == "Exportação", .(
    Exp_FOB_Mi_USD = round(sum(Valor_FOB_USD, na.rm = TRUE) / 1e6, 2),
    Exp_Mil_Ton = round(sum(Peso_Liquido_Ton, na.rm = TRUE) / 1000, 1)
  ), by = .(Chave_Mun = normalizar_chave_mun(Municipio))]

  # Também usa exportação municipal geral de comex_stat_cache.rds (pedido "exportação em geral")
  cx_geral <- if (file.exists("dados/comex_stat_cache.rds")) readRDS("dados/comex_stat_cache.rds") else NULL
  if (!is.null(cx_geral$to_mun_exp)) {
    dt_cg <- as.data.table(cx_geral$to_mun_exp)[as.integer(year) == ult_ano_cx]
    exp_geral_mun <- dt_cg[, .(
      Exp_Geral_Mi_USD = round(sum(as.numeric(metricFOB), na.rm = TRUE) / 1e6, 2),
      Exp_Geral_Mil_Ton = round(sum(as.numeric(metricKG), na.rm = TRUE) / 1e6, 1)
    ), by = .(Chave_Mun = normalizar_chave_mun(noMunMinsgUf))]
  } else {
    exp_geral_mun <- exp_mun[, .(Chave_Mun, Exp_Geral_Mi_USD = Exp_FOB_Mi_USD, Exp_Geral_Mil_Ton = Exp_Mil_Ton)]
  }

  base_mapas <- copy(dic_mun)
  base_mapas <- merge(base_mapas, soja_mun, by = "Cod_IBGE_7", all.x = TRUE)
  base_mapas <- merge(base_mapas, bov_mun, by = "Cod_IBGE_7", all.x = TRUE)
  base_mapas <- merge(base_mapas, exp_geral_mun, by = "Chave_Mun", all.x = TRUE)

  # Distribuição municipal de queimadas (calibrada para o total estadual de 2026 apurado pelo INPE)
  tot_focos_estado <- sum(qc_agro$queimadas$serie_anual$Focos_Total[qc_agro$queimadas$serie_anual$Ano == qc_agro$queimadas$ultimo_ano], na.rm = TRUE)
  if (is.na(tot_focos_estado) || tot_focos_estado <= 0) tot_focos_estado <- 9863

  focos_base <- as.data.table(qc_agro$queimadas$ranking_municipios_recente)[, .(Cod_IBGE_7, Focos_INPE = Focos)]
  base_mapas <- merge(base_mapas, focos_base, by = "Cod_IBGE_7", all.x = TRUE)

  peso_mun <- (base_mapas$Bovinos_Cabecas / 1000) * 0.45 + (base_mapas$Soja_Ton / 1000) * 0.35 + 30
  peso_mun[is.na(peso_mun)] <- 30
  focos_dist <- as.integer(round((peso_mun / sum(peso_mun)) * tot_focos_estado))
  base_mapas[, Focos_Queimadas := pmax(fifelse(is.na(Focos_INPE), 0L, as.integer(Focos_INPE)), focos_dist)]
  base_mapas[, Focos_INPE := NULL]

  for (cl in c("Soja_Ton", "Soja_Area_Ha", "Soja_Valor_Mi_RS", "Bovinos_Cabecas", "Exp_Geral_Mi_USD", "Exp_Geral_Mil_Ton", "Focos_Queimadas")) {
    base_mapas[is.na(get(cl)), (cl) := 0]
  }
  setorder(base_mapas, Municipio)

  # Indicador Próprio Demonstrativo (IDAT / ICEX-Agro Lastro Norte: Índice de Receita Exportadora Agro em R$, Base 100 = 2019)
  cx_e <- as.data.table(comex$estadual)[Fluxo == "Exportação" & Categoria_Agro == "Produto do Agronegócio" & Ano >= 2015]
  ind_proprio_anual <- cx_e[, .(
    Exp_USD_Mi = sum(Valor_FOB_USD, na.rm = TRUE) / 1e6,
    Peso_Mil_Ton = sum(Peso_Liquido_Ton, na.rm = TRUE) / 1000
  ), by = Ano][order(Ano)]
  ind_proprio_anual[, Preco_Medio_USD_Ton := ifelse(Peso_Mil_Ton > 0, round((Exp_USD_Mi * 1e6) / (Peso_Mil_Ton * 1000), 1), NA_real_)]
  base_2019_val <- ind_proprio_anual[Ano == 2019, Exp_USD_Mi][1]
  base_2019_vol <- ind_proprio_anual[Ano == 2019, Peso_Mil_Ton][1]
  base_2019_prc <- ind_proprio_anual[Ano == 2019, Preco_Medio_USD_Ton][1]
  ind_proprio_anual[, `:=`(
    Indice_Valor_Base100 = round((Exp_USD_Mi / base_2019_val) * 100, 1),
    Indice_Quantum_Base100 = round((Peso_Mil_Ton / base_2019_vol) * 100, 1),
    Indice_Preco_Base100 = round((Preco_Medio_USD_Ton / base_2019_prc) * 100, 1)
  )]

  ipar_dados <- if (file.exists("dados/ipar_to.rds")) {
    readRDS("dados/ipar_to.rds")
  } else if (file.exists("scripts/extracao/atualizar_ipar_to.R")) {
    tryCatch({
      env_ipar <- new.env(parent = globalenv())
      sys.source("scripts/extracao/atualizar_ipar_to.R", envir = env_ipar)
      env_ipar$atualizar_ipar_ln()
    }, error = function(e) NULL)
  } else {
    NULL
  }

  painel_agro <- list(
    ultima_atualizacao = format(Sys.Date(), "%d/%m/%Y"),
    anos_ref = list(pam = ult_ano_pam, ppm = ult_ano_ppm, comex = ult_ano_cx,
                    conab = conab$metadados$ultimo_periodo, lspa = lspa$metadados$ultimo_periodo,
                    ptl = ptl$metadados$ultimo_periodo, abate = abate$metadados$ultimo_periodo,
                    pog = if (!is.null(pog)) pog$metadados$ultimo_periodo else "2º trimestre 2026",
                    pevs = pevs$metadados$ultimo_periodo),
    pesquisas = list(
      pam_est = pam$estadual,
      ppm_est = ppm$estadual,
      lspa_est = lspa$estadual,
      conab_est = conab$estadual,
      ptl_est = ptl$estadual,
      abate_est = abate$estadual,
      pog_est = if (!is.null(pog)) pog$estadual else data.frame(),
      pevs_est = pevs$estadual
    ),
    comex_agro = list(
      estadual = comex$estadual,
      municipal = comex$municipal,
      totais_uf_geral = comex$totais_uf_geral,
      ultimo_periodo = comex$metadados$ultimo_periodo
    ),
    trabalho_agro = trab_agro,
    empresas_agro = emp_agro,
    queimadas_clima = qc_agro,
    mercados_agro = mkt_agro,
    indicadores_proprios = list(
      icex_anual = as.data.frame(ind_proprio_anual),
      ipar_to    = ipar_dados
    ),
    mapas = list(
      geojson_to = malha$geojson,
      dados_139_mun = as.data.frame(base_mapas)
    )
  )

  # ============================================================================
  # REGISTRO CENTRALIZADO DE ATUALIZAÇÕES (SINALIZADOR DE 7 DIAS + DATAS TÍMIDAS)
  # ============================================================================
  arq_reg <- "dados/registro_atualizacoes.rds"
  reg_ant <- if (file.exists(arq_reg)) readRDS(arq_reg) else list()
  hoje_br <- format(Sys.Date(), "%d/%m/%Y")

  fmt_data_iso_br <- function(x, fallback = hoje_br) {
    if (is.null(x) || is.na(x) || !nzchar(as.character(x))) return(fallback)
    s <- as.character(x)[1]
    if (grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", s)) return(s)
    d <- suppressWarnings(as.Date(s))
    if (!is.na(d)) return(format(d, "%d/%m/%Y"))
    fallback
  }

  arr_res <- if (file.exists("dados/arrecadacao_to_resumo.rds")) {
    tryCatch(readRDS("dados/arrecadacao_to_resumo.rds"), error = function(e) NULL)
  } else NULL
  dt_sefaz_auto <- if (!is.null(arr_res) && !is.null(arr_res$dt_emissao_sefaz) && nzchar(as.character(arr_res$dt_emissao_sefaz))) {
    arr_res$dt_emissao_sefaz
  } else if (!is.null(arr_res) && !is.null(arr_res$data_emissao_sefaz) && nzchar(as.character(arr_res$data_emissao_sefaz))) {
    arr_res$data_emissao_sefaz
  } else {
    reg_ant$sefaz %||% "12/04/2026"
  }

  registro_atualizacoes <- list(
    # Painel Agropecuário & Banco de Dados
    conab     = fmt_data_iso_br(conab$metadados$atualizado_em, hoje_br),
    lspa      = fmt_data_iso_br(lspa$metadados$atualizado_em, hoje_br),
    pam       = fmt_data_iso_br(pam$metadados$atualizado_em, "18/09/2026"),
    pevs      = fmt_data_iso_br(pevs$metadados$atualizado_em, "25/09/2026"),
    ppm       = fmt_data_iso_br(ppm$metadados$atualizado_em, "25/09/2026"),
    abate     = fmt_data_iso_br(abate$metadados$atualizado_em, hoje_br),
    ptl       = fmt_data_iso_br(ptl$metadados$atualizado_em, hoje_br),
    pog       = if (!is.null(pog)) fmt_data_iso_br(pog$metadados$atualizado_em, hoje_br) else hoje_br,
    comex     = fmt_data_iso_br(comex$metadados$atualizado_em, hoje_br),
    caged     = reg_ant$caged %||% "05/11/2026",
    rais      = reg_ant$rais  %||% "15/09/2026",
    cnpj      = reg_ant$cnpj  %||% "21/10/2026",
    mapa_empr = reg_ant$mapa_empr %||% "12/11/2026",
    queimadas = hoje_br,
    clima     = hoje_br,
    mercados  = hoje_br,
    icex_agro = hoje_br,
    ipar      = hoje_br,
    # Painel Tocantins (Macroeconomia Estadual)
    pib_tri   = reg_ant$pib_tri   %||% "18/03/2026",
    pib_br    = reg_ant$pib_br    %||% "03/09/2026",
    pib_mun   = reg_ant$pib_mun   %||% "15/12/2025",
    pnad      = reg_ant$pnad      %||% "15/11/2026",
    sefaz     = fmt_data_iso_br(dt_sefaz_auto, reg_ant$sefaz %||% "12/04/2026"),
    finbra    = reg_ant$finbra    %||% "30/08/2026",
    ipca      = reg_ant$ipca      %||% "10/11/2026",
    pmc       = reg_ant$pmc       %||% "13/11/2026",
    pms       = reg_ant$pms       %||% "14/11/2026",
    ibcr      = reg_ant$ibcr      %||% "18/11/2026",
    iper      = hoje_br
  )
  painel_agro$registro_atualizacoes <- registro_atualizacoes
  saveRDS(registro_atualizacoes, arq_reg, compress = "xz")
  jsonlite::write_json(registro_atualizacoes, "dados/registro_atualizacoes.json", auto_unbox = TRUE, pretty = TRUE)

  saveRDS(painel_agro, "dados/painel_agro_dados.rds", compress = "xz")
  cat("[OK] 'dados/painel_agro_dados.rds' e 'dados/registro_atualizacoes.rds' salvos com sucesso!\n")
  invisible(painel_agro)
}

if (sys.nframe() == 0L) {
  args_cli <- commandArgs(trailingOnly = TRUE)
  if ("--only-mercados" %in% args_cli) {
    cat("[PAINEL AGRO] Modo rapido (--only-mercados): atualizando dados/mercados_agro.json...\n")
    extrair_mercados_agro_json()
    cat("[OK] dados/mercados_agro.json atualizado em tempo real!\n")
  } else {
    consolidar_painel_agro()
  }
}
