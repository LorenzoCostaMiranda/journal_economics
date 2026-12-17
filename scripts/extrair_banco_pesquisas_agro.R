# ==============================================================================
# LASTRO NORTE — NÚCLEO DE INTELIGÊNCIA AGROPECUÁRIA
# Script: scripts/extrair_banco_pesquisas_agro.R
# Objetivo:
#   Extrair de forma INCREMENTAL (desde o 1º ano disponível para o Tocantins
#   até o período mais recente divulgado) todas as 8 pesquisas oficiais do
#   Banco de Dados Agropecuário do Lastro Norte, armazenando em .rds compactado ("xz")
#   em 'banco_dados/rds/<pesquisa>_tocantins.rds':
#     1. PAM        — Produção Agrícola Municipal (IBGE SIDRA 5457: UF + Mun, 1989+)
#     2. PPM        — Pesquisa da Pecuária Municipal (IBGE SIDRA 3939, 74, 94, 3940: UF + Mun, 1989+)
#     3. LSPA       — Levantamento Sistemático da Produção Agrícola (IBGE SIDRA 6588: UF mensal, 2006+)
#     4. CONAB      — Acompanhamento da Safra Brasileira de Grãos (CONAB Série Histórica: TO, 1988/89+)
#     5. PTL        — Pesquisa Trimestral do Leite (IBGE SIDRA 1086: UF trimestral, 1997+)
#     6. ABATE      — Pesquisa Trimestral do Abate de Animais (IBGE SIDRA 1092, 1093, 1094: UF trim., 1997+)
#     7. PEVS       — Produção da Extração Vegetal e da Silvicultura (IBGE SIDRA 289, 291, 5930: UF + Mun, 1989+)
#     8. Comex Stat — Estatísticas de Comércio Exterior do Agronegócio (MDIC: UF + Mun, 1997+)
#
#   REGRA INCREMENTAL ESTRITA:
#     Se o arquivo .rds já existir em disco, o script consulta apenas os metadados
#     de períodos remotos e baixa EXCLUSIVAMENTE os anos/trimestres/meses novos
#     ainda não presentes no acervo local, preservando toda a série histórica antiga.
# ==============================================================================

.libPaths(unique(c(
  Sys.getenv("R_LIBS_USER"),
  "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6",
  "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4",
  .libPaths()
)))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) { setwd(cand_dir); break }
}

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(curl)
})

dir.create("banco_dados/rds", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# Utilitários HTTP rápidos e resilientes (SIDRA JSON direto + IBGE Agregados)
# ------------------------------------------------------------------------------
http_get_utf8 <- function(url, timeout_sec = 45, retries = 3) {
  for (tent in seq_len(retries)) {
    res <- tryCatch({
      h <- curl::new_handle(
        followlocation = TRUE,
        timeout = timeout_sec,
        ssl_verifypeer = FALSE,
        useragent = "Mozilla/5.0 (LN-Agro-Pipeline/2.0)"
      )
      r <- curl::curl_fetch_memory(url, handle = h)
      if (r$status_code >= 200 && r$status_code < 300 && length(r$content) > 0) {
        txt <- rawToChar(r$content)
        Encoding(txt) <- "UTF-8"
        txt
      } else {
        NULL
      }
    }, error = function(e) NULL)
    if (!is.null(res)) return(res)
    Sys.sleep(1.5 * tent)
  }
  NULL
}

obter_periodos_sidra <- function(tabela_id) {
  url <- sprintf("https://servicodados.ibge.gov.br/api/v3/agregados/%s/periodos", tabela_id)
  txt <- http_get_utf8(url, timeout_sec = 15, retries = 2)
  if (is.null(txt)) return(character(0))
  j <- tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)
  if (is.null(j) || nrow(j) == 0) return(character(0))
  sort(as.character(j$id))
}

# Consulta SIDRA JSON retornando data.table já filtrada apenas com valores válidos
fetch_sidra_dt <- function(api_path, manter_zeros = FALSE) {
  url <- paste0("https://apisidra.ibge.gov.br/values", api_path, "?formato=json")
  txt <- http_get_utf8(url, timeout_sec = 60, retries = 3)
  if (is.null(txt) || !grepl("^\\s*\\[", txt)) return(data.table())
  mat <- tryCatch(jsonlite::fromJSON(txt, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.null(mat) || !is.data.frame(mat) || nrow(mat) <= 1) return(data.table())

  hdr <- as.character(unlist(mat[1, ]))
  dt <- as.data.table(mat[-1, , drop = FALSE])
  setnames(dt, names(dt), make.unique(hdr))

  if ("Valor" %in% names(dt)) {
    dt <- dt[!Valor %in% c("-", "..", "...", "X", "", NA)]
    dt[, Valor_Num := suppressWarnings(as.numeric(gsub(",", ".", Valor)))]
    dt <- dt[!is.na(Valor_Num)]
    if (!manter_zeros) dt <- dt[Valor_Num != 0]
  }
  dt
}

# Busca paralela assíncrona no SIDRA para blocos de anos (acelera extração inicial)
fetch_sidra_lote_paralelo <- function(urls_api, pool_conns = 4, manter_zeros = FALSE) {
  if (length(urls_api) == 0) return(data.table())
  full_urls <- paste0("https://apisidra.ibge.gov.br/values", urls_api, "?formato=json")
  resultados <- vector("list", length(full_urls))

  blocos <- split(seq_along(full_urls), ceiling(seq_along(full_urls) / pool_conns))
  for (b_idx in seq_along(blocos)) {
    idxs <- blocos[[b_idx]]
    pool <- curl::new_pool(total_con = pool_conns, host_con = pool_conns)
    resps <- new.env(parent = emptyenv())

    for (k in idxs) {
      u <- full_urls[k]
      idx_local <- as.character(k)
      h <- curl::new_handle(followlocation = TRUE, timeout = 90, ssl_verifypeer = FALSE,
                            useragent = "Mozilla/5.0 (LN-Agro-Pipeline/2.0)")
      curl::curl_fetch_multi(
        u,
        done = (function(key) {
          force(key)
          function(r) { resps[[key]] <- r }
        })(idx_local),
        fail = (function(key) {
          force(key)
          function(msg) { resps[[key]] <- NULL }
        })(idx_local),
        pool = pool,
        handle = h
      )
    }
    curl::multi_run(pool = pool)

    for (k in idxs) {
      r <- resps[[as.character(k)]]
      dt_k <- NULL
      if (!is.null(r) && r$status_code == 200 && length(r$content) > 0) {
        txt <- rawToChar(r$content)
        Encoding(txt) <- "UTF-8"
        mat <- tryCatch(jsonlite::fromJSON(txt, simplifyDataFrame = TRUE), error = function(e) NULL)
        if (!is.null(mat) && is.data.frame(mat) && nrow(mat) > 1) {
          hdr <- as.character(unlist(mat[1, ]))
          dt_k <- as.data.table(mat[-1, , drop = FALSE])
          setnames(dt_k, names(dt_k), make.unique(hdr))
          if ("Valor" %in% names(dt_k)) {
            dt_k <- dt_k[!Valor %in% c("-", "..", "...", "X", "", NA)]
            dt_k[, Valor_Num := suppressWarnings(as.numeric(gsub(",", ".", Valor)))]
            dt_k <- dt_k[!is.na(Valor_Num)]
            if (!manter_zeros) dt_k <- dt_k[Valor_Num != 0]
          }
        }
      }
      if (is.null(dt_k)) {
        # Fallback síncrono caso alguma conexão paralela tenha expirado
        dt_k <- fetch_sidra_dt(urls_api[k], manter_zeros = manter_zeros)
      }
      resultados[[k]] <- dt_k
    }
  }
  rbindlist(resultados, use.names = TRUE, fill = TRUE)
}

limpar_nome_mun <- function(x) {
  trimws(sub("\\s*-\\s*TO$", "", as.character(x)))
}

limpar_produto_sidra <- function(x) {
  s <- trimws(as.character(x))
  s <- sub("^[0-9.]+\\s*[-–]?\\s*", "", s)
  gsub("\\*+$", "", trimws(s))
}

agrupar_periodos_blocos <- function(vec, tam = 5) {
  if (length(vec) == 0) return(list())
  split(vec, ceiling(seq_along(vec) / tam))
}

# ==============================================================================
# 1. PAM — PRODUÇÃO AGRÍCOLA MUNICIPAL (IBGE SIDRA Tabela 5457, 1989+)
# ==============================================================================
extrair_pam_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/pam_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_anos <- obter_periodos_sidra("5457")
  anos_to <- todos_anos[as.integer(todos_anos) >= 1989L]
  if (length(anos_to) == 0) anos_to <- as.character(1989:2025)

  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  anos_novos <- anos_to[as.integer(anos_to) > as.integer(ult_salvo)]

  if (length(anos_novos) == 0 && !is.null(cache)) {
    cat(sprintf("[PAM] Acervo já atualizado até %s (%d linhas est., %d linhas mun.).\n",
                ult_salvo, nrow(cache$estadual), nrow(cache$municipal)))
    return(cache)
  }

  cat(sprintf("[PAM] Extraindo %d ano(s) novos (%s a %s) — Estadual e 139 Municípios...\n",
              length(anos_novos), anos_novos[1], tail(anos_novos, 1)))

  # 1.1 Estadual (blocos de 10 anos)
  bl_uf <- agrupar_periodos_blocos(anos_novos, 10)
  urls_uf <- vapply(bl_uf, function(v) sprintf("/t/5457/n3/17/v/8331,216,214,112,215/p/%s/c782/all", paste(v, collapse = ",")), "")
  raw_uf <- fetch_sidra_lote_paralelo(urls_uf, pool_conns = 4)

  pivotar_pam <- function(dt_in, nivel = "UF") {
    if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
    col_prod_cod <- names(dt_in)[grepl("Produto.*C.*digo", names(dt_in))][1]
    col_prod_nom <- names(dt_in)[grepl("^Produto das lavouras", names(dt_in)) & !grepl("C.*digo", names(dt_in))][1]
    dt_in[, `:=`(
      Ano = as.integer(`Ano (Código)`),
      Cod_Cultura = as.character(get(col_prod_cod)),
      Cultura = limpar_produto_sidra(get(col_prod_nom)),
      Var_Cod = as.character(`Variável (Código)`)
    )]
    if (nivel == "MUN") {
      dt_in[, `:=`(
        Cod_IBGE = as.character(`Município (Código)`),
        Municipio = limpar_nome_mun(`Município`)
      )]
      pw <- dcast(
        dt_in,
        Ano + Cod_IBGE + Municipio + Cod_Cultura + Cultura ~ Var_Cod,
        value.var = "Valor_Num",
        fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_
      )
    } else {
      pw <- dcast(
        dt_in,
        Ano + Cod_Cultura + Cultura ~ Var_Cod,
        value.var = "Valor_Num",
        fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_
      )
    }
    mapa_v <- c("8331" = "Area_Plantada_Ha", "216" = "Area_Colhida_Ha",
                "214" = "Quantidade_Produzida_Ton", "112" = "Rendimento_Medio_Kg_Ha",
                "215" = "Valor_Producao_Mil_RS")
    for (vc in names(mapa_v)) {
      if (vc %in% names(pw)) setnames(pw, vc, mapa_v[[vc]]) else pw[, (mapa_v[[vc]]) := NA_real_]
    }
    cols_ord <- if (nivel == "MUN") {
      c("Ano", "Cod_IBGE", "Municipio", "Cod_Cultura", "Cultura", unname(mapa_v))
    } else {
      c("Ano", "Cod_Cultura", "Cultura", unname(mapa_v))
    }
    pw <- pw[, ..cols_ord]
    setorderv(pw, if (nivel == "MUN") c("Ano", "Municipio", "Cultura") else c("Ano", "Cultura"))
    pw
  }

  novos_uf <- pivotar_pam(raw_uf, "UF")

  # 1.2 Municipal (1 ano por chamada em paralelo 4x para ficar abaixo do limite de células SIDRA)
  urls_mun <- sprintf("/t/5457/n6/in%%20n3%%2017/v/8331,216,214,112,215/p/%s/c782/all", anos_novos)
  raw_mun <- fetch_sidra_lote_paralelo(urls_mun, pool_conns = 4)
  novos_mun <- pivotar_pam(raw_mun, "MUN")

  est_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$estadual), novos_uf), use.names = TRUE, fill = TRUE), by = c("Ano", "Cod_Cultura"), fromLast = TRUE) else novos_uf
  mun_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$municipal), novos_mun), use.names = TRUE, fill = TRUE), by = c("Ano", "Cod_IBGE", "Cod_Cultura"), fromLast = TRUE) else novos_mun
  setorder(est_final, Ano, Cultura)
  setorder(mun_final, Ano, Municipio, Cultura)

  dic <- data.frame(
    Coluna = c("Ano", "Cod_IBGE", "Municipio", "Cod_Cultura", "Cultura", "Area_Plantada_Ha", "Area_Colhida_Ha", "Quantidade_Produzida_Ton", "Rendimento_Medio_Kg_Ha", "Valor_Producao_Mil_RS"),
    Descricao = c("Ano civil de referência da safra", "Código IBGE de 7 dígitos do município (17xxxxx)", "Nome do município tocantinense", "Código SIDRA da cultura (0 = Total das lavouras)", "Lavoura temporária ou permanente", "Área plantada ou destinada à colheita", "Área efetivamente colhida", "Quantidade produzida na safra", "Rendimento médio obtido na área colhida", "Valor bruto nominal da produção agrícola"),
    Unidade = c("Ano", "Código", "Texto", "Código", "Texto", "Hectares (ha)", "Hectares (ha)", "Toneladas (t)", "Quilogramas por hectare (kg/ha)", "Mil Reais (Mil R$)"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "pam",
      sigla = "PAM",
      nome_completo = "Produção Agrícola Municipal",
      instituicao = "IBGE — Sistema IBGE de Recuperação Automática (SIDRA, Tabela 5457)",
      periodicidade = "Anual",
      abrangencia = "Estadual (Tocantins) e Municipal (139 municípios)",
      primeiro_periodo = as.character(min(est_final$Ano, na.rm = TRUE)),
      ultimo_periodo = as.character(max(est_final$Ano, na.rm = TRUE)),
      ultimo_codigo = as.character(max(est_final$Ano, na.rm = TRUE)),
      total_registros_est = nrow(est_final),
      total_registros_mun = nrow(mun_final),
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    municipal = as.data.frame(mun_final)
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[PAM] Salvo '%s' (%s–%s | Est: %d | Mun: %d).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(mun_final)))
  out
}

# ==============================================================================
# 2. PPM — PESQUISA DA PECUÁRIA MUNICIPAL (IBGE SIDRA 3939, 74, 94, 3940, 1989+)
# ==============================================================================
extrair_ppm_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/ppm_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_anos <- obter_periodos_sidra("3939")
  anos_to <- todos_anos[as.integer(todos_anos) >= 1989L]
  if (length(anos_to) == 0) anos_to <- as.character(1989:2025)

  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  anos_novos <- anos_to[as.integer(anos_to) > as.integer(ult_salvo)]

  if (length(anos_novos) == 0 && !is.null(cache)) {
    cat(sprintf("[PPM] Acervo já atualizado até %s.\n", ult_salvo))
    return(cache)
  }

  cat(sprintf("[PPM] Extraindo %d ano(s) novos (%s a %s) — Rebanhos, Origem Animal, Vacas Ordenhadas e Aquicultura...\n",
              length(anos_novos), anos_novos[1], tail(anos_novos, 1)))

  bl10 <- agrupar_periodos_blocos(anos_novos, 10)
  anos_aqui <- anos_novos[as.integer(anos_novos) >= 2013L]
  bl_aqui <- agrupar_periodos_blocos(anos_aqui, 5)

  # 2.1 Rebanhos (3939) + Vacas ordenhadas (94)
  u_reb_uf  <- vapply(bl10, function(v) sprintf("/t/3939/n3/17/v/105/p/%s/c79/all", paste(v, collapse = ",")), "")
  u_reb_mun <- vapply(bl10, function(v) sprintf("/t/3939/n6/in%%20n3%%2017/v/105/p/%s/c79/all", paste(v, collapse = ",")), "")
  raw_reb_uf  <- fetch_sidra_lote_paralelo(u_reb_uf, 4)
  raw_reb_mun <- fetch_sidra_lote_paralelo(u_reb_mun, 4)

  u_vac_uf  <- sprintf("/t/94/n3/17/v/107/p/%s", paste(anos_novos, collapse = ","))
  u_vac_mun <- vapply(bl10, function(v) sprintf("/t/94/n6/in%%20n3%%2017/v/107/p/%s", paste(v, collapse = ",")), "")
  raw_vac_uf  <- fetch_sidra_dt(u_vac_uf)
  raw_vac_mun <- fetch_sidra_lote_paralelo(u_vac_mun, 4)

  # 2.2 Origem Animal (74: leite, ovos, mel, etc.)
  u_ori_uf  <- vapply(bl10, function(v) sprintf("/t/74/n3/17/v/106,215/p/%s/c80/all", paste(v, collapse = ",")), "")
  u_ori_mun <- vapply(bl10, function(v) sprintf("/t/74/n6/in%%20n3%%2017/v/106,215/p/%s/c80/all", paste(v, collapse = ",")), "")
  raw_ori_uf  <- fetch_sidra_lote_paralelo(u_ori_uf, 4)
  raw_ori_mun <- fetch_sidra_lote_paralelo(u_ori_mun, 4)

  # 2.3 Aquicultura (3940: 2013+)
  raw_aq_uf  <- if (length(bl_aqui) > 0) fetch_sidra_lote_paralelo(vapply(bl_aqui, function(v) sprintf("/t/3940/n3/17/v/4146,215/p/%s/c654/all", paste(v, collapse = ",")), ""), 4) else data.table()
  raw_aq_mun <- if (length(bl_aqui) > 0) fetch_sidra_lote_paralelo(vapply(bl_aqui, function(v) sprintf("/t/3940/n6/in%%20n3%%2017/v/4146,215/p/%s/c654/all", paste(v, collapse = ",")), ""), 4) else data.table()

  # Estruturação padronizada: Efetivo de Rebanhos (+ Vacas Ordenhadas integrado)
  prep_reb <- function(dt_r, dt_v, mun = FALSE) {
    l <- list()
    if (!is.null(dt_r) && nrow(dt_r) > 0) {
      d1 <- copy(dt_r)
      d1[, `:=`(Ano = as.integer(`Ano (Código)`), Categoria = "Efetivo de Rebanho",
                Item = limpar_produto_sidra(`Tipo de rebanho`), Unidade = "Cabeças",
                Quantidade = Valor_Num, Valor_Mil_RS = NA_real_)]
      if (mun) d1[, `:=`(Cod_IBGE = as.character(`Município (Código)`), Municipio = limpar_nome_mun(`Município`))]
      l[[1]] <- d1
    }
    if (!is.null(dt_v) && nrow(dt_v) > 0) {
      d2 <- copy(dt_v)
      d2[, `:=`(Ano = as.integer(`Ano (Código)`), Categoria = "Ordenha",
                Item = "Vacas ordenhadas", Unidade = "Cabeças",
                Quantidade = Valor_Num, Valor_Mil_RS = NA_real_)]
      if (mun) d2[, `:=`(Cod_IBGE = as.character(`Município (Código)`), Municipio = limpar_nome_mun(`Município`))]
      l[[2]] <- d2
    }
    cols <- if (mun) c("Ano", "Cod_IBGE", "Municipio", "Categoria", "Item", "Unidade", "Quantidade", "Valor_Mil_RS") else c("Ano", "Categoria", "Item", "Unidade", "Quantidade", "Valor_Mil_RS")
    res <- rbindlist(lapply(l, function(x) if (!is.null(x)) x[, ..cols] else NULL), use.names = TRUE, fill = TRUE)
    res
  }

  prep_prod_val <- function(dt_in, col_item, cat_label, cod_qtd, mun = FALSE) {
    if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
    d <- copy(dt_in)
    d[, `:=`(Ano = as.integer(`Ano (Código)`), Item = limpar_produto_sidra(get(col_item)), Var_Cod = as.character(`Variável (Código)`))]
    un_map <- unique(d[Var_Cod == cod_qtd, .(Item, Unidade_Qtd = `Unidade de Medida`)], by = "Item")
    if (mun) {
      d[, `:=`(Cod_IBGE = as.character(`Município (Código)`), Municipio = limpar_nome_mun(`Município`))]
      pw <- dcast(d, Ano + Cod_IBGE + Municipio + Item ~ Var_Cod, value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
    } else {
      pw <- dcast(d, Ano + Item ~ Var_Cod, value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
    }
    if (cod_qtd %in% names(pw)) setnames(pw, cod_qtd, "Quantidade") else pw[, Quantidade := NA_real_]
    if ("215" %in% names(pw)) setnames(pw, "215", "Valor_Mil_RS") else pw[, Valor_Mil_RS := NA_real_]
    pw <- merge(pw, un_map, by = "Item", all.x = TRUE)
    pw[, `:=`(Categoria = cat_label, Unidade = fifelse(is.na(Unidade_Qtd) | !nzchar(Unidade_Qtd), "Unidade", Unidade_Qtd))]
    cols <- if (mun) c("Ano", "Cod_IBGE", "Municipio", "Categoria", "Item", "Unidade", "Quantidade", "Valor_Mil_RS") else c("Ano", "Categoria", "Item", "Unidade", "Quantidade", "Valor_Mil_RS")
    pw[, ..cols]
  }

  uf_novo <- rbindlist(list(
    prep_reb(raw_reb_uf, raw_vac_uf, FALSE),
    prep_prod_val(raw_ori_uf, "Tipo de produto de origem animal", "Origem Animal", "106", FALSE),
    prep_prod_val(raw_aq_uf, "Tipo de produto da aquicultura", "Aquicultura", "4146", FALSE)
  ), use.names = TRUE, fill = TRUE)

  mun_novo <- rbindlist(list(
    prep_reb(raw_reb_mun, raw_vac_mun, TRUE),
    prep_prod_val(raw_ori_mun, "Tipo de produto de origem animal", "Origem Animal", "106", TRUE),
    prep_prod_val(raw_aq_mun, "Tipo de produto da aquicultura", "Aquicultura", "4146", TRUE)
  ), use.names = TRUE, fill = TRUE)

  est_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$estadual), uf_novo), use.names = TRUE, fill = TRUE), by = c("Ano", "Categoria", "Item"), fromLast = TRUE) else uf_novo
  mun_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$municipal), mun_novo), use.names = TRUE, fill = TRUE), by = c("Ano", "Cod_IBGE", "Categoria", "Item"), fromLast = TRUE) else mun_novo
  setorder(est_final, Ano, Categoria, Item)
  setorder(mun_final, Ano, Municipio, Categoria, Item)

  dic <- data.frame(
    Coluna = c("Ano", "Cod_IBGE", "Municipio", "Categoria", "Item", "Unidade", "Quantidade", "Valor_Mil_RS"),
    Descricao = c("Ano de referência (31/12 para efetivos; ano civil para produção)", "Código IBGE do município (7 dígitos)", "Município do Tocantins", "Bloco da PPM (Efetivo de Rebanho, Ordenha, Origem Animal ou Aquicultura)", "Espécie do rebanho ou produto animal/aquícola", "Unidade física oficial do IBGE", "Efetivo de cabeças ou volume físico produzido", "Valor da produção (aplicável a Origem Animal e Aquicultura)"),
    Unidade = c("Ano", "Código", "Texto", "Texto", "Texto", "Cabeças / Mil litros / Mil dúzias / kg", "Quantidade física", "Mil Reais (Mil R$)"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "ppm",
      sigla = "PPM",
      nome_completo = "Pesquisa da Pecuária Municipal",
      instituicao = "IBGE — SIDRA (Tabelas 3939, 74, 94 e 3940)",
      periodicidade = "Anual",
      abrangencia = "Estadual (Tocantins) e Municipal (139 municípios)",
      primeiro_periodo = as.character(min(est_final$Ano, na.rm = TRUE)),
      ultimo_periodo = as.character(max(est_final$Ano, na.rm = TRUE)),
      ultimo_codigo = as.character(max(est_final$Ano, na.rm = TRUE)),
      total_registros_est = nrow(est_final),
      total_registros_mun = nrow(mun_final),
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    municipal = as.data.frame(mun_final)
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[PPM] Salvo '%s' (%s–%s | Est: %d | Mun: %d).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(mun_final)))
  out
}

# ==============================================================================
# 3. LSPA — LEVANTAMENTO SISTEMÁTICO DA PRODUÇÃO AGRÍCOLA (SIDRA 6588, 200609+)
# ==============================================================================
extrair_lspa_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/lspa_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_meses <- obter_periodos_sidra("6588")
  if (length(todos_meses) == 0) todos_meses <- "202611"
  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  meses_novos <- todos_meses[as.integer(todos_meses) > as.integer(ult_salvo)]

  # Verifica também Tabela 7878 (Prognóstico da Safra Seguinte: Out/Nov/Dez)
  todos_7878 <- obter_periodos_sidra("7878")
  ult_7878_salvo <- if (!is.null(cache) && !is.null(cache$metadados$ultimo_codigo_prognostico)) as.character(cache$metadados$ultimo_codigo_prognostico) else "0"
  meses_7878_novos <- if (length(todos_7878) > 0) todos_7878[as.integer(todos_7878) > as.integer(ult_7878_salvo)] else character(0)
  precisa_prog <- is.null(cache) || is.null(cache$prognostico) || length(meses_7878_novos) > 0

  if (length(meses_novos) == 0 && !precisa_prog && !is.null(cache)) {
    cat(sprintf("[LSPA] Acervo já atualizado até %s (Prognóstico 7878 até %s).\n", ult_salvo, ult_7878_salvo))
    return(cache)
  }

  est_final <- if (!is.null(cache)) as.data.table(cache$estadual) else data.table()
  if (length(meses_novos) > 0) {
    cat(sprintf("[LSPA] Extraindo %d competência(s) mensais (%s a %s)...\n",
                length(meses_novos), meses_novos[1], tail(meses_novos, 1)))

    bl_m <- agrupar_periodos_blocos(meses_novos, 36)
    urls <- vapply(bl_m, function(v) sprintf("/t/6588/n3/17/v/109,216,35,36/p/%s/c48/all", paste(v, collapse = ",")), "")
    raw <- fetch_sidra_lote_paralelo(urls, 4)

    est_novo <- data.table()
    if (nrow(raw) > 0) {
      col_prod_cod <- names(raw)[grepl("Produto.*C.*digo", names(raw))][1]
      col_prod_nom <- names(raw)[grepl("^Produto das lavouras", names(raw)) & !grepl("C.*digo", names(raw))][1]
      raw[, `:=`(
        Mes_Codigo = as.character(`Mês (Código)`),
        Mes_Nome = as.character(`Mês`),
        Ano = as.integer(substr(`Mês (Código)`, 1, 4)),
        Mes = as.integer(substr(`Mês (Código)`, 5, 6)),
        Cod_Produto = as.character(get(col_prod_cod)),
        Produto = limpar_produto_sidra(get(col_prod_nom)),
        Var_Cod = as.character(`Variável (Código)`)
      )]
      pw <- dcast(raw, Mes_Codigo + Ano + Mes + Mes_Nome + Cod_Produto + Produto ~ Var_Cod,
                  value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("109" = "Area_Plantada_Ha", "216" = "Area_Colhida_Ha",
                  "35" = "Producao_Estimada_Ton", "36" = "Rendimento_Medio_Kg_Ha")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pw)) setnames(pw, vc, mapa_v[[vc]]) else pw[, (mapa_v[[vc]]) := NA_real_]
      }
      cols <- c("Mes_Codigo", "Ano", "Mes", "Mes_Nome", "Cod_Produto", "Produto", unname(mapa_v))
      est_novo <- pw[, ..cols]
    }
    est_final <- if (nrow(est_final) > 0) unique(rbindlist(list(est_final, est_novo), use.names = TRUE, fill = TRUE), by = c("Mes_Codigo", "Cod_Produto"), fromLast = TRUE) else est_novo
  }
  setorder(est_final, Mes_Codigo, Produto)

  # Prognóstico LSPA (SIDRA 7878 — Outubro, Novembro e Dezembro)
  prog_final <- if (!is.null(cache) && !is.null(cache$prognostico)) as.data.table(cache$prognostico) else data.table()
  p_alvo_7878 <- if (nrow(prog_final) == 0 && length(todos_7878) > 0) tail(todos_7878, 12) else meses_7878_novos
  if (length(p_alvo_7878) > 0) {
    cat(sprintf("[LSPA 7878] Extraindo %d período(s) de Prognóstico (%s a %s)...\n",
                length(p_alvo_7878), p_alvo_7878[1], tail(p_alvo_7878, 1)))
    bl_p <- agrupar_periodos_blocos(p_alvo_7878, 12)
    urls_p <- vapply(bl_p, function(v) sprintf("/t/7878/n3/17/v/109,216,35,36/p/%s/c48/all", paste(v, collapse = ",")), "")
    raw_p <- fetch_sidra_lote_paralelo(urls_p, 3)
    if (nrow(raw_p) > 0) {
      col_prod_cod <- names(raw_p)[grepl("Produto.*C.*digo", names(raw_p))][1]
      col_prod_nom <- names(raw_p)[grepl("^Produto das lavouras", names(raw_p)) & !grepl("C.*digo", names(raw_p))][1]
      raw_p[, `:=`(
        Mes_Codigo = as.character(`Mês (Código)`),
        Mes_Nome = as.character(`Mês`),
        Ano = as.integer(substr(`Mês (Código)`, 1, 4)),
        Mes = as.integer(substr(`Mês (Código)`, 5, 6)),
        Cod_Produto = as.character(get(col_prod_cod)),
        Produto = limpar_produto_sidra(get(col_prod_nom)),
        Var_Cod = as.character(`Variável (Código)`)
      )]
      pwp <- dcast(raw_p, Mes_Codigo + Ano + Mes + Mes_Nome + Cod_Produto + Produto ~ Var_Cod,
                   value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("109" = "Area_Plantada_Ha", "216" = "Area_Colhida_Ha",
                  "35" = "Producao_Estimada_Ton", "36" = "Rendimento_Medio_Kg_Ha")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pwp)) setnames(pwp, vc, mapa_v[[vc]]) else pwp[, (mapa_v[[vc]]) := NA_real_]
      }
      cols <- c("Mes_Codigo", "Ano", "Mes", "Mes_Nome", "Cod_Produto", "Produto", unname(mapa_v))
      prog_novo <- pwp[, ..cols]
      prog_final <- if (nrow(prog_final) > 0) unique(rbindlist(list(prog_final, prog_novo), use.names = TRUE, fill = TRUE), by = c("Mes_Codigo", "Cod_Produto"), fromLast = TRUE) else prog_novo
      setorder(prog_final, Mes_Codigo, Produto)
    }
  }

  dic <- data.frame(
    Coluna = c("Mes_Codigo", "Ano", "Mes", "Mes_Nome", "Cod_Produto", "Produto", "Area_Plantada_Ha", "Area_Colhida_Ha", "Producao_Estimada_Ton", "Rendimento_Medio_Kg_Ha"),
    Descricao = c("Competência mensal AAAAMM do levantamento", "Ano do levantamento", "Mês numérico (1–12)", "Mês por extenso", "Código SIDRA do produto", "Lavoura acompanhada no LSPA", "Área plantada ou destinada à colheita", "Área colhida prevista/efetiva", "Produção agrícola estimada no mês", "Rendimento médio esperado"),
    Unidade = c("AAAAMM", "Ano", "Mês", "Texto", "Código", "Texto", "Hectares (ha)", "Hectares (ha)", "Toneladas (t)", "kg/ha"),
    stringsAsFactors = FALSE
  )

  ult_prog_cod <- if (nrow(prog_final) > 0) tail(prog_final$Mes_Codigo, 1) else NA_character_
  out <- list(
    metadados = list(
      id = "lspa",
      sigla = "LSPA",
      nome_completo = "Levantamento Sistemático da Produção Agrícola",
      instituicao = "IBGE — SIDRA (Tabelas 6588 e 7878)",
      periodicidade = "Mensal",
      abrangencia = "Estadual (Tocantins — pesquisa divulgada pelo IBGE exclusivamente em nível estadual/UF)",
      nota_municipal = "O IBGE realiza e divulga o LSPA mensalmente em nível de Unidade da Federação (Tocantins), não havendo desagregação municipal pública nesta pesquisa.",
      primeiro_periodo = est_final$Mes_Nome[1],
      ultimo_periodo = tail(est_final$Mes_Nome, 1),
      ultimo_codigo = tail(est_final$Mes_Codigo, 1),
      ultimo_codigo_prognostico = ult_prog_cod,
      total_registros_est = nrow(est_final),
      total_registros_mun = 0L,
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    prognostico = if (nrow(prog_final) > 0) as.data.frame(prog_final) else NULL,
    municipal = NULL
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[LSPA] Salvo '%s' (%s a %s | %d linhas | Prog 7878: %d linhas).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(prog_final)))
  out
}

# ==============================================================================
# 4. CONAB — ACOMPANHAMENTO DA SAFRA BRASILEIRA DE GRÃOS (Série Histórica + Progresso)
# ==============================================================================
extrair_conab_progresso_safra <- function() {
  tryCatch({
    base_url <- "https://www.gov.br/conab/pt-br/atuacao/informacoes-agropecuarias/safras/progresso-de-safra"
    html_idx <- http_get_utf8(base_url, timeout_sec = 20, retries = 2)
    if (is.null(html_idx)) return(NULL)

    links_ed <- regmatches(html_idx, gregexpr("https://www\\.gov\\.br/conab/pt-br/atuacao/informacoes-agropecuarias/safras/progresso-de-safra/acompanhamento-das-lavouras-[0-9]{2}-[0-9]{2}-a-[0-9]{2}-[0-9]{2}-[0-9]{2}", html_idx))[[1]]
    links_ed <- unique(links_ed)
    if (length(links_ed) == 0) return(NULL)

    ed_url <- links_ed[1]
    html_ed <- http_get_utf8(ed_url, timeout_sec = 20, retries = 2)
    if (is.null(html_ed)) return(NULL)

    slugs_pc <- regmatches(html_ed, gregexpr("plantio-e-colheita-[0-9]{2}-[0-9]{2}-a-[0-9]{2}-[0-9]{2}", html_ed))[[1]]
    slugs_pc <- unique(slugs_pc)
    if (length(slugs_pc) == 0) return(NULL)

    dl_url <- paste0(ed_url, "/", slugs_pc[1], "/@@download/file")

    tf <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tf), add = TRUE)
    r <- curl::curl_fetch_disk(dl_url, tf, handle = curl::new_handle(followlocation = TRUE, timeout = 30, ssl_verifypeer = FALSE, useragent = "Mozilla/5.0"))
    if (r$status_code != 200 || !file.exists(tf) || file.info(tf)$size < 1000) return(NULL)

    if (!requireNamespace("readxl", quietly = TRUE)) return(NULL)
    df <- suppressMessages(readxl::read_excel(tf, sheet = 1, col_names = FALSE, col_types = "text"))
    if (nrow(df) == 0) return(NULL)

    # Detecta coluna inicial da tabela (muitas planilhas da CONAB começam na coluna 2)
    col_off <- if (all(is.na(df[[1]][1:min(10, nrow(df))]))) 2L else 1L
    semana_slug <- slugs_pc[1]
    semana_lbl  <- sub("^plantio-e-colheita-", "", semana_slug)
    semana_lbl  <- sub("([0-9]{2})-([0-9]{2})-a-([0-9]{2})-([0-9]{2})", "\\1/\\2 a \\3/\\4", semana_lbl)

    cult_atual <- ""
    safra_atual <- ""
    fase_atual <- ""
    rows_out <- list()

    to_pct <- function(x) {
      v <- suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
      if (is.na(v)) return(NA_real_)
      round(v * 100, 1)
    }

    for (i in seq_len(nrow(df))) {
      c1 <- trimws(as.character(df[[col_off]][i]))
      if (is.na(c1) || !nzchar(c1)) next

      if (grepl("Safra\\s+20[0-9]{2}", c1, ignore.case = TRUE)) {
        partes <- strsplit(c1, "\\s*-\\s*")[[1]]
        cult_atual  <- trimws(partes[1])
        safra_atual <- if (length(partes) >= 2) trimws(partes[2]) else ""
        next
      }
      if (grepl("^Semeadura", c1, ignore.case = TRUE)) { fase_atual <- "Semeadura"; next }
      if (grepl("^Colheita",  c1, ignore.case = TRUE)) { fase_atual <- "Colheita";  next }

      eh_to <- grepl("^Tocantins$", c1, ignore.case = TRUE)
      eh_br <- grepl("^[0-9]+\\s+estados$", c1, ignore.case = TRUE)
      if ((eh_to || eh_br) && nzchar(cult_atual) && nzchar(fase_atual)) {
        rows_out[[length(rows_out) + 1L]] <- data.table(
          Semana_Label        = semana_lbl,
          Cultura             = cult_atual,
          Safra               = safra_atual,
          Fase                = fase_atual,
          Escopo              = ifelse(eh_to, "Tocantins", paste0("Brasil (", c1, ")")),
          Pct_Safra_Passada   = to_pct(df[[col_off + 1L]][i]),
          Pct_Semana_Anterior = to_pct(df[[col_off + 2L]][i]),
          Pct_Semana_Atual    = to_pct(df[[col_off + 3L]][i]),
          Pct_Media_5Anos     = to_pct(df[[col_off + 4L]][i])
        )
      }
    }
    if (length(rows_out) == 0) return(NULL)
    dt_res <- rbindlist(rows_out, use.names = TRUE, fill = TRUE)
    list(semana_label = semana_lbl, url_fonte = ed_url, tabela = as.data.frame(dt_res))
  }, error = function(e) NULL)
}

extrair_conab_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/conab_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  precisa_extras <- is.null(cache) || is.null(cache$brasil_resumo) || is.null(cache$progresso_safra)
  if (!is.null(cache) && !precisa_extras && identical(cache$metadados$atualizado_em, as.character(Sys.Date()))) {
    cat(sprintf("[CONAB] Acervo já verificado hoje (%s).\n", cache$metadados$ultimo_periodo))
    return(cache)
  }

  cat("[CONAB] Consultando Série Histórica Oficial de Grãos da CONAB...\n")
  h_cb <- curl::new_handle(followlocation = TRUE, timeout = 45, ssl_verifypeer = FALSE, useragent = "Mozilla/5.0")
  r_cb <- tryCatch(curl::curl_fetch_memory("https://portaldeinformacoes.conab.gov.br/downloads/arquivos/SerieHistoricaGraos.txt", handle = h_cb), error = function(e) NULL)
  if ((is.null(r_cb) || r_cb$status_code != 200) && !is.null(cache)) return(cache)
  txt <- iconv(rawToChar(r_cb$content), from = "latin1", to = "UTF-8", sub = "")

  dt_all <- fread(text = txt, sep = ";", dec = ".", strip.white = TRUE, showProgress = FALSE)
  setnames(dt_all, tolower(trimws(names(dt_all))))

  num_conab <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))

  dt_all[, `:=`(
    Safra = trimws(ano_agricola),
    Ano_Inicio_Safra = suppressWarnings(as.integer(substr(trimws(ano_agricola), 1, 4))),
    Epoca_Safra = trimws(dsc_safra_previsao),
    Cod_Produto = as.character(id_produto),
    Produto = tools::toTitleCase(tolower(trimws(produto))),
    Area_Plantada_Mil_Ha = num_conab(area_plantada_mil_ha),
    Producao_Mil_Ton = num_conab(producao_mil_t),
    Produtividade_Kg_Ha = num_conab(produtividade_mil_ha_mil_t)
  )]
  dt_all[, `:=`(
    Area_Plantada_Ha = round(Area_Plantada_Mil_Ha * 1000, 1),
    Producao_Ton = round(Producao_Mil_Ton * 1000, 1)
  )]

  dt_to <- dt_all[toupper(trimws(uf)) == "TO" & (Area_Plantada_Mil_Ha > 0 | Producao_Mil_Ton > 0)]
  cols <- c("Safra", "Ano_Inicio_Safra", "Epoca_Safra", "Cod_Produto", "Produto",
            "Area_Plantada_Mil_Ha", "Area_Plantada_Ha", "Producao_Mil_Ton", "Producao_Ton", "Produtividade_Kg_Ha")
  est_final <- dt_to[, ..cols]
  setorder(est_final, Ano_Inicio_Safra, Produto, Epoca_Safra)

  # Resumo Brasil por Safra/Produto (necessário para calcular Share Estadual TO/BR)
  br_resumo <- dt_all[Area_Plantada_Mil_Ha > 0 | Producao_Mil_Ton > 0, .(
    Area_Plantada_Mil_Ha_BR = sum(Area_Plantada_Mil_Ha, na.rm = TRUE),
    Producao_Mil_Ton_BR     = sum(Producao_Mil_Ton, na.rm = TRUE)
  ), by = .(Safra, Ano_Inicio_Safra, Epoca_Safra, Cod_Produto, Produto)]
  br_resumo[, Produtividade_Kg_Ha_BR := fifelse(Area_Plantada_Mil_Ha_BR > 0, round((Producao_Mil_Ton_BR / Area_Plantada_Mil_Ha_BR) * 1000, 1), NA_real_)]
  setorder(br_resumo, Ano_Inicio_Safra, Produto, Epoca_Safra)

  # Progresso de Safra semanal oficial (gov.br/conab)
  prog_safra <- extrair_conab_progresso_safra()
  if (is.null(prog_safra) && !is.null(cache) && !is.null(cache$progresso_safra)) {
    prog_safra <- cache$progresso_safra
  }

  dic <- data.frame(
    Coluna = cols,
    Descricao = c("Ano agrícola da safra (ex.: 2024/25)", "Ano calendário inicial da safra", "Época/ciclo da safra (1ª Safra, 2ª Safra, 3ª Safra, Única)", "Código interno CONAB da cultura", "Grão/cultura monitorada pela CONAB", "Área plantada em mil hectares", "Área plantada convertida em hectares", "Produção obtida/estimada em mil toneladas", "Produção convertida em toneladas", "Produtividade média da lavoura"),
    Unidade = c("Safra", "Ano", "Texto", "Código", "Texto", "Mil ha", "Hectares (ha)", "Mil t", "Toneladas (t)", "kg/ha"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "conab",
      sigla = "CONAB",
      nome_completo = "Acompanhamento da Safra Brasileira de Grãos",
      instituicao = "CONAB — Companhia Nacional de Abastecimento (Portal de Informações Agropecuárias)",
      periodicidade = "Por Ano-Safra (atualização mensal nos levantamentos + progresso semanal)",
      abrangencia = "Estadual (Tocantins — série histórica oficial CONAB divulgada por UF)",
      nota_municipal = "Os levantamentos sistemáticos de safra da CONAB são apurados e divulgados em nível de Unidade da Federação (UF), não possuindo abertura municipal.",
      primeiro_periodo = est_final$Safra[1],
      ultimo_periodo = tail(est_final$Safra, 1),
      ultimo_codigo = tail(est_final$Safra, 1),
      total_registros_est = nrow(est_final),
      total_registros_mun = 0L,
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    brasil_resumo = as.data.frame(br_resumo),
    progresso_safra = prog_safra,
    municipal = NULL
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[CONAB] Salvo '%s' (%s a %s | %d linhas | Progresso: %s).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final),
              if (!is.null(prog_safra)) prog_safra$semana_label else "indisp."))
  out
}

# Helper comum para converter (Trimestre_Cod, Referencia_Temporal_Cod) em Ano/Mês calendário
sidra_trim_ref_para_mes <- function(trim_cod, ref_cod) {
  ano <- as.integer(substr(trim_cod, 1, 4))
  tri <- as.integer(substr(trim_cod, 6, 6))
  idx_m <- match(as.character(ref_cod), c("115233", "115234", "115235"))
  mes <- (tri - 1L) * 3L + idx_m
  meses_abrev <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
  list(
    Ano = ano,
    Mes = mes,
    Mes_Codigo = sprintf("%04d%02d", ano, mes),
    Mes_Nome = sprintf("%s/%02d", meses_abrev[mes], ano %% 100L)
  )
}

# ==============================================================================
# 5. PTL — PESQUISA TRIMESTRAL DO LEITE (IBGE SIDRA Tabela 1086, 1997Q1+)
# ==============================================================================
extrair_ptl_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/ptl_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_trim <- obter_periodos_sidra("1086")
  if (length(todos_trim) == 0) todos_trim <- "202603"
  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  trim_novos <- todos_trim[as.integer(todos_trim) > as.integer(ult_salvo)]
  precisa_mensal <- is.null(cache) || is.null(cache$mensal) || nrow(cache$mensal) == 0

  if (length(trim_novos) == 0 && !precisa_mensal && !is.null(cache)) {
    cat(sprintf("[PTL] Acervo já atualizado até %s (%d meses em $mensal).\n", ult_salvo, nrow(cache$mensal)))
    return(cache)
  }

  est_final <- if (!is.null(cache)) as.data.table(cache$estadual) else data.table()
  if (length(trim_novos) > 0) {
    cat(sprintf("[PTL] Extraindo %d trimestre(s) (%s a %s)...\n",
                length(trim_novos), trim_novos[1], tail(trim_novos, 1)))

    bl_t <- agrupar_periodos_blocos(trim_novos, 40)
    urls <- vapply(bl_t, function(v) sprintf("/t/1086/n3/17/v/151,282,283,2522/p/%s/c12716/115236/c12529/all", paste(v, collapse = ",")), "")
    raw <- fetch_sidra_lote_paralelo(urls, 3)

    if (nrow(raw) > 0) {
      col_insp <- names(raw)[grepl("Tipo de inspe", names(raw)) & !grepl("C.*digo", names(raw))][1]
      raw[, `:=`(
        Trimestre_Cod = as.character(`Trimestre (Código)`),
        Trimestre_Nome = as.character(`Trimestre`),
        Ano = as.integer(substr(`Trimestre (Código)`, 1, 4)),
        Trimestre_Num = as.integer(substr(`Trimestre (Código)`, 6, 6)),
        Tipo_Inspecao = as.character(get(col_insp)),
        Var_Cod = as.character(`Variável (Código)`)
      )]
      pw <- dcast(raw, Trimestre_Cod + Ano + Trimestre_Num + Trimestre_Nome + Tipo_Inspecao ~ Var_Cod,
                  value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("151" = "Informantes_Unid", "282" = "Leite_Cru_Adquirido_Mil_L",
                  "283" = "Leite_Industrializado_Mil_L", "2522" = "Preco_Medio_RS_Litro")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pw)) setnames(pw, vc, mapa_v[[vc]]) else pw[, (mapa_v[[vc]]) := NA_real_]
      }
      cols <- c("Trimestre_Cod", "Ano", "Trimestre_Num", "Trimestre_Nome", "Tipo_Inspecao", unname(mapa_v))
      est_novo <- pw[, ..cols]
      est_final <- if (nrow(est_final) > 0) unique(rbindlist(list(est_final, est_novo), use.names = TRUE, fill = TRUE), by = c("Trimestre_Cod", "Tipo_Inspecao"), fromLast = TRUE) else est_novo
    }
  }
  setorder(est_final, Trimestre_Cod, Tipo_Inspecao)

  # Abertura mensal dos trimestres (c12716/115233,115234,115235 · Inspeção Total 118225)
  men_final <- if (!is.null(cache) && !is.null(cache$mensal)) as.data.table(cache$mensal) else data.table()
  trim_men_alvo <- if (nrow(men_final) == 0) tail(todos_trim, 16) else trim_novos
  if (length(trim_men_alvo) > 0) {
    cat(sprintf("[PTL Mensal] Extraindo meses individuais de %d trimestre(s)...\n", length(trim_men_alvo)))
    bl_m <- agrupar_periodos_blocos(trim_men_alvo, 24)
    urls_m <- vapply(bl_m, function(v) sprintf("/t/1086/n3/17/v/151,282,283,2522/p/%s/c12716/115233,115234,115235/c12529/118225", paste(v, collapse = ",")), "")
    raw_m <- fetch_sidra_lote_paralelo(urls_m, 3)
    if (nrow(raw_m) > 0) {
      col_ref_cod <- names(raw_m)[grepl("Refer.*ncia.*C.*digo", names(raw_m))][1]
      raw_m[, `:=`(
        Trimestre_Cod = as.character(`Trimestre (Código)`),
        Trimestre_Num = as.integer(substr(`Trimestre (Código)`, 6, 6)),
        Ref_Cod = as.character(get(col_ref_cod)),
        Var_Cod = as.character(`Variável (Código)`)
      )]
      pwm <- dcast(raw_m, Trimestre_Cod + Trimestre_Num + Ref_Cod ~ Var_Cod,
                   value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("151" = "Informantes_Unid", "282" = "Leite_Cru_Adquirido_Mil_L",
                  "283" = "Leite_Industrializado_Mil_L", "2522" = "Preco_Medio_RS_Litro")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pwm)) setnames(pwm, vc, mapa_v[[vc]]) else pwm[, (mapa_v[[vc]]) := NA_real_]
      }
      conv <- sidra_trim_ref_para_mes(pwm$Trimestre_Cod, pwm$Ref_Cod)
      pwm[, `:=`(Ano = conv$Ano, Mes = conv$Mes, Mes_Codigo = conv$Mes_Codigo, Mes_Nome = conv$Mes_Nome)]
      cols_m <- c("Mes_Codigo", "Ano", "Mes", "Mes_Nome", "Trimestre_Cod", "Trimestre_Num", unname(mapa_v))
      men_novo <- pwm[!is.na(Mes), ..cols_m]
      men_final <- if (nrow(men_final) > 0) unique(rbindlist(list(men_final, men_novo), use.names = TRUE, fill = TRUE), by = "Mes_Codigo", fromLast = TRUE) else men_novo
      setorder(men_final, Mes_Codigo)
    }
  }

  dic <- data.frame(
    Coluna = c("Trimestre_Cod", "Ano", "Trimestre_Num", "Trimestre_Nome", "Tipo_Inspecao", "Informantes_Unid", "Leite_Cru_Adquirido_Mil_L", "Leite_Industrializado_Mil_L", "Preco_Medio_RS_Litro"),
    Descricao = c("Código SIDRA do trimestre (AAAATT)", "Ano civil", "Número do trimestre (1 a 4)", "Descrição do trimestre", "Esfera de inspeção sanitária (Total, Federal, Estadual, Municipal)", "Número de laticínios/estabelecimentos informantes", "Quantidade de leite cru resfriado ou não adquirido dos produtores", "Quantidade de leite cru efetivamente industrializado no estabelecimento", "Preço médio pago ao produtor pelo litro de leite cru"),
    Unidade = c("AAAATT", "Ano", "Trimestre", "Texto", "Texto", "Estabelecimentos", "Mil litros", "Mil litros", "R$/litro"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "ptl",
      sigla = "PTL",
      nome_completo = "Pesquisa Trimestral do Leite",
      instituicao = "IBGE — SIDRA (Tabela 1086)",
      periodicidade = "Trimestral (com abertura mensal)",
      abrangencia = "Estadual (Tocantins — sigilo estatístico industrial impede divulgação municipal pelo IBGE)",
      nota_municipal = "A Pesquisa Trimestral do Leite (industrialização sob inspeção sanitária) é divulgada pelo IBGE apenas por Unidade da Federação em razão de sigilo estatístico de estabelecimentos.",
      primeiro_periodo = est_final$Trimestre_Nome[1],
      ultimo_periodo = tail(est_final$Trimestre_Nome, 1),
      ultimo_codigo = tail(est_final$Trimestre_Cod, 1),
      total_registros_est = nrow(est_final),
      total_registros_mun = 0L,
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    mensal = if (nrow(men_final) > 0) as.data.frame(men_final) else NULL,
    municipal = NULL
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[PTL] Salvo '%s' (%s a %s | %d tri | %d meses).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(men_final)))
  out
}

# ==============================================================================
# 6. ABATE — PESQUISA TRIMESTRAL DO ABATE DE ANIMAIS (SIDRA 1092, 1093, 1094)
# ==============================================================================
extrair_abate_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/abate_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_trim <- obter_periodos_sidra("1092")
  if (length(todos_trim) == 0) todos_trim <- "202603"
  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  trim_novos <- todos_trim[as.integer(todos_trim) > as.integer(ult_salvo)]
  precisa_mensal <- is.null(cache) || is.null(cache$mensal) || nrow(cache$mensal) == 0

  if (length(trim_novos) == 0 && !precisa_mensal && !is.null(cache)) {
    cat(sprintf("[ABATE] Acervo já atualizado até %s (%d linhas em $mensal).\n", ult_salvo, nrow(cache$mensal)))
    return(cache)
  }

  est_final <- if (!is.null(cache)) as.data.table(cache$estadual) else data.table()
  if (length(trim_novos) > 0) {
    cat(sprintf("[ABATE] Extraindo %d trimestre(s) (%s a %s) — Bovinos, Suínos e Frangos...\n",
                length(trim_novos), trim_novos[1], tail(trim_novos, 1)))

    bl_t <- agrupar_periodos_blocos(trim_novos, 40)
    u_bov <- vapply(bl_t, function(v) sprintf("/t/1092/n3/17/v/151,284,285/p/%s/c12716/115236/c18/all/c12529/all", paste(v, collapse = ",")), "")
    u_sui <- vapply(bl_t, function(v) sprintf("/t/1093/n3/17/v/151,284,285/p/%s/c12716/115236/c12529/all", paste(v, collapse = ",")), "")
    u_fra <- vapply(bl_t, function(v) sprintf("/t/1094/n3/17/v/151,284,285/p/%s/c12716/115236/c12529/all", paste(v, collapse = ",")), "")

    r_bov <- fetch_sidra_lote_paralelo(u_bov, 3)
    r_sui <- fetch_sidra_lote_paralelo(u_sui, 3)
    r_fra <- fetch_sidra_lote_paralelo(u_fra, 3)

    prep_abate <- function(dt_in, especie_nm, tem_cat_bov = FALSE) {
      if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
      col_insp <- names(dt_in)[grepl("Tipo de inspe", names(dt_in)) & !grepl("C.*digo", names(dt_in))][1]
      col_cat <- if (tem_cat_bov) names(dt_in)[grepl("Tipo de rebanho bovino", names(dt_in)) & !grepl("C.*digo", names(dt_in))][1] else NA_character_
      dt_in[, `:=`(
        Trimestre_Cod = as.character(`Trimestre (Código)`),
        Trimestre_Nome = as.character(`Trimestre`),
        Ano = as.integer(substr(`Trimestre (Código)`, 1, 4)),
        Trimestre_Num = as.integer(substr(`Trimestre (Código)`, 6, 6)),
        Especie = especie_nm,
        Categoria_Animal = if (!is.na(col_cat)) as.character(get(col_cat)) else "Total",
        Tipo_Inspecao = as.character(get(col_insp)),
        Var_Cod = as.character(`Variável (Código)`)
      )]
      pw <- dcast(dt_in, Trimestre_Cod + Ano + Trimestre_Num + Trimestre_Nome + Especie + Categoria_Animal + Tipo_Inspecao ~ Var_Cod,
                  value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("151" = "Informantes_Unid", "284" = "Animais_Abatidos_Cabecas", "285" = "Peso_Carcacas_Kg")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pw)) setnames(pw, vc, mapa_v[[vc]]) else pw[, (mapa_v[[vc]]) := NA_real_]
      }
      pw[, Peso_Carcacas_Ton := round(Peso_Carcacas_Kg / 1000, 2)]
      cols <- c("Trimestre_Cod", "Ano", "Trimestre_Num", "Trimestre_Nome", "Especie", "Categoria_Animal", "Tipo_Inspecao",
                "Informantes_Unid", "Animais_Abatidos_Cabecas", "Peso_Carcacas_Kg", "Peso_Carcacas_Ton")
      pw[, ..cols]
    }

    est_novo <- rbindlist(list(
      prep_abate(r_bov, "Bovinos", TRUE),
      prep_abate(r_sui, "Suínos", FALSE),
      prep_abate(r_fra, "Frangos", FALSE)
    ), use.names = TRUE, fill = TRUE)

    est_final <- if (nrow(est_final) > 0) unique(rbindlist(list(est_final, est_novo), use.names = TRUE, fill = TRUE),
                                                by = c("Trimestre_Cod", "Especie", "Categoria_Animal", "Tipo_Inspecao"), fromLast = TRUE) else est_novo
  }
  setorder(est_final, Trimestre_Cod, Especie, Categoria_Animal, Tipo_Inspecao)

  # Abertura mensal (c12716/115233,115234,115235 · Inspeção Total 118225)
  men_final <- if (!is.null(cache) && !is.null(cache$mensal)) as.data.table(cache$mensal) else data.table()
  trim_men_alvo <- if (nrow(men_final) == 0) tail(todos_trim, 16) else trim_novos
  if (length(trim_men_alvo) > 0) {
    cat(sprintf("[ABATE Mensal] Extraindo meses individuais de %d trimestre(s)...\n", length(trim_men_alvo)))
    bl_m <- agrupar_periodos_blocos(trim_men_alvo, 24)
    um_bov <- vapply(bl_m, function(v) sprintf("/t/1092/n3/17/v/151,284,285/p/%s/c12716/115233,115234,115235/c18/all/c12529/118225", paste(v, collapse = ",")), "")
    um_sui <- vapply(bl_m, function(v) sprintf("/t/1093/n3/17/v/151,284,285/p/%s/c12716/115233,115234,115235/c12529/118225", paste(v, collapse = ",")), "")
    um_fra <- vapply(bl_m, function(v) sprintf("/t/1094/n3/17/v/151,284,285/p/%s/c12716/115233,115234,115235/c12529/118225", paste(v, collapse = ",")), "")

    rm_bov <- fetch_sidra_lote_paralelo(um_bov, 3)
    rm_sui <- fetch_sidra_lote_paralelo(um_sui, 3)
    rm_fra <- fetch_sidra_lote_paralelo(um_fra, 3)

    prep_abate_m <- function(dt_in, especie_nm, tem_cat_bov = FALSE) {
      if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
      col_ref_cod <- names(dt_in)[grepl("Refer.*ncia.*C.*digo", names(dt_in))][1]
      col_cat <- if (tem_cat_bov) names(dt_in)[grepl("Tipo de rebanho bovino", names(dt_in)) & !grepl("C.*digo", names(dt_in))][1] else NA_character_
      dt_in[, `:=`(
        Trimestre_Cod = as.character(`Trimestre (Código)`),
        Trimestre_Num = as.integer(substr(`Trimestre (Código)`, 6, 6)),
        Ref_Cod = as.character(get(col_ref_cod)),
        Especie = especie_nm,
        Categoria_Animal = if (!is.na(col_cat)) as.character(get(col_cat)) else "Total",
        Var_Cod = as.character(`Variável (Código)`)
      )]
      pw <- dcast(dt_in, Trimestre_Cod + Trimestre_Num + Ref_Cod + Especie + Categoria_Animal ~ Var_Cod,
                  value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("151" = "Informantes_Unid", "284" = "Animais_Abatidos_Cabecas", "285" = "Peso_Carcacas_Kg")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pw)) setnames(pw, vc, mapa_v[[vc]]) else pw[, (mapa_v[[vc]]) := NA_real_]
      }
      pw[, Peso_Carcacas_Ton := round(Peso_Carcacas_Kg / 1000, 2)]
      conv <- sidra_trim_ref_para_mes(pw$Trimestre_Cod, pw$Ref_Cod)
      pw[, `:=`(Ano = conv$Ano, Mes = conv$Mes, Mes_Codigo = conv$Mes_Codigo, Mes_Nome = conv$Mes_Nome)]
      cols <- c("Mes_Codigo", "Ano", "Mes", "Mes_Nome", "Trimestre_Cod", "Trimestre_Num", "Especie", "Categoria_Animal",
                "Informantes_Unid", "Animais_Abatidos_Cabecas", "Peso_Carcacas_Kg", "Peso_Carcacas_Ton")
      pw[!is.na(Mes), ..cols]
    }

    men_novo <- rbindlist(list(
      prep_abate_m(rm_bov, "Bovinos", TRUE),
      prep_abate_m(rm_sui, "Suínos", FALSE),
      prep_abate_m(rm_fra, "Frangos", FALSE)
    ), use.names = TRUE, fill = TRUE)
    men_final <- if (nrow(men_final) > 0) unique(rbindlist(list(men_final, men_novo), use.names = TRUE, fill = TRUE),
                                                by = c("Mes_Codigo", "Especie", "Categoria_Animal"), fromLast = TRUE) else men_novo
    setorder(men_final, Mes_Codigo, Especie, Categoria_Animal)
  }

  dic <- data.frame(
    Coluna = c("Trimestre_Cod", "Ano", "Trimestre_Num", "Trimestre_Nome", "Especie", "Categoria_Animal", "Tipo_Inspecao", "Informantes_Unid", "Animais_Abatidos_Cabecas", "Peso_Carcacas_Kg", "Peso_Carcacas_Ton"),
    Descricao = c("Código SIDRA do trimestre (AAAATT)", "Ano civil", "Trimestre (1 a 4)", "Rótulo do trimestre", "Espécie abatida (Bovinos, Suínos ou Frangos)", "Categoria do rebanho (Bois, Vacas, Novilhos, Novilhas ou Total)", "Esfera de inspeção sanitária (Total, Federal, Estadual, Municipal)", "Frigoríficos/abatedouros informantes", "Número de cabeças abatidas no trimestre", "Peso total das carcaças produzidas em kg", "Peso total das carcaças convertido em toneladas"),
    Unidade = c("AAAATT", "Ano", "Trimestre", "Texto", "Texto", "Texto", "Texto", "Estabelecimentos", "Cabeças", "Quilogramas (kg)", "Toneladas (t)"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "abate",
      sigla = "ABATE",
      nome_completo = "Pesquisa Trimestral do Abate de Animais",
      instituicao = "IBGE — SIDRA (Tabelas 1092, 1093 e 1094)",
      periodicidade = "Trimestral (com abertura mensal)",
      abrangencia = "Estadual (Tocantins — sigilo industrial de frigoríficos impede abertura municipal pelo IBGE)",
      nota_municipal = "O IBGE divulga as Pesquisas Trimestrais do Abate exclusivamente em nível de Unidade da Federação para resguardar o sigilo estatístico individual dos frigoríficos inspecionados.",
      primeiro_periodo = est_final$Trimestre_Nome[1],
      ultimo_periodo = tail(est_final$Trimestre_Nome, 1),
      ultimo_codigo = tail(est_final$Trimestre_Cod, 1),
      total_registros_est = nrow(est_final),
      total_registros_mun = 0L,
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    mensal = if (nrow(men_final) > 0) as.data.frame(men_final) else NULL,
    municipal = NULL
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[ABATE] Salvo '%s' (%s a %s | %d tri | %d linhas mensais).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(men_final)))
  out
}

# ==============================================================================
# 6B. POG — PRODUÇÃO DE OVOS DE GALINHA (SIDRA 7524 — substitui a antiga 915)
# ==============================================================================
extrair_pog_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/pog_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_trim <- obter_periodos_sidra("7524")
  if (length(todos_trim) == 0) todos_trim <- "202603"
  migrou_7524 <- is.null(cache) || !grepl("7524", as.character(cache$metadados$instituicao)) || is.null(cache$mensal)
  ult_salvo <- if (!migrou_7524 && !is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  trim_novos <- todos_trim[as.integer(todos_trim) > as.integer(ult_salvo)]

  if (length(trim_novos) == 0 && !migrou_7524 && !is.null(cache)) {
    cat(sprintf("[POG 7524] Acervo já atualizado até %s (%d meses em $mensal).\n", ult_salvo, nrow(cache$mensal)))
    return(cache)
  }

  cat(sprintf("[POG 7524] Extraindo %d trimestre(s) (%s a %s) — Tabela 7524 (Trimestral + Mensal)...\n",
              length(trim_novos), trim_novos[1], tail(trim_novos, 1)))

  bl_t <- agrupar_periodos_blocos(trim_novos, 30)
  urls <- vapply(bl_t, function(v) sprintf("/t/7524/n3/17/v/151,1988,29/p/%s/c12716/all/c1835/all", paste(v, collapse = ",")), "")
  raw <- fetch_sidra_lote_paralelo(urls, 3)

  est_novo <- data.table()
  men_novo <- data.table()
  if (!is.null(raw) && nrow(raw) > 0) {
    col_ref_cod <- names(raw)[grepl("Refer.*ncia.*C.*digo", names(raw))][1]
    col_fin     <- names(raw)[grepl("Finalidade", names(raw)) & !grepl("C.*digo", names(raw))][1]
    raw[, `:=`(
      Trimestre_Cod  = as.character(`Trimestre (Código)`),
      Trimestre_Nome = as.character(`Trimestre`),
      Ano            = as.integer(substr(`Trimestre (Código)`, 1, 4)),
      Trimestre_Num  = as.integer(substr(`Trimestre (Código)`, 6, 6)),
      Ref_Cod        = as.character(get(col_ref_cod)),
      Finalidade     = as.character(get(col_fin)),
      Var_Cod        = as.character(`Variável (Código)`)
    )]

    # Trimestral (Ref_Cod == 115236)
    raw_tri <- raw[Ref_Cod == "115236"]
    if (nrow(raw_tri) > 0) {
      raw_tot <- raw_tri[Finalidade == "Total"]
      pw <- dcast(raw_tot, Trimestre_Cod + Ano + Trimestre_Num + Trimestre_Nome ~ Var_Cod,
                  value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("151" = "Informantes_Unid", "1988" = "Galinhas_Poedeiras_Cabecas", "29" = "Ovos_Total_Mil_Dz")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pw)) setnames(pw, vc, mapa_v[[vc]]) else pw[, (mapa_v[[vc]]) := NA_real_]
      }
      # Consumo & Incubação (caso não sejam X no Tocantins em períodos futuros)
      ov_con <- raw_tri[Var_Cod == "29" & Finalidade == "Consumo", .(Trimestre_Cod, Ovos_Consumo_Mil_Dz = Valor_Num)]
      ov_inc <- raw_tri[Var_Cod == "29" & grepl("Incuba", Finalidade), .(Trimestre_Cod, Ovos_Incubacao_Mil_Dz = Valor_Num)]
      pw <- merge(pw, unique(ov_con, by = "Trimestre_Cod"), by = "Trimestre_Cod", all.x = TRUE)
      pw <- merge(pw, unique(ov_inc, by = "Trimestre_Cod"), by = "Trimestre_Cod", all.x = TRUE)
      pw[, Ovos_Total_Mi_Dz := round(Ovos_Total_Mil_Dz / 1000, 3)]
      cols <- c("Trimestre_Cod", "Ano", "Trimestre_Num", "Trimestre_Nome",
                "Informantes_Unid", "Galinhas_Poedeiras_Cabecas",
                "Ovos_Total_Mil_Dz", "Ovos_Consumo_Mil_Dz", "Ovos_Incubacao_Mil_Dz", "Ovos_Total_Mi_Dz")
      est_novo <- pw[!is.na(Ovos_Total_Mil_Dz) | !is.na(Galinhas_Poedeiras_Cabecas), ..cols]
    }

    # Mensal (Ref_Cod em 115233, 115234, 115235, Finalidade Total)
    raw_m <- raw[Ref_Cod %in% c("115233", "115234", "115235") & Finalidade == "Total"]
    if (nrow(raw_m) > 0) {
      pwm <- dcast(raw_m, Trimestre_Cod + Trimestre_Num + Ref_Cod ~ Var_Cod,
                   value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
      mapa_v <- c("151" = "Informantes_Unid", "1988" = "Galinhas_Poedeiras_Cabecas", "29" = "Ovos_Total_Mil_Dz")
      for (vc in names(mapa_v)) {
        if (vc %in% names(pwm)) setnames(pwm, vc, mapa_v[[vc]]) else pwm[, (mapa_v[[vc]]) := NA_real_]
      }
      conv <- sidra_trim_ref_para_mes(pwm$Trimestre_Cod, pwm$Ref_Cod)
      pwm[, `:=`(Ano = conv$Ano, Mes = conv$Mes, Mes_Codigo = conv$Mes_Codigo, Mes_Nome = conv$Mes_Nome)]
      pwm[, Ovos_Total_Mi_Dz := round(Ovos_Total_Mil_Dz / 1000, 3)]
      cols_m <- c("Mes_Codigo", "Ano", "Mes", "Mes_Nome", "Trimestre_Cod", "Trimestre_Num",
                  "Informantes_Unid", "Galinhas_Poedeiras_Cabecas", "Ovos_Total_Mil_Dz", "Ovos_Total_Mi_Dz")
      men_novo <- pwm[!is.na(Mes) & (!is.na(Ovos_Total_Mil_Dz) | !is.na(Galinhas_Poedeiras_Cabecas)), ..cols_m]
    }
  }

  est_final <- if (!migrou_7524 && !is.null(cache)) unique(rbindlist(list(as.data.table(cache$estadual), est_novo), use.names = TRUE, fill = TRUE), by = "Trimestre_Cod", fromLast = TRUE) else est_novo
  men_final <- if (!migrou_7524 && !is.null(cache) && !is.null(cache$mensal)) unique(rbindlist(list(as.data.table(cache$mensal), men_novo), use.names = TRUE, fill = TRUE), by = "Mes_Codigo", fromLast = TRUE) else men_novo
  setorder(est_final, Trimestre_Cod)
  if (nrow(men_final) > 0) setorder(men_final, Mes_Codigo)

  dic <- data.frame(
    Coluna = c("Trimestre_Cod", "Ano", "Trimestre_Num", "Trimestre_Nome", "Informantes_Unid", "Galinhas_Poedeiras_Cabecas", "Ovos_Total_Mil_Dz", "Ovos_Consumo_Mil_Dz", "Ovos_Incubacao_Mil_Dz", "Ovos_Total_Mi_Dz"),
    Descricao = c("Código SIDRA do trimestre (AAAATT)", "Ano civil", "Trimestre (1 a 4)", "Rótulo oficial do trimestre", "Número de granjas/estabelecimentos informantes (10.000 ou mais galinhas poedeiras)", "Efetivo de galinhas poedeiras nos estabelecimentos informantes", "Quantidade total de ovos de galinha produzidos no trimestre", "Quantidade de ovos produzidos destinados ao consumo", "Quantidade de ovos produzidos destinados à incubação", "Quantidade total de ovos produzidos convertida em milhões de dúzias"),
    Unidade = c("AAAATT", "Ano", "Trimestre", "Texto", "Estabelecimentos", "Cabeças", "Mil dúzias", "Mil dúzias", "Mil dúzias", "Milhões de dúzias"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "pog",
      sigla = "POG",
      nome_completo = "Produção de Ovos de Galinha",
      instituicao = "IBGE — SIDRA (Tabela 7524)",
      periodicidade = "Trimestral (com abertura mensal)",
      abrangencia = "Estadual (Tocantins — granjas comerciais com 10.000 ou mais galinhas poedeiras)",
      nota_municipal = "A Pesquisa Trimestral de Produção de Ovos de Galinha (POG) é divulgada pelo IBGE apenas por Unidade da Federação em razão de sigilo estatístico de estabelecimentos avícolas.",
      primeiro_periodo = est_final$Trimestre_Nome[1],
      ultimo_periodo = tail(est_final$Trimestre_Nome, 1),
      ultimo_codigo = tail(est_final$Trimestre_Cod, 1),
      total_registros_est = nrow(est_final),
      total_registros_mun = 0L,
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    mensal = if (nrow(men_final) > 0) as.data.frame(men_final) else NULL,
    municipal = NULL
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[POG 7524] Salvo '%s' (%s a %s | %d tri | %d meses).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(men_final)))
  out
}

# ==============================================================================
# 7. PEVS — PRODUÇÃO DA EXTRAÇÃO VEGETAL E DA SILVICULTURA (SIDRA 289, 291, 5930)
# ==============================================================================
extrair_pevs_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/pevs_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  todos_anos <- obter_periodos_sidra("289")
  anos_to <- todos_anos[as.integer(todos_anos) >= 1989L]
  if (length(anos_to) == 0) anos_to <- as.character(1989:2025)

  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0"
  anos_novos <- anos_to[as.integer(anos_to) > as.integer(ult_salvo)]

  if (length(anos_novos) == 0 && !is.null(cache)) {
    cat(sprintf("[PEVS] Acervo já atualizado até %s.\n", ult_salvo))
    return(cache)
  }

  cat(sprintf("[PEVS] Extraindo %d ano(s) novos (%s a %s) — Extração Vegetal, Silvicultura e Área Florestal...\n",
              length(anos_novos), anos_novos[1], tail(anos_novos, 1)))

  bl3 <- agrupar_periodos_blocos(anos_novos, 3)
  bl6 <- agrupar_periodos_blocos(anos_novos, 6)
  anos_area <- anos_novos[as.integer(anos_novos) >= 2013L]

  r_ext_uf  <- fetch_sidra_dt(sprintf("/t/289/n3/17/v/144,145/p/%s/c193/all", paste(anos_novos, collapse = ",")))
  r_sil_uf  <- fetch_sidra_dt(sprintf("/t/291/n3/17/v/142,143/p/%s/c194/all", paste(anos_novos, collapse = ",")))
  r_are_uf  <- if (length(anos_area) > 0) fetch_sidra_dt(sprintf("/t/5930/n3/17/v/6549/p/%s/c734/all", paste(anos_area, collapse = ","))) else data.table()

  r_ext_mun <- fetch_sidra_lote_paralelo(vapply(bl3, function(v) sprintf("/t/289/n6/in%%20n3%%2017/v/144,145/p/%s/c193/all", paste(v, collapse = ",")), ""), 4)
  r_sil_mun <- fetch_sidra_lote_paralelo(vapply(bl6, function(v) sprintf("/t/291/n6/in%%20n3%%2017/v/142,143/p/%s/c194/all", paste(v, collapse = ",")), ""), 4)
  r_are_mun <- if (length(anos_area) > 0) fetch_sidra_dt(sprintf("/t/5930/n6/in%%20n3%%2017/v/6549/p/%s/c734/all", paste(anos_area, collapse = ","))) else data.table()

  prep_pevs_pv <- function(dt_in, col_prod, segmento_nm, cod_q, cod_v, mun = FALSE) {
    if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
    d <- copy(dt_in)
    d[, `:=`(Ano = as.integer(`Ano (Código)`), Produto = limpar_produto_sidra(get(col_prod)), Var_Cod = as.character(`Variável (Código)`))]
    un_map <- unique(d[Var_Cod == cod_q, .(Produto, Unidade_Qtd = `Unidade de Medida`)], by = "Produto")
    if (mun) {
      d[, `:=`(Cod_IBGE = as.character(`Município (Código)`), Municipio = limpar_nome_mun(`Município`))]
      pw <- dcast(d, Ano + Cod_IBGE + Municipio + Produto ~ Var_Cod, value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
    } else {
      pw <- dcast(d, Ano + Produto ~ Var_Cod, value.var = "Valor_Num", fun.aggregate = function(x) if (length(x) > 0) x[1] else NA_real_)
    }
    if (cod_q %in% names(pw)) setnames(pw, cod_q, "Quantidade") else pw[, Quantidade := NA_real_]
    if (cod_v %in% names(pw)) setnames(pw, cod_v, "Valor_Mil_RS") else pw[, Valor_Mil_RS := NA_real_]
    pw <- merge(pw, un_map, by = "Produto", all.x = TRUE)
    pw[, `:=`(Segmento = segmento_nm, Unidade = fifelse(is.na(Unidade_Qtd) | !nzchar(Unidade_Qtd), "Unidade", Unidade_Qtd))]
    cols <- if (mun) c("Ano", "Cod_IBGE", "Municipio", "Segmento", "Produto", "Unidade", "Quantidade", "Valor_Mil_RS") else c("Ano", "Segmento", "Produto", "Unidade", "Quantidade", "Valor_Mil_RS")
    pw[, ..cols]
  }

  prep_pevs_area <- function(dt_in, mun = FALSE) {
    if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
    col_esp <- names(dt_in)[grepl("Esp.*cie florestal", names(dt_in)) & !grepl("C.*digo", names(dt_in))][1]
    d <- copy(dt_in)
    d[, `:=`(Ano = as.integer(`Ano (Código)`), Segmento = "Área de Silvicultura",
             Produto = limpar_produto_sidra(get(col_esp)), Unidade = "Hectares (ha)",
             Quantidade = Valor_Num, Valor_Mil_RS = NA_real_)]
    if (mun) d[, `:=`(Cod_IBGE = as.character(`Município (Código)`), Municipio = limpar_nome_mun(`Município`))]
    cols <- if (mun) c("Ano", "Cod_IBGE", "Municipio", "Segmento", "Produto", "Unidade", "Quantidade", "Valor_Mil_RS") else c("Ano", "Segmento", "Produto", "Unidade", "Quantidade", "Valor_Mil_RS")
    d[, ..cols]
  }

  uf_novo <- rbindlist(list(
    prep_pevs_pv(r_ext_uf, "Tipo de produto extrativo", "Extração Vegetal", "144", "145", FALSE),
    prep_pevs_pv(r_sil_uf, "Tipo de produto da silvicultura", "Silvicultura", "142", "143", FALSE),
    prep_pevs_area(r_are_uf, FALSE)
  ), use.names = TRUE, fill = TRUE)

  mun_novo <- rbindlist(list(
    prep_pevs_pv(r_ext_mun, "Tipo de produto extrativo", "Extração Vegetal", "144", "145", TRUE),
    prep_pevs_pv(r_sil_mun, "Tipo de produto da silvicultura", "Silvicultura", "142", "143", TRUE),
    prep_pevs_area(r_are_mun, TRUE)
  ), use.names = TRUE, fill = TRUE)

  est_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$estadual), uf_novo), use.names = TRUE, fill = TRUE), by = c("Ano", "Segmento", "Produto"), fromLast = TRUE) else uf_novo
  mun_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$municipal), mun_novo), use.names = TRUE, fill = TRUE), by = c("Ano", "Cod_IBGE", "Segmento", "Produto"), fromLast = TRUE) else mun_novo
  setorder(est_final, Ano, Segmento, Produto)
  setorder(mun_final, Ano, Municipio, Segmento, Produto)

  dic <- data.frame(
    Coluna = c("Ano", "Cod_IBGE", "Municipio", "Segmento", "Produto", "Unidade", "Quantidade", "Valor_Mil_RS"),
    Descricao = c("Ano civil de referência", "Código IBGE do município (7 dígitos)", "Município do Tocantins", "Segmento florestal (Extração Vegetal, Silvicultura ou Área de Silvicultura)", "Produto florestal/extrativo ou espécie plantada", "Unidade física (t, m³, milheiros ou ha)", "Volume físico extraído/produzido ou área existente em 31/12", "Valor bruto da produção (Extração Vegetal e Silvicultura)"),
    Unidade = c("Ano", "Código", "Texto", "Texto", "Texto", "t / m³ / ha", "Quantidade física", "Mil Reais (Mil R$)"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "pevs",
      sigla = "PEVS",
      nome_completo = "Produção da Extração Vegetal e da Silvicultura",
      instituicao = "IBGE — SIDRA (Tabelas 289, 291 e 5930)",
      periodicidade = "Anual",
      abrangencia = "Estadual (Tocantins) e Municipal (139 municípios)",
      primeiro_periodo = as.character(min(est_final$Ano, na.rm = TRUE)),
      ultimo_periodo = as.character(max(est_final$Ano, na.rm = TRUE)),
      ultimo_codigo = as.character(max(est_final$Ano, na.rm = TRUE)),
      total_registros_est = nrow(est_final),
      total_registros_mun = nrow(mun_final),
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    municipal = as.data.frame(mun_final)
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[PEVS] Salvo '%s' (%s–%s | Est: %d | Mun: %d).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(mun_final)))
  out
}

# ==============================================================================
# 8. COMEX STAT — COMÉRCIO EXTERIOR DO AGRONEGÓCIO DO TOCANTINS (MDIC, 1997+)
# ==============================================================================
classificar_sh4_agro <- function(sh4_vec) {
  sh4 <- sprintf("%04d", suppressWarnings(as.integer(trimws(as.character(sh4_vec)))))
  cap <- suppressWarnings(as.integer(substr(sh4, 1, 2)))

  eh_prod_agro <- (!is.na(cap) & cap >= 1L & cap <= 24L) |
                  (!is.na(cap) & cap %in% c(41L, 44L, 45L, 46L, 47L)) |
                  (sh4 %in% c("3301", "3501", "3502", "3503", "3504", "3505", "3826",
                              "4001", "4301", "5001", "5002", "5003", "5101", "5102",
                              "5103", "5104", "5105", "5201", "5202", "5203", "5301",
                              "5302", "5303", "5304", "5305"))
  eh_insumo_agro <- (!is.na(cap) & cap == 31L) |
                    (sh4 %in% c("3808", "8432", "8433", "8434", "8436", "8437", "8701"))

  fifelse(eh_prod_agro, "Produto do Agronegócio",
  fifelse(eh_insumo_agro, "Insumo / Máquina Agropecuária", NA_character_))
}

post_comex_mdic <- function(body_list, endpoint = "https://api-comexstat.mdic.gov.br/general?language=pt", pause_sec = 4.5) {
  for (tent in 1:4) {
    Sys.sleep(pause_sec)
    res <- tryCatch({
      h <- curl::new_handle(ssl_verifypeer = FALSE, timeout = 90,
                            useragent = "Mozilla/5.0 (LN-Agro-Comex/2.0)")
      curl::handle_setheaders(h, "Content-Type" = "application/json", "Accept" = "application/json")
      curl::handle_setopt(h, postfields = jsonlite::toJSON(body_list, auto_unbox = TRUE))
      r <- curl::curl_fetch_memory(endpoint, handle = h)
      if (r$status_code == 200 && length(r$content) > 0) {
        txt <- rawToChar(r$content)
        Encoding(txt) <- "UTF-8"
        j <- jsonlite::fromJSON(txt)
        if (!is.null(j$data$list) && is.data.frame(j$data$list)) as.data.table(j$data$list) else data.table()
      } else if (r$status_code == 429) {
        Sys.sleep(10 * tent)
        NULL
      } else {
        NULL
      }
    }, error = function(e) NULL)
    if (!is.null(res)) return(res)
  }
  data.table()
}

extrair_comex_agro_historico <- function(forcar = FALSE) {
  arq <- "banco_dados/rds/comex_agro_tocantins.rds"
  cache <- if (!forcar && file.exists(arq)) readRDS(arq) else NULL

  # Verifica última competência disponível no MDIC
  txt_upd <- http_get_utf8("https://api-comexstat.mdic.gov.br/general/dates/updated", timeout_sec = 15)
  info_upd <- if (!is.null(txt_upd)) tryCatch(jsonlite::fromJSON(txt_upd)$data, error = function(e) NULL) else NULL
  ym_remoto <- if (!is.null(info_upd$year) && !is.null(info_upd$monthNumber)) {
    sprintf("%s-%02d", info_upd$year, as.integer(info_upd$monthNumber))
  } else {
    # Fallback do cache existente em dados/comex_stat_cache.rds
    cx_loc <- if (file.exists("dados/comex_stat_cache.rds")) readRDS("dados/comex_stat_cache.rds") else NULL
    if (!is.null(cx_loc$info)) sprintf("%s-%02d", cx_loc$info$year, as.integer(cx_loc$info$monthNumber)) else "2026-10"
  }

  ult_salvo <- if (!is.null(cache)) as.character(cache$metadados$ultimo_codigo) else "0000-00"
  if (identical(ult_salvo, ym_remoto) && !is.null(cache)) {
    cat(sprintf("[COMEX AGRO] Acervo já atualizado até %s.\n", ym_remoto))
    return(cache)
  }

  ano_remoto <- as.integer(substr(ym_remoto, 1, 4))
  cx_recente <- if (file.exists("dados/comex_stat_cache.rds")) readRDS("dados/comex_stat_cache.rds") else NULL

  if (is.null(cache)) {
    cat(sprintf("[COMEX AGRO] Carga histórica inicial 1997 a %s (Estadual e Municipal TO)...\n", ym_remoto))
    # Reaproveita 2025-2026 já em cache local e busca 1997-2024 em janelas amplas
    jan_hist <- list(c("1997-01", "2008-12"), c("2009-01", "2017-12"), c("2018-01", "2024-12"))
    if (is.null(cx_recente)) jan_hist[[4]] <- c("2025-01", ym_remoto)

    l_exp_uf <- list(); l_imp_uf <- list(); l_exp_mun <- list(); l_imp_mun <- list()
    for (idx in seq_along(jan_hist)) {
      p_from <- jan_hist[[idx]][1]; p_to <- jan_hist[[idx]][2]
      cat(sprintf("   -> Comex Stat janela %s a %s...\n", p_from, p_to))
      l_exp_uf[[idx]] <- post_comex_mdic(list(
        flow = "export", monthDetail = TRUE, period = list(from = p_from, to = p_to),
        filters = list(list(filter = "state", values = list(17))),
        details = list("heading", "country"), metrics = list("metricFOB", "metricKG")
      ))
      l_imp_uf[[idx]] <- post_comex_mdic(list(
        flow = "import", monthDetail = TRUE, period = list(from = p_from, to = p_to),
        filters = list(list(filter = "state", values = list(17))),
        details = list("heading", "country"), metrics = list("metricFOB", "metricKG")
      ))
      l_exp_mun[[idx]] <- post_comex_mdic(list(
        flow = "export", monthDetail = TRUE, period = list(from = p_from, to = p_to),
        filters = list(list(filter = "state", values = list(17))),
        details = list("city", "country", "heading"), metrics = list("metricFOB", "metricKG")
      ), endpoint = "https://api-comexstat.mdic.gov.br/cities?language=pt")
      l_imp_mun[[idx]] <- post_comex_mdic(list(
        flow = "import", monthDetail = TRUE, period = list(from = p_from, to = p_to),
        filters = list(list(filter = "state", values = list(17))),
        details = list("city", "country", "heading"), metrics = list("metricFOB", "metricKG")
      ), endpoint = "https://api-comexstat.mdic.gov.br/cities?language=pt")
    }
    if (!is.null(cx_recente)) {
      if (!is.null(cx_recente$to_exp)) l_exp_uf[[length(l_exp_uf) + 1]] <- as.data.table(cx_recente$to_exp)
      if (!is.null(cx_recente$to_imp)) l_imp_uf[[length(l_imp_uf) + 1]] <- as.data.table(cx_recente$to_imp)
      if (!is.null(cx_recente$to_mun_exp)) l_exp_mun[[length(l_exp_mun) + 1]] <- as.data.table(cx_recente$to_mun_exp)
      if (!is.null(cx_recente$to_mun_imp)) l_imp_mun[[length(l_imp_mun) + 1]] <- as.data.table(cx_recente$to_mun_imp)
    }
    raw_eu <- rbindlist(l_exp_uf, use.names = TRUE, fill = TRUE)
    raw_iu <- rbindlist(l_imp_uf, use.names = TRUE, fill = TRUE)
    raw_em <- rbindlist(l_exp_mun, use.names = TRUE, fill = TRUE)
    raw_im <- rbindlist(l_imp_mun, use.names = TRUE, fill = TRUE)
  } else {
    # Incremental: busca apenas do ano do último registro salvo até ym_remoto
    p_from <- paste0(substr(ult_salvo, 1, 4), "-01")
    cat(sprintf("[COMEX AGRO] Atualização incremental de %s até %s...\n", p_from, ym_remoto))
    raw_eu <- post_comex_mdic(list(
      flow = "export", monthDetail = TRUE, period = list(from = p_from, to = ym_remoto),
      filters = list(list(filter = "state", values = list(17))),
      details = list("heading", "country"), metrics = list("metricFOB", "metricKG")
    ))
    raw_iu <- post_comex_mdic(list(
      flow = "import", monthDetail = TRUE, period = list(from = p_from, to = ym_remoto),
      filters = list(list(filter = "state", values = list(17))),
      details = list("heading", "country"), metrics = list("metricFOB", "metricKG")
    ))
    raw_em <- post_comex_mdic(list(
      flow = "export", monthDetail = TRUE, period = list(from = p_from, to = ym_remoto),
      filters = list(list(filter = "state", values = list(17))),
      details = list("city", "country", "heading"), metrics = list("metricFOB", "metricKG")
    ), endpoint = "https://api-comexstat.mdic.gov.br/cities?language=pt")
    raw_im <- post_comex_mdic(list(
      flow = "import", monthDetail = TRUE, period = list(from = p_from, to = ym_remoto),
      filters = list(list(filter = "state", values = list(17))),
      details = list("city", "country", "heading"), metrics = list("metricFOB", "metricKG")
    ), endpoint = "https://api-comexstat.mdic.gov.br/cities?language=pt")
  }

  padronizar_cx <- function(dt_in, fluxo_nm, mun = FALSE) {
    if (is.null(dt_in) || nrow(dt_in) == 0) return(data.table())
    d <- copy(dt_in)
    d[, Categoria_Agro := classificar_sh4_agro(headingCode)]
    d <- d[!is.na(Categoria_Agro)]
    d[, `:=`(
      Ano = as.integer(year),
      Mes = as.integer(monthNumber),
      Competencia = sprintf("%s-%02d", year, as.integer(monthNumber)),
      Fluxo = fluxo_nm,
      SH4 = sprintf("%04d", suppressWarnings(as.integer(headingCode))),
      Produto_SH4 = trimws(sub("^[0-9]{4}\\s*[-–:]?\\s*", "", as.character(heading))),
      Pais = as.character(country),
      Valor_FOB_USD = suppressWarnings(as.numeric(metricFOB)),
      Peso_Liquido_Kg = suppressWarnings(as.numeric(metricKG))
    )]
    d <- d[!is.na(Valor_FOB_USD) & Valor_FOB_USD > 0]
    d[, Peso_Liquido_Ton := round(Peso_Liquido_Kg / 1000, 3)]
    if (mun) {
      col_city <- intersect(c("noMunMinsgUf", "city"), names(d))[1]
      d[, Municipio := limpar_nome_mun(get(col_city))]
      cols <- c("Competencia", "Ano", "Mes", "Fluxo", "Categoria_Agro", "Municipio", "SH4", "Produto_SH4", "Pais", "Valor_FOB_USD", "Peso_Liquido_Kg", "Peso_Liquido_Ton")
    } else {
      cols <- c("Competencia", "Ano", "Mes", "Fluxo", "Categoria_Agro", "SH4", "Produto_SH4", "Pais", "Valor_FOB_USD", "Peso_Liquido_Kg", "Peso_Liquido_Ton")
    }
    d[, ..cols]
  }

  uf_novo <- rbindlist(list(padronizar_cx(raw_eu, "Exportação", FALSE), padronizar_cx(raw_iu, "Importação", FALSE)), use.names = TRUE, fill = TRUE)
  mun_novo <- rbindlist(list(padronizar_cx(raw_em, "Exportação", TRUE), padronizar_cx(raw_im, "Importação", TRUE)), use.names = TRUE, fill = TRUE)

  # Também guarda o total mensal geral do Estado (Agro vs Não-Agro) para calcular participação do Agro no Total TO!
  calc_totais_uf <- function(dt_e, dt_i) {
    le <- if (!is.null(dt_e) && nrow(dt_e) > 0) dt_e[, .(Exp_Total_TO_USD = sum(as.numeric(metricFOB), na.rm = TRUE)), by = .(Ano = as.integer(year), Mes = as.integer(monthNumber))] else data.table()
    li <- if (!is.null(dt_i) && nrow(dt_i) > 0) dt_i[, .(Imp_Total_TO_USD = sum(as.numeric(metricFOB), na.rm = TRUE)), by = .(Ano = as.integer(year), Mes = as.integer(monthNumber))] else data.table()
    merge(le, li, by = c("Ano", "Mes"), all = TRUE)
  }
  tot_novo <- calc_totais_uf(raw_eu, raw_iu)

  est_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$estadual), uf_novo), use.names = TRUE, fill = TRUE), by = c("Competencia", "Fluxo", "SH4", "Pais"), fromLast = TRUE) else uf_novo
  mun_final <- if (!is.null(cache)) unique(rbindlist(list(as.data.table(cache$municipal), mun_novo), use.names = TRUE, fill = TRUE), by = c("Competencia", "Fluxo", "Municipio", "SH4", "Pais"), fromLast = TRUE) else mun_novo
  tot_final <- if (!is.null(cache) && !is.null(cache$totais_uf_geral)) unique(rbindlist(list(as.data.table(cache$totais_uf_geral), tot_novo), use.names = TRUE, fill = TRUE), by = c("Ano", "Mes"), fromLast = TRUE) else tot_novo

  setorder(est_final, Competencia, Fluxo, -Valor_FOB_USD)
  setorder(mun_final, Competencia, Fluxo, Municipio, -Valor_FOB_USD)

  dic <- data.frame(
    Coluna = c("Competencia", "Ano", "Mes", "Fluxo", "Categoria_Agro", "Municipio", "SH4", "Produto_SH4", "Pais", "Valor_FOB_USD", "Peso_Liquido_Kg", "Peso_Liquido_Ton"),
    Descricao = c("Ano e mês do embarque/desembaraço (AAAA-MM)", "Ano calendário", "Mês numérico (1–12)", "Direção comercial (Exportação ou Importação)", "Classificação setorial (Produto do Agronegócio ou Insumo / Máquina Agropecuária)", "Município exportador/importador no Tocantins", "Posição Sistema Harmonizado de 4 dígitos (SH4)", "Descrição oficial da posição SH4", "País de destino (exportação) ou origem (importação)", "Valor comercializado Free on Board em Dólares (US$ FOB)", "Quilograma líquido movimentado", "Massa líquida convertida em toneladas"),
    Unidade = c("AAAA-MM", "Ano", "Mês", "Texto", "Texto", "Texto", "Código SH4", "Texto", "Texto", "US$ FOB", "kg", "Toneladas (t)"),
    stringsAsFactors = FALSE
  )

  out <- list(
    metadados = list(
      id = "comex_agro",
      sigla = "Comex Stat",
      nome_completo = "Estatísticas de Comércio Exterior do Agronegócio",
      instituicao = "MDIC — Secretaria de Comércio Exterior (Comex Stat)",
      periodicidade = "Mensal",
      abrangencia = "Estadual (Tocantins) e Municipal (municípios exportadores/importadores)",
      primeiro_periodo = est_final$Competencia[1],
      ultimo_periodo = tail(est_final$Competencia, 1),
      ultimo_codigo = ym_remoto,
      total_registros_est = nrow(est_final),
      total_registros_mun = nrow(mun_final),
      atualizado_em = as.character(Sys.Date())
    ),
    dicionario = dic,
    estadual = as.data.frame(est_final),
    municipal = as.data.frame(mun_final),
    totais_uf_geral = as.data.frame(tot_final)
  )
  saveRDS(out, arq, compress = "xz")
  cat(sprintf("[COMEX AGRO] Salvo '%s' (%s a %s | Est: %d | Mun: %d).\n",
              arq, out$metadados$primeiro_periodo, out$metadados$ultimo_periodo, nrow(est_final), nrow(mun_final)))
  out
}

# ==============================================================================
# EXECUÇÃO MESTRA INCREMENTAL DAS 9 PESQUISAS
# ==============================================================================
executar_extracao_banco_agro <- function(forcar = FALSE) {
  cat("======================================================================\n")
  cat(" EXTRATOR INCREMENTAL — ACERVO HISTÓRICO DAS 9 PESQUISAS AGRO (Lastro Norte)\n")
  cat("======================================================================\n")
  res <- list(
    pam        = extrair_pam_historico(forcar),
    ppm        = extrair_ppm_historico(forcar),
    lspa       = extrair_lspa_historico(forcar),
    conab      = extrair_conab_historico(forcar),
    ptl        = extrair_ptl_historico(forcar),
    abate      = extrair_abate_historico(forcar),
    pog        = extrair_pog_historico(forcar),
    pevs       = extrair_pevs_historico(forcar),
    comex_agro = extrair_comex_agro_historico(forcar)
  )
  cat("======================================================================\n")
  cat(" ACERVO CONCLUÍDO COM SUCESSO!\n")
  cat("======================================================================\n")
  invisible(res)
}

if (sys.nframe() == 0L) {
  executar_extracao_banco_agro(forcar = FALSE)
}
