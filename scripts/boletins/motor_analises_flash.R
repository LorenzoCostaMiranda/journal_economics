# ==============================================================================
# LASTRO NORTE — MOTOR DUPLO DE ANÁLISES DOS BOLETINS FLASH (7 PESQUISAS)
# 1. Análise Padrão (Rasa / Aberta): leitura factual dos níveis e variações
# 2. Pré-Análise do Analista (Profunda / Borrada no Gratuito): priorização automática
#    dos sinais econômicos e agronômicos mais urgentes/marcantes do período
# ==============================================================================

fmt_br_dec <- function(x, casas = 1L) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !is.finite(x)) return("--")
  formatC(round(x, casas), format = "f", digits = casas, decimal.mark = ",", big.mark = ".")
}

fmt_pct_s <- function(x, casas = 1L) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !is.finite(x)) return("--")
  if (abs(x) < (0.5 * 10^(-casas))) x <- 0
  paste0(ifelse(x > 0, "+", ""), formatC(round(x, casas), format = "f", digits = casas, decimal.mark = ","), "%")
}

lc_first <- function(s) {
  if (!nzchar(s)) return(s)
  paste0(tolower(substr(s, 1, 1)), substr(s, 2, nchar(s)))
}

uc_first <- function(s) {
  if (!nzchar(s)) return(s)
  paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
}

fmt_vol_br <- function(x, unit = "t") {
  if (is.null(x) || is.na(x) || !is.finite(x)) return("--")
  ax <- abs(x)
  if (ax >= 1e6) return(paste0(fmt_br_dec(x / 1e6, 2L), " mi ", unit))
  if (ax >= 1e3) return(paste0(fmt_br_dec(x / 1e3, 1L), " mil ", unit))
  paste0(fmt_br_dec(x, 0L), " ", unit)
}

# Seleciona os N sinais de maior prioridade/urgência a partir de candidatos list(score, titulo, texto)
selecionar_sinais_prioritarios <- function(cands, max_n = 3L) {
  cands <- Filter(function(x) !is.null(x) && is.finite(x$score) && nzchar(x$texto), cands)
  if (length(cands) == 0) return(list())
  ord <- order(vapply(cands, function(x) x$score, numeric(1)), decreasing = TRUE)
  cands[ord[seq_len(min(max_n, length(ord)))]]
}

mk_b <- function(tag, txt) list(tag = tag, txt = txt)

# ==============================================================================
# 1. LSPA — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_lspa <- function(m) {
  padrao <- sprintf(
    "No levantamento de %s, o Tocantins projeta %s de grãos (cereais, leguminosas e oleaginosas), variação de %s frente ao mês anterior (%s vs. ano-safra passado). A área plantada total do Estado soma %s de hectares, com %s já destinados à colheita. Entre as culturas prioritárias, a soja lidera com %s (%s m/m), seguida pelo milho (%s) e pelo arroz (%s).",
    m$periodo_lbl, fmt_vol_br(m$prod_graos, "t"), fmt_pct_s(m$prod_graos_mom, 2L), fmt_pct_s(m$prod_graos_yoy, 1L),
    fmt_vol_br(m$area_plantada_tot, "ha"), fmt_vol_br(m$area_colhida_tot, "ha"),
    fmt_vol_br(m$soja_prod, "t"), fmt_pct_s(m$soja_mom, 2L),
    fmt_vol_br(m$milho_prod, "t"), fmt_vol_br(m$arroz_prod, "t")
  )
  padrao_bullets <- list(
    mk_b("Safra de grãos", sprintf("%s em %s (%s m/m; %s vs. safra anterior).", fmt_vol_br(m$prod_graos, "t"), m$periodo_lbl, fmt_pct_s(m$prod_graos_mom, 2L), fmt_pct_s(m$prod_graos_yoy, 1L))),
    mk_b("Área no Estado", sprintf("%s plantados e %s destinados à colheita.", fmt_vol_br(m$area_plantada_tot, "ha"), fmt_vol_br(m$area_colhida_tot, "ha"))),
    mk_b("Pódio produtivo", sprintf("Soja (%s, %s m/m), milho (%s) e arroz (%s).", fmt_vol_br(m$soja_prod, "t"), fmt_pct_s(m$soja_mom, 2L), fmt_vol_br(m$milho_prod, "t"), fmt_vol_br(m$arroz_prod, "t")))
  )

  # Sinais econômicos para Pré-Análise Profunda
  cands <- list()

  # Eixo 1: Matriz Produção × Área × Rendimento (nas culturas prioritárias)
  for (cult in m$culturas_prioritarias) {
    dp <- cult$prod_yoy; da <- cult$area_yoy; dr <- cult$rend_yoy
    if (is.finite(dp) && is.finite(da) && is.finite(dr)) {
      if (dp > 0 && abs(da) <= 3 && dr > 1) {
        cands[[length(cands) + 1L]] <- list(
          score = abs(dr) + abs(dp) * 0.4 + 10,
          eixo = "Ganho Puro de Produtividade",
          texto = sprintf(
            "em %s, a produção cresce %s com área praticamente estável (%s) e salto de rendimento de %s (%s kg/ha) — ganho puro de produtividade que dilui o custo fixo por hectare e protege a margem líquida do produtor",
            cult$nome, fmt_pct_s(dp), fmt_pct_s(da), fmt_pct_s(dr), fmt_br_dec(cult$rend_kg_ha, 0L)
          )
        )
      } else if (dp > 0 && da > 3 && dr < -1) {
        cands[[length(cands) + 1L]] <- list(
          score = abs(da) + abs(dr) * 1.2 + 12,
          eixo = "Expansão Extensiva com Perda de Eficiência",
          texto = sprintf(
            "em %s, a expansão de %s na área plantada mascarou uma queda de %s no rendimento médio (%s kg/ha): trata-se de crescimento extensivo com perda de eficiência, elevando o custo unitário por saca",
            cult$nome, fmt_pct_s(da), fmt_pct_s(dr), fmt_br_dec(cult$rend_kg_ha, 0L)
          )
        )
      } else if (dp < -2 && da > 0 && dr < -2) {
        cands[[length(cands) + 1L]] <- list(
          score = abs(dp) * 1.5 + abs(dr) + 18,
          eixo = "Alerta de Quebra de Safra Clássica",
          texto = sprintf(
            "em %s, observa-se quebra clássica: o produtor ampliou área (%s), mas o clima frustrou a produtividade (%s) e derrubou a produção em %s — cenário de maior pressão financeira para custeio e renegociação",
            cult$nome, fmt_pct_s(da), fmt_pct_s(dr), fmt_pct_s(dp)
          )
        )
      }
    }
  }

  # Eixo 2: Taxa de Perda ou Abandono de Lavoura (1 - Área Colhida / Área Plantada)
  if (is.finite(m$taxa_perda_pct)) {
    pior_cult <- m$pior_perda_cultura
    sev <- if (m$taxa_perda_pct >= 2.0 || (!is.null(pior_cult) && pior_cult$perda_pct >= 3.0)) 20 else 8
    det_pior <- if (!is.null(pior_cult) && is.finite(pior_cult$perda_pct) && pior_cult$perda_pct > 0.2) {
      sprintf(" (com destaque crítico em %s: %s de área não colhida)", pior_cult$nome, fmt_pct_s(pior_cult$perda_pct, 2L))
    } else ""
    cands[[length(cands) + 1L]] <- list(
      score = sev + m$taxa_perda_pct * 3,
      eixo = "Taxa de Perda e Alerta Metodológico IBGE",
      texto = sprintf(
        "o descolamento entre área plantada e colhida marca taxa estadual de perda de %s%s; vale o alerta metodológico de que o rendimento do IBGE divide a produção apenas pela área efetivamente colhida, podendo mascarar prejuízos reais nos talhões abandonados",
        paste0(fmt_br_dec(m$taxa_perda_pct, 2L), "%"), det_pior
      )
    )
  }

  # Eixo 3: Pressão de Custos, Crédito Rural & Demanda Logística
  cands[[length(cands) + 1L]] <- list(
    score = 11 + abs(ifelse(is.finite(m$area_yoy), m$area_yoy, 0)),
    eixo = "Crédito Rural e Escoamento",
    texto = sprintf(
      "como a área plantada estadual (%s, %s vs. safra passada) funciona como proxy direta da demanda por fertilizantes e crédito de custeio, enquanto o volume colhido de grãos (%s) dita a pressão sobre frete rodoviário e armazenagem, bancos e cooperativas devem calibrar limites conforme a eficiência por talhão",
      fmt_vol_br(m$area_plantada_tot, "ha"), fmt_pct_s(m$area_yoy), fmt_vol_br(m$prod_graos, "t")
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "Em %s, o cruzamento entre área plantada, colheita e rendimento revela dois sinais decisivos para crédito e margens:",
    m$periodo_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Além disso, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 2. ABATE — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_abate <- function(m) {
  padrao <- sprintf(
    "No %s, o abate inspecionado no Tocantins totalizou %s cabeças de bovinos (%s vs. mesmo tri/ano anterior e %s dessazonalizado frente ao tri anterior), %s frangos (%s YoY) e %s suínos (%s YoY). O peso médio das carcaças bovinas ficou em %s kg/cabeça, enquanto fêmeas responderam por %s das cabeças bovinas com categoria divulgada.",
    m$trim_lbl, trimws(fmt_vol_br(m$bov_cab, "")), fmt_pct_s(m$bov_yoy), fmt_pct_s(m$bov_qoq_sa),
    trimws(fmt_vol_br(m$fra_cab, "")), fmt_pct_s(m$fra_yoy),
    trimws(fmt_vol_br(m$sui_cab, "")), fmt_pct_s(m$sui_yoy),
    fmt_br_dec(m$bov_peso_medio_kg, 1L), paste0(fmt_br_dec(m$pct_femeas, 1L), "%")
  )
  padrao_bullets <- list(
    mk_b("Bovinos", sprintf("%s cabeças (%s YoY; %s dessaz. X-13 no trimestre).", trimws(fmt_vol_br(m$bov_cab, "")), fmt_pct_s(m$bov_yoy), fmt_pct_s(m$bov_qoq_sa))),
    mk_b("Eficiência e ciclo", sprintf("Peso médio de %s kg/carcaça; fêmeas em %s do total.", fmt_br_dec(m$bov_peso_medio_kg, 1L), paste0(fmt_br_dec(m$pct_femeas, 1L), "%"))),
    mk_b("Outras proteínas", sprintf("%s frangos (%s YoY) e %s suínos (%s YoY).", trimws(fmt_vol_br(m$fra_cab, "")), fmt_pct_s(m$fra_yoy), trimws(fmt_vol_br(m$sui_cab, "")), fmt_pct_s(m$sui_yoy)))
  )

  cands <- list()
  # Eixo 1: Ciclo Pecuário (Fêmeas vs. Machos)
  if (is.finite(m$pct_femeas) && is.finite(m$femeas_yoy)) {
    if (m$femeas_yoy < -3) {
      cands[[length(cands) + 1L]] <- list(
        score = 22 + abs(m$femeas_yoy) * 0.5,
        eixo = "Retenção de Matrizes (Virada de Ciclo)",
        texto = sprintf(
          "a participação das vacas no abate ficou em %s (recuo de %s YoY no abate de fêmeas), sinal clássico de retenção de matrizes: o pecuarista segura vacas na fazenda para ampliar a cria de bezerros, enxugando a oferta imediata nos frigoríficos e sustentando tendência de alta para a arroba",
          paste0(fmt_br_dec(m$pct_femeas, 1L), "%"), fmt_pct_s(m$femeas_yoy)
        )
      )
    } else if (m$femeas_yoy > 3 || m$pct_femeas >= 48) {
      cands[[length(cands) + 1L]] <- list(
        score = 22 + abs(m$femeas_yoy) * 0.5,
        eixo = "Liquidação de Plantel (Ciclo Pecuário)",
        texto = sprintf(
          "o avanço no abate de fêmeas (%s YoY, respondendo por %s do total bovino) aponta descarte de matrizes por pressão de caixa ou pasto; embora aumente a oferta de carne no curto prazo, prepara escassez de bezerros e valorização acentuada da reposição e da arroba em 18 a 24 meses",
          fmt_pct_s(m$femeas_yoy), paste0(fmt_br_dec(m$pct_femeas, 1L), "%")
        )
      )
    } else {
      cands[[length(cands) + 1L]] <- list(
        score = 15,
        eixo = "Equilíbrio do Ciclo Pecuário",
        texto = sprintf(
          "a participação de vacas no abate permaneceu em %s (%s YoY), mantendo equilíbrio relativo entre descarte e reposição de matrizes, com %s%% de participação oculta em novilhos/novilhas sob sigilo IBGE",
          paste0(fmt_br_dec(m$pct_femeas, 1L), "%"), fmt_pct_s(m$femeas_yoy), fmt_br_dec(m$pct_sigilo_jovens, 1L)
        )
      )
    }
  }

  # Eixo 2: Nível Tecnológico e Intensificação (Peso Médio)
  if (is.finite(m$bov_peso_medio_kg) && is.finite(m$bov_peso_medio_yoy)) {
    dir_p <- if (m$bov_peso_medio_yoy >= 0) {
      sprintf("subiu %s para %s kg/carcaça, refletindo maior adoção de confinamento, suplementação e genética precoce", fmt_pct_s(m$bov_peso_medio_yoy), fmt_br_dec(m$bov_peso_medio_kg, 1L))
    } else {
      sprintf("recuou %s para %s kg/carcaça, sinalizando efeito de pastagem seca, custo do milho ou maior participação de animais mais leves", fmt_pct_s(m$bov_peso_medio_yoy), fmt_br_dec(m$bov_peso_medio_kg, 1L))
    }
    cands[[length(cands) + 1L]] <- list(
      score = 14 + abs(m$bov_peso_medio_yoy) * 1.2,
      eixo = "Intensificação e Peso Médio",
      texto = paste0("o peso médio da carcaça bovina ", dir_p)
    )
  }

  # Eixo 3: Substituição entre Proteínas (Bovinos x Frangos x Suínos)
  if (is.finite(m$bov_yoy) && is.finite(m$fra_yoy)) {
    cands[[length(cands) + 1L]] <- list(
      score = 12 + abs(m$fra_yoy - m$bov_yoy) * 0.4,
      eixo = "Dinâmica de Substituição entre Proteínas",
      texto = sprintf(
        "o confronto entre bovinos (%s YoY) e avicultura industrial (%s YoY em frangos) evidencia a calibragem do consumo doméstico e dos custos de ração, já que aves e suínos respondem em poucos meses às oscilações locais do milho",
        fmt_pct_s(m$bov_yoy), fmt_pct_s(m$fra_yoy)
      )
    )
  }

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "Além do volume abatido no %s, a composição fêmeas vs. machos e o peso de carcaça antecipam o preço da arroba nos próximos 18 a 24 meses:",
    m$trim_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Somado a isso, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 3. PTL — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_ptl <- function(m) {
  padrao <- sprintf(
    "No %s, os laticínios do Tocantins captaram %s de litros de leite cru (%s YoY; %s dessazonalizado vs. trimestre anterior, frente a %s na variação bruta sem ajuste). O volume industrializado foi de %s de litros, com preço médio pago ao produtor de R$ %s/litro (%s YoY).",
    m$trim_lbl, paste0(fmt_br_dec(m$adq_mil_l / 1000, 2L), " mi"), fmt_pct_s(m$adq_yoy),
    fmt_pct_s(m$adq_qoq_sa), fmt_pct_s(m$adq_qoq_raw),
    paste0(fmt_br_dec(m$ind_mil_l / 1000, 2L), " mi"),
    fmt_br_dec(m$preco_medio, 2L), fmt_pct_s(m$preco_yoy)
  )
  padrao_bullets <- list(
    mk_b("Captação formal", sprintf("%s litros adquiridos (%s YoY; %s dessaz. X-13 vs. %s bruto).", paste0(fmt_br_dec(m$adq_mil_l / 1000, 2L), " mi"), fmt_pct_s(m$adq_yoy), fmt_pct_s(m$adq_qoq_sa), fmt_pct_s(m$adq_qoq_raw))),
    mk_b("Industrialização", sprintf("%s litros processados; saldo captado de %s mil L.", paste0(fmt_br_dec(m$ind_mil_l / 1000, 2L), " mi"), fmt_br_dec(m$vol_captado_diff, 0L))),
    mk_b("Preço ao produtor", sprintf("Média trimestral de R$ %s/litro (%s YoY).", fmt_br_dec(m$preco_medio, 2L), fmt_pct_s(m$preco_yoy)))
  )

  cands <- list()
  # Eixo 1: Sazonalidade (QoQ Dessazonalizado vs Bruto) & Pressão de Preços
  if (is.finite(m$adq_qoq_sa) && is.finite(m$adq_qoq_raw)) {
    diverg <- abs(m$adq_qoq_sa - m$adq_qoq_raw)
    cands[[length(cands) + 1L]] <- list(
      score = 18 + diverg * 0.6,
      eixo = "Sazonalidade vs. Tendência Real (X-13)",
      texto = sprintf(
        "enquanto a leitura bruta aponta %s sobre o trimestre anterior por puro efeito climático de entressafra/safra, a série dessazonalizada revela ritmo real de %s — leitura decisiva para projetar a curva do preço pago ao produtor (atualmente R$ %s/L, %s YoY)",
        fmt_pct_s(m$adq_qoq_raw), fmt_pct_s(m$adq_qoq_sa), fmt_br_dec(m$preco_medio, 2L), fmt_pct_s(m$preco_yoy)
      )
    )
  }

  # Eixo 2: Oferta Formal, Captação Industrial & Sequência de Ciclo
  cands[[length(cands) + 1L]] <- list(
    score = 15 + abs(ifelse(is.finite(m$adq_yoy), m$adq_yoy, 0)) * 0.5,
    eixo = "Captação vs. Industrialização e Inflexão",
    texto = sprintf(
      "o saldo entre leite adquirido e industrializado (%s mil L no trimestre) mostra %s, enquanto a série interanual (%s YoY) sinaliza %s na bacia leiteira formal tocantinense",
      fmt_br_dec(m$vol_captado_diff, 0L),
      ifelse(abs(m$vol_captado_diff) < 50, "processamento integral dentro do Estado sem vazamento líquido relevante de matéria-prima", "fluxo interestadual ou transferência entre plantas fora do parque processador local"),
      fmt_pct_s(m$adq_yoy),
      ifelse(is.finite(m$adq_yoy) && m$adq_yoy < 0, "ajuste de oferta que tende a sustentar cotações nas próximas janelas", "expansão de captação sob inspeção sanitária")
    )
  )

  # Eixo 3: Consolidação & Escala por Informante (só quando não X)
  if (is.finite(m$informantes) && m$informantes > 0 && is.finite(m$vol_por_inf_mil_l)) {
    cands[[length(cands) + 1L]] <- list(
      score = 12 + abs(ifelse(is.finite(m$inf_yoy), m$inf_yoy, 0)) * 0.8,
      eixo = "Formalização e Concentração Industrial",
      texto = sprintf(
        "com %d estabelecimentos informantes no trimestre, a captação média atingiu %s mil litros por laticínio (%s YoY no nº de plantas), evidenciando o grau de concentração e ganho de escala da indústria estadual",
        as.integer(m$informantes), fmt_br_dec(m$vol_por_inf_mil_l, 1L), fmt_pct_s(m$inf_yoy)
      )
    )
  }

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "Ao remover o efeito climático de safra e entressafra dos dados do %s, o sinal dominante da bacia leiteira aponta que:",
    m$trim_lbl
  )
  secret <- paste0(
    paste(vapply(top, function(x) x$texto, character(1)), collapse = "; além disso, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 4. POG — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_pog <- function(m) {
  padrao <- sprintf(
    "No %s, as granjas comerciais do Tocantins (≥ 10 mil aves) registraram %s milhões de galinhas poedeiras (%s YoY; %s dessazonalizado) e produção de %s milhões de dúzias de ovos (%s YoY; %s dessazonalizado vs. %s bruto). A taxa média de postura alcançou %s ovos por ave no trimestre.",
    m$trim_lbl, fmt_br_dec(m$poedeiras / 1e6, 2L), fmt_pct_s(m$poed_yoy), fmt_pct_s(m$poed_qoq_sa),
    fmt_br_dec(m$ovos_mil_dz / 1000, 2L), fmt_pct_s(m$ovos_yoy), fmt_pct_s(m$ovos_qoq_sa), fmt_pct_s(m$ovos_qoq_raw),
    fmt_br_dec(m$taxa_postura_ovos_ave, 1L)
  )
  padrao_bullets <- list(
    mk_b("Ovos produzidos", sprintf("%s milhões de dúzias (%s YoY; %s dessaz. X-13).", fmt_br_dec(m$ovos_mil_dz / 1000, 2L), fmt_pct_s(m$ovos_yoy), fmt_pct_s(m$ovos_qoq_sa))),
    mk_b("Plantel comercial", sprintf("%s milhões de poedeiras (%s YoY; %s X-13).", fmt_br_dec(m$poedeiras / 1e6, 2L), fmt_pct_s(m$poed_yoy), fmt_pct_s(m$poed_qoq_sa))),
    mk_b("Taxa de postura", sprintf("%s ovos/ave no trimestre (granjas ≥ 10 mil aves).", fmt_br_dec(m$taxa_postura_ovos_ave, 1L)))
  )

  cands <- list()
  # Eixo 1: Produtividade e Eficiência Biológica
  if (is.finite(m$taxa_postura_ovos_ave)) {
    cands[[length(cands) + 1L]] <- list(
      score = 18 + abs(ifelse(is.finite(m$postura_yoy), m$postura_yoy, 0)),
      eixo = "Eficiência Biológica (Taxa de Postura)",
      texto = sprintf(
        "a taxa média de postura de %s ovos/ave no trimestre (%s YoY) mostra que o ajuste recente da produção (%s YoY) decorre de %s, refletindo manejo térmico, nutrição e idade média do plantel",
        fmt_br_dec(m$taxa_postura_ovos_ave, 1L), fmt_pct_s(m$postura_yoy), fmt_pct_s(m$ovos_yoy),
        ifelse(is.finite(m$postura_yoy) && m$postura_yoy < 0, "menor intensidade de postura por ave (estresse climático ou envelhecimento de lote) apesar do efetivo estável", "ganhos de produtividade biológica por ave alojada")
      )
    )
  }

  # Eixo 2: Pressão de Oferta, Preços no Varejo e Custo de Milho/Farelo
  cands[[length(cands) + 1L]] <- list(
    score = 16 + abs(ifelse(is.finite(m$poed_yoy), m$poed_yoy, 0)),
    eixo = "Pressão de Oferta e Ração",
    texto = sprintf(
      "como o plantel comercial de poedeiras variou %s YoY (%s dessazonalizado) e a avicultura de postura é altamente sensível ao custo da ração de milho e farelo, a diferença entre a curva de aves e a de ovos antecipa pressões de margem e repasse no atacado estadual",
      fmt_pct_s(m$poed_yoy), fmt_pct_s(m$poed_qoq_sa)
    )
  )

  # Eixo 3: Sazonalidade Mensal
  if (!is.null(m$mes_pico_nome) && nzchar(m$mes_pico_nome)) {
    cands[[length(cands) + 1L]] <- list(
      score = 12,
      eixo = "Sazonalidade Intra-Trimestral",
      texto = sprintf(
        "na abertura mensal dos últimos 12 meses, %s concentrou o melhor ritmo de produção (%s mil dúzias), confirmando o padrão sazonal de reposição de plantel e demanda comercial",
        m$mes_pico_nome, fmt_br_dec(m$mes_pico_val, 0L)
      )
    )
  }

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "No %s, o contraste entre plantel alojado e produtividade por ave explica a pressão de custos e oferta:",
    m$trim_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Ao mesmo tempo, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 5. CONAB — Análise Padrão & Pré-Análise Priorizada (4 Eixos Completos)
# ==============================================================================
analisar_conab <- function(m) {
  padrao <- sprintf(
    "Na série oficial da CONAB, o Tocantins consolida produção de %s de grãos na safra %s (%s vs. safra anterior) sobre %s de hectares plantados (%s%% do total nacional). No acompanhamento semanal de campo (%s), a semeadura da soja alcançou %s%% (%s p.p. na semana) e a do arroz chegou a %s%%.",
    fmt_vol_br(m$prod_tot_ton, "t"), m$safra_atual, fmt_pct_s(m$prod_yoy),
    fmt_vol_br(m$area_tot_ha, "ha"), fmt_br_dec(m$share_area_br_pct, 2L),
    m$semana_prog_lbl, fmt_br_dec(m$soja_sem_atual, 1L), gsub("%", "", fmt_pct_s(m$soja_vel_sem, 1L)),
    fmt_br_dec(m$arroz_sem_atual, 1L)
  )
  padrao_bullets <- list(
    mk_b("Safra consolidada", sprintf("%s na safra %s (%s vs. anterior) em %s (%s%% do BR).", fmt_vol_br(m$prod_tot_ton, "t"), m$safra_atual, fmt_pct_s(m$prod_yoy), fmt_vol_br(m$area_tot_ha, "ha"), fmt_br_dec(m$share_area_br_pct, 2L))),
    mk_b("Progresso semanal", sprintf("Soja em %s%% (%s p.p./sem) e arroz em %s%% (%s).", fmt_br_dec(m$soja_sem_atual, 1L), gsub("%", "", fmt_pct_s(m$soja_vel_sem, 1L)), fmt_br_dec(m$arroz_sem_atual, 1L), m$semana_prog_lbl)),
    mk_b("Motor de crescimento", sprintf("%d%% via expansão de área (CAGR 10a %s) e %d%% via rendimento.", as.integer(m$decomp_area_pct), fmt_pct_s(m$cagr_area_10a, 1L), as.integer(m$decomp_rend_pct)))
  )

  cands <- list()
  # Eixo 1: Progresso de Safra (Velocidade Semanal + Desvio vs. Média 5 Anos)
  if (is.finite(m$arroz_desvio_5a) || is.finite(m$soja_desvio_5a)) {
    desv_max <- if (abs(ifelse(is.finite(m$arroz_desvio_5a), m$arroz_desvio_5a, 0)) >= abs(ifelse(is.finite(m$soja_desvio_5a), m$soja_desvio_5a, 0))) {
      list(cult = "arroz", atu = m$arroz_sem_atual, vel = m$arroz_vel_sem, des = m$arroz_desvio_5a, med = m$arroz_med5)
    } else {
      list(cult = "soja", atu = m$soja_sem_atual, vel = m$soja_vel_sem, des = m$soja_desvio_5a, med = m$soja_med5)
    }
    cands[[length(cands) + 1L]] <- list(
      score = 22 + abs(desv_max$des) * 0.8 + abs(desv_max$vel) * 0.5,
      eixo = "Anomalia de Calendário e Velocidade Semanal",
      texto = sprintf(
        "no progresso semanal de %s, a semeadura do %s avançou %+.1f p.p. em sete dias até %s%%, acumulando desvio de %+.1f p.p. frente à média de 5 anos (%s%%): %s",
        m$semana_prog_lbl, desv_max$cult, desv_max$vel, fmt_br_dec(desv_max$atu, 1L), desv_max$des, fmt_br_dec(desv_max$med, 1L),
        ifelse(desv_max$des < -3, "calendário mais tardio que eleva o risco de concentração de colheita e encurta a janela ideal da 2ª safra",
               ifelse(desv_max$des > 3, "antecipação de calendário que favorece a safrinha de milho e antecipa oferta física", "ritmo alinhado ao padrão histórico de plantio"))
      )
    )
  }

  # Eixo 2: Dinâmica de Área (CAGR 5a/10a, Inércia & Share Estadual)
  cands[[length(cands) + 1L]] <- list(
    score = 16 + abs(m$cagr_area_10a),
    eixo = "Fronteira Agrícola e Share Nacional (CAGR)",
    texto = sprintf(
      "a área estadual de grãos cresceu a um CAGR de %s ao ano na última década (elevando o share do Tocantins no Brasil de %s%% para %s%%), exibindo forte inércia expansiva mesmo após anos de estresse climático",
      fmt_pct_s(m$cagr_area_10a), fmt_br_dec(m$share_area_br_10a_ant, 2L), fmt_br_dec(m$share_area_br_pct, 2L)
    )
  )

  # Eixo 3: Rendimento (Tendência Tecnológica, Quebras & CV Móvel 10a)
  if (is.finite(m$soja_tend_kg_ano)) {
    cands[[length(cands) + 1L]] <- list(
      score = 18 + abs(m$soja_quebras_n) * 1.5,
      eixo = "Tendência Tecnológica vs. Risco Climático",
      texto = sprintf(
        "na soja tocantinense, a reta de tendência tecnológica entrega ganho médio de %s kg/ha/ano; o coeficiente de variação móvel em 10 anos está em %s%% (com %d quebra(s) severa(s) >10%% abaixo da tendência nas últimas 20 safras)",
        fmt_br_dec(m$soja_tend_kg_ano, 1L), fmt_br_dec(m$soja_cv_10a, 1L), as.integer(m$soja_quebras_n)
      )
    )
  }

  # Eixo 4: Decomposição do Crescimento 10 anos (Área vs. Rendimento) & Recordes
  if (is.finite(m$decomp_area_pct) && is.finite(m$decomp_rend_pct)) {
    cands[[length(cands) + 1L]] <- list(
      score = 15,
      eixo = "Decomposição Área × Produtividade e Infraestrutura",
      texto = sprintf(
        "decomposto o crescimento da produção na última década, %s%% vieram da abertura de área (demandando mais rodovias e armazéns) e %s%% de ganho de produtividade (com recorde estadual de soja registrado há %d safra(s))",
        fmt_br_dec(m$decomp_area_pct, 0L), fmt_br_dec(m$decomp_rend_pct, 0L), as.integer(m$soja_anos_sem_recorde)
      )
    )
  }

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "A janela de plantio em %s e a decomposição histórica mostram onde estão os riscos logísticos e climáticos da safra:",
    m$semana_prog_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Do ponto de vista estrutural, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 6. COMEX STAT — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_comex <- function(m) {
  padrao <- sprintf(
    "Em %s, o Tocantins exportou US$ %s mi no total geral (%s YoY) e importou US$ %s mi, gerando saldo comercial de US$ %s mi. O agronegócio respondeu por %s%% dos embarques estaduais (US$ %s mi, %s YoY e %s dessazonalizado m/m frente a %s bruto), enquanto as importações de insumos e máquinas somaram US$ %s mi.",
    m$periodo_lbl, fmt_br_dec(m$geral_exp_mi, 1L), fmt_pct_s(m$geral_exp_yoy),
    fmt_br_dec(m$geral_imp_mi, 1L), fmt_br_dec(m$geral_saldo_mi, 1L),
    fmt_br_dec(m$agro_share_exp_pct, 1L), fmt_br_dec(m$agro_exp_mi, 1L),
    fmt_pct_s(m$agro_exp_yoy), fmt_pct_s(m$agro_exp_mom_sa), fmt_pct_s(m$agro_exp_mom_raw),
    fmt_br_dec(m$agro_insumos_imp_mi, 1L)
  )
  padrao_bullets <- list(
    mk_b("Balança geral TO", sprintf("Exportações de US$ %s mi (%s YoY), importações de US$ %s mi e saldo de US$ %s mi.", fmt_br_dec(m$geral_exp_mi, 1L), fmt_pct_s(m$geral_exp_yoy), fmt_br_dec(m$geral_imp_mi, 1L), fmt_br_dec(m$geral_saldo_mi, 1L))),
    mk_b("Peso do agro", sprintf("%s%% dos embarques (%s mi US$, %s YoY; %s dessaz. X-13 m/m).", fmt_br_dec(m$agro_share_exp_pct, 1L), fmt_br_dec(m$agro_exp_mi, 1L), fmt_pct_s(m$agro_exp_yoy), fmt_pct_s(m$agro_exp_mom_sa))),
    mk_b("Insumos importados", sprintf("US$ %s mi em fertilizantes NPK, defensivos e máquinas (%s YoY).", fmt_br_dec(m$agro_insumos_imp_mi, 1L), fmt_pct_s(m$agro_insumos_yoy)))
  )

  cands <- list()
  # Eixo 1: Sazonalidade de Embarques (MoM Dessazonalizado vs Bruto)
  if (is.finite(m$agro_exp_mom_sa) && is.finite(m$agro_exp_mom_raw)) {
    cands[[length(cands) + 1L]] <- list(
      score = 19 + abs(m$agro_exp_mom_sa - m$agro_exp_mom_raw) * 0.4,
      eixo = "Ritmo Real de Embarques (X-13)",
      texto = sprintf(
        "a queda ou oscilação bruta de %s m/m nos embarques agro reflete sobretudo a sazonalidade de escoamento pós-safra; após dessazonalização X-13, a variação real na margem foi de %s, indicando %s",
        fmt_pct_s(m$agro_exp_mom_raw), fmt_pct_s(m$agro_exp_mom_sa),
        ifelse(m$agro_exp_mom_sa < -2, "desaceleração efetiva de ritmo além do calendário normal", "tração subjacente resiliente mesmo na entressafra portuária")
      )
    )
  }
  # Eixo 2: Efeito Preço Implícito vs Volume (US$/t)
  if (is.finite(m$preco_imp_usd_t) && is.finite(m$preco_imp_yoy)) {
    cands[[length(cands) + 1L]] <- list(
      score = 17 + abs(m$preco_imp_yoy) * 0.7,
      eixo = "Efeito Preço vs. Volume Físico",
      texto = sprintf(
        "o preço médio implícito da pauta agro exportada situou-se em US$ %s/t (%s YoY), mostrando que a receita cambial recente foi %s",
        fmt_br_dec(m$preco_imp_usd_t, 0L), fmt_pct_s(m$preco_imp_yoy),
        ifelse(m$preco_imp_yoy < 0, "pressionada por cotações internacionais menores mesmo com fluxo físico ativo", "sustentada por prêmios portuários e valorização de proteínas/grãos")
      )
    )
  }
  # Eixo 3: Concentração de Pauta/Destino e Antecedente de Insumos
  cands[[length(cands) + 1L]] <- list(
    score = 15 + ifelse(is.finite(m$top1_pais_share), m$top1_pais_share * 0.1, 0),
    eixo = "Concentração Geográfica e Demanda de Insumos",
    texto = sprintf(
      "a pauta agro mantém forte concentração em %s (%s%% do valor exportado no mês) e no principal destino (%s, %s%%), enquanto a entrada de insumos/máquinas agrícolas (%s YoY em US$ %s mi) antecipa o apetite de investimento para a próxima janela",
      m$top1_prod_nome, fmt_br_dec(m$top1_prod_share, 1L),
      m$top1_pais_nome, fmt_br_dec(m$top1_pais_share, 1L),
      fmt_pct_s(m$agro_insumos_yoy), fmt_br_dec(m$agro_insumos_imp_mi, 1L)
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "Em %s, o ajuste sazonal X-13 e o preço implícito (US$/t) mostram o que sustenta de fato a receita externa:",
    m$periodo_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Além disso, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 7. CNPJs — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_cnpj <- function(m) {
  padrao <- sprintf(
    "Em %s, o Tocantins contabilizou %s empresas ativas no estoque geral, com %s aberturas e %s baixas no mês (%s dessazonalizado nas aberturas vs. %s bruto; saldo líquido de %+d CNPJs). No agronegócio (Seção A CNAE), há %s CNPJs ativos (%s%% do Estado), com %d aberturas, %d baixas e saldo de %+d empresas no mês (%s dessazonalizado).",
    m$periodo_lbl, fmt_br_dec(m$geral_ativas, 0L), fmt_br_dec(m$geral_aberturas_mes, 0L), fmt_br_dec(m$geral_baixas_mes, 0L),
    fmt_pct_s(m$geral_abert_mom_sa), fmt_pct_s(m$geral_abert_mom_raw), as.integer(m$geral_saldo_mes),
    fmt_br_dec(m$agro_ativas, 0L), fmt_br_dec(m$agro_part_uf_pct, 2L),
    as.integer(m$agro_abert_mes), as.integer(m$agro_baixas_mes), as.integer(m$agro_saldo_mes),
    fmt_pct_s(m$agro_abert_mom_sa)
  )
  padrao_bullets <- list(
    mk_b("Economia geral TO", sprintf("%s empresas ativas; %s aberturas e %s baixas (%s dessaz. X-13).", fmt_br_dec(m$geral_ativas, 0L), fmt_br_dec(m$geral_aberturas_mes, 0L), fmt_br_dec(m$geral_baixas_mes, 0L), fmt_pct_s(m$geral_abert_mom_sa))),
    mk_b("Agronegócio (Seção A)", sprintf("%s ativas (%s%% do TO), com saldo de %+d CNPJs no mês (%s X-13).", fmt_br_dec(m$agro_ativas, 0L), fmt_br_dec(m$agro_part_uf_pct, 2L), as.integer(m$agro_saldo_mes), fmt_pct_s(m$agro_abert_mom_sa))),
    mk_b("Estrutura e agilidade", sprintf("%s%% em ME/EPP/Demais (não-MEI); abertura em %sh no TO.", fmt_br_dec(100 - m$agro_pct_mei, 1L), fmt_br_dec(m$tempo_abertura_h, 1L)))
  )

  cands <- list()
  # Eixo 1: Natalidade Líquida & Pressão de Mortalidade (Razão Abertura/Baixa)
  if (is.finite(m$agro_razao_ab_bx)) {
    cands[[length(cands) + 1L]] <- list(
      score = 19 + abs(m$agro_razao_ab_bx - 1.5) * 4,
      eixo = "Natalidade Líquida e Estresse Empresarial",
      texto = sprintf(
        "a razão de natalidade no agro atingiu %sx (%d aberturas para cada baixa no mês, contra %sx na economia geral do Estado), indicando %s no setor primário formal",
        fmt_br_dec(m$agro_razao_ab_bx, 2L), as.integer(m$agro_abert_mes), fmt_br_dec(m$geral_razao_ab_bx, 2L),
        ifelse(m$agro_razao_ab_bx >= 1.8, "expansão líquida vigorosa e baixa mortalidade relativa", "maior seletividade de sobrevivência e atenção a fluxo de caixa")
      )
    )
  }

  # Eixo 2: Formalização MEI vs Profissionalização Corporativa (ME/EPP/Demais)
  cands[[length(cands) + 1L]] <- list(
    score = 16 + abs(m$agro_pct_mei - 30) * 0.2,
    eixo = "Profissionalização Societária vs. MEI",
    texto = sprintf(
      "enquanto na economia geral o MEI domina a base, no agro formal os MEIs respondem por apenas %s%% das ativas, com %s%% concentrados em Microempresas, EPPs e Demais portes — sinalizando estrutura societária voltada a crédito estruturado, arrendamento e sucessão patrimonial",
      fmt_br_dec(m$agro_pct_mei, 1L), fmt_br_dec(100 - m$agro_pct_mei, 1L)
    )
  )

  # Eixo 3: Ambiente de Negócios & Interiorização (Tempo de Abertura + Polos)
  cands[[length(cands) + 1L]] <- list(
    score = 13,
    eixo = "Ambiente de Negócios e Interiorização",
    texto = sprintf(
      "com tempo médio estadual de abertura de %sh (Mapa de Empresas), o estoque agro segue liderado pela Divisão 01 (%s%% da Seção A), ganhando tração em polos do interior como %s",
      fmt_br_dec(m$tempo_abertura_h, 1L), fmt_br_dec(m$div01_share_pct, 1L), m$top_mun_agro_str
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 2L)
  hook <- sprintf(
    "Em %s, o porte societário (ME/EPP vs. MEI) e a taxa de natalidade revelam como o capital se organiza no agro:",
    m$periodo_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Somado a isso, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = padrao_bullets, hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}
