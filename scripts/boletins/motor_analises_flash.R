# ==============================================================================
# LASTRO NORTE — MOTOR DUPLO DE ANÁLISES DOS BOLETINS FLASH (9 PESQUISAS)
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
  # Storytelling (Análise Padrão sem repetir os números das caixas acima)
  padrao <- if (is.finite(m$prod_graos_mom) && abs(m$prod_graos_mom) < 2.5) {
    "O levantamento estadual mostra estabilidade produtiva frente ao mês anterior, com baixo nível de abandono nos talhões e avanço puxado pelas lavouras de segunda época."
  } else if (is.finite(m$prod_graos_mom) && m$prod_graos_mom >= 2.5) {
    "A revisão mensal eleva a safra projetada no Estado, puxada por ganhos de rendimento médio e ampliação das lavouras colhidas."
  } else {
    "A revisão mensal aponta ajuste para baixo na expectativa estadual, exigindo atenção às lavouras com maior perda entre área plantada e colhida."
  }
  padrao_bullets <- list()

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

  top <- selecionar_sinais_prioritarios(cands, 3L)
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
  padrao <- if (is.finite(m$femeas_yoy) && m$femeas_yoy < 0) {
    "A redução anual no abate bovino ocorre junto à retenção de vacas no campo frente ao mesmo trimestre de 2025, enquanto aves e suínos também recuaram no período."
  } else {
    "O movimento trimestral combina ajuste na oferta bovina com variação nas cadeias de aves e suínos e ganho no peso médio das carcaças."
  }
  padrao_bullets <- list()

  cands <- list()
  # Eixo 1: Ciclo Pecuário (Fêmeas vs. Machos e Novilhos/Novilhas)
  jovens_txt <- if (isTRUE(m$sigilo_jovens)) {
    sprintf(", enquanto a parcela de novilhos e novilhas (%s%%) permaneceu oculta por sigilo estatístico IBGE", fmt_br_dec(m$pct_sigilo_jovens, 1L))
  } else if (is.finite(m$pct_novilhos) && is.finite(m$pct_novilhas)) {
    sprintf(
      ", com novilhas respondendo por %s%% do abate (%s vs. tri anterior) e novilhos machos por %s%% (%s vs. tri anterior)",
      fmt_br_dec(m$pct_novilhas, 1L), ifelse(is.finite(m$novilhas_qoq_pp), paste0(fmt_pct_s(m$novilhas_qoq_pp), " p.p."), "--"),
      fmt_br_dec(m$pct_novilhos, 1L), ifelse(is.finite(m$novilhos_qoq_pp), paste0(fmt_pct_s(m$novilhos_qoq_pp), " p.p."), "--")
    )
  } else ""

  qoq_fem_txt <- if (is.finite(m$femeas_qoq_pct)) sprintf(" e %s frente ao trimestre anterior", fmt_pct_s(m$femeas_qoq_pct)) else ""

  if (is.finite(m$pct_femeas) && is.finite(m$femeas_yoy)) {
    if (m$femeas_yoy < -3) {
      cands[[length(cands) + 1L]] <- list(
        score = 22 + abs(m$femeas_yoy) * 0.5,
        eixo = "Retenção de Matrizes e Ciclo de Novilhos",
        texto = sprintf(
          "a participação das fêmeas no abate ficou em %s (%s frente ao mesmo trimestre do ano anterior%s%s), sinal clássico de retenção de matrizes: o pecuarista segura vacas na fazenda para ampliar a cria de bezerros, enxugando a oferta imediata nos frigoríficos e sustentando tendência de alta para a arroba",
          paste0(fmt_br_dec(m$pct_femeas, 1L), "%"), fmt_pct_s(m$femeas_yoy), qoq_fem_txt, jovens_txt
        )
      )
    } else if (m$femeas_yoy > 3 || m$pct_femeas >= 48) {
      cands[[length(cands) + 1L]] <- list(
        score = 22 + abs(m$femeas_yoy) * 0.5,
        eixo = "Liquidação de Plantel e Novilhas",
        texto = sprintf(
          "o avanço no abate de fêmeas (%s no ano%s, respondendo por %s do total bovino%s) aponta descarte de matrizes por pressão de caixa ou pasto; embora aumente a oferta de carne no curto prazo, prepara escassez de bezerros e valorização da reposição e da arroba em 18 a 24 meses",
          fmt_pct_s(m$femeas_yoy), qoq_fem_txt, paste0(fmt_br_dec(m$pct_femeas, 1L), "%"), jovens_txt
        )
      )
    } else {
      cands[[length(cands) + 1L]] <- list(
        score = 15,
        eixo = "Equilíbrio do Ciclo Pecuário",
        texto = sprintf(
          "a participação de fêmeas no abate permaneceu em %s (%s frente ao ano anterior%s%s), mantendo equilíbrio relativo entre descarte e reposição de matrizes",
          paste0(fmt_br_dec(m$pct_femeas, 1L), "%"), fmt_pct_s(m$femeas_yoy), qoq_fem_txt, jovens_txt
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
        "o confronto entre bovinos (%s frente ao ano anterior) e avicultura industrial (%s em frangos) evidencia a calibragem do consumo doméstico e dos custos de ração, já que aves e suínos respondem em poucos meses às oscilações locais do milho",
        fmt_pct_s(m$bov_yoy), fmt_pct_s(m$fra_yoy)
      )
    )
  }

  top <- selecionar_sinais_prioritarios(cands, 3L)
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
  padrao <- if (is.finite(m$adq_qoq_sa) && m$adq_qoq_sa >= 0) {
    "Descontando a entressafra típica do período, a captação mostra recuperação real sobre o trimestre anterior, enquanto a menor oferta anual sustenta o preço pago ao produtor."
  } else {
    "Mesmo após descontar os efeitos sazonais da época, a bacia leiteira mostra ritmo mais fraco no trimestre, mantendo pressão altista sobre as cotações na porteira."
  }
  padrao_bullets <- list()

  cands <- list()
  # Eixo 1: Sazonalidade vs. Tendência Real & Pressão de Preços
  if (is.finite(m$adq_qoq_sa) && is.finite(m$adq_qoq_raw)) {
    diverg <- abs(m$adq_qoq_sa - m$adq_qoq_raw)
    cands[[length(cands) + 1L]] <- list(
      score = 18 + diverg * 0.6,
      eixo = "Sazonalidade vs. Tendência Real",
      texto = sprintf(
        "enquanto a leitura bruta aponta %s sobre o trimestre anterior por puro efeito climático de entressafra/safra, o ritmo ajustado revela variação real de %s — sinal decisivo para o preço ao produtor (R$ %s/L, %s no ano)",
        fmt_pct_s(m$adq_qoq_raw), fmt_pct_s(m$adq_qoq_sa), fmt_br_dec(m$preco_medio, 2L), fmt_pct_s(m$preco_yoy)
      )
    )
  }

  # Eixo 2: Oferta Formal, Captação Industrial & Sequência de Ciclo
  cands[[length(cands) + 1L]] <- list(
    score = 15 + abs(ifelse(is.finite(m$adq_yoy), m$adq_yoy, 0)) * 0.5,
    eixo = "Captação vs. Industrialização e Inflexão",
    texto = sprintf(
      "o saldo entre leite adquirido e industrializado (%s mil L no trimestre) mostra %s, enquanto a variação em 12 meses (%s) sinaliza %s na bacia leiteira formal tocantinense",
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
        "com %d estabelecimentos informantes no trimestre, a captação média atingiu %s mil litros por laticínio (%s em 12 meses no nº de plantas), evidenciando o grau de concentração e ganho de escala da indústria estadual",
        as.integer(m$informantes), fmt_br_dec(m$vol_por_inf_mil_l, 1L), fmt_pct_s(m$inf_yoy)
      )
    )
  }

  top <- selecionar_sinais_prioritarios(cands, 3L)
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
  padrao <- if (is.finite(m$postura_yoy) && m$postura_yoy < 0) {
    "Apesar da leve expansão no número de aves alojadas frente ao ano anterior, a menor postura média por ave reduziu a quantidade total de ovos no trimestre."
  } else {
    "A produção comercial avícola manteve trajetória firme no trimestre, apoiada pelo equilíbrio entre tamanho do plantel e rendimento médio por poedeira."
  }
  padrao_bullets <- list()

  cands <- list()
  # Eixo 1: Produtividade e Eficiência Biológica
  if (is.finite(m$taxa_postura_ovos_ave)) {
    cands[[length(cands) + 1L]] <- list(
      score = 18 + abs(ifelse(is.finite(m$postura_yoy), m$postura_yoy, 0)),
      eixo = "Eficiência Biológica (Taxa de Postura)",
      texto = sprintf(
        "a taxa de postura de %s ovos/ave no trimestre (%s frente ao ano anterior) mostra que o ajuste recente da produção (%s em 12 meses) decorre de %s, refletindo manejo térmico, nutrição e idade média do plantel",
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
      "como o plantel comercial variou %s no ano (%s ajustado pela época) e a postura responde rápido ao custo de milho e farelo, o descompasso entre aves e ovos antecipa pressão nas cotações",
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

  top <- selecionar_sinais_prioritarios(cands, 3L)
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
  padrao <- "Enquanto a semeadura da soja avança adiantada frente à média histórica de 5 anos, o arroz concentra atraso operacional na janela de plantio em meio à expansão da área estadual."
  padrao_bullets <- list()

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

  # Eixo 3: Rendimento (Tendência Linear Histórica, Quebras & CV Móvel 10a)
  if (is.finite(m$soja_tend_kg_ano)) {
    cands[[length(cands) + 1L]] <- list(
      score = 18 + abs(m$soja_quebras_n) * 1.5,
      eixo = "Tendência Linear de Rendimento vs. Risco Climático",
      texto = sprintf(
        "na soja tocantinense, a reta de tendência linear sugere ganho médio histórico de %s kg/ha/ano — leitura estatística que tem como hipótese avanços graduais de manejo e cultivares, mas exige cautela frente ao coeficiente de variação móvel em 10 anos de %s%% (com %d quebra(s) severa(s) >10%% abaixo da linha nas últimas 20 safras)",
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

  top <- selecionar_sinais_prioritarios(cands, 3L)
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
  padrao <- "O superávit estadual segue sustentado pelas exportações agropecuárias, com ritmo mensal positivo após ajuste sazonal mesmo fora do pico de escoamento da safra."
  padrao_bullets <- list()

  cands <- list()
  # Eixo 1: Sazonalidade de Embarques (Ajustado vs Bruto)
  if (is.finite(m$agro_exp_mom_sa) && is.finite(m$agro_exp_mom_raw)) {
    cands[[length(cands) + 1L]] <- list(
      score = 19 + abs(m$agro_exp_mom_sa - m$agro_exp_mom_raw) * 0.4,
      eixo = "Ritmo Real de Embarques",
      texto = sprintf(
        "a variação bruta de %s no mês reflete o calendário de escoamento pós-safra; descontado o efeito de época, o ritmo real foi de %s, indicando %s",
        fmt_pct_s(m$agro_exp_mom_raw), fmt_pct_s(m$agro_exp_mom_sa),
        ifelse(m$agro_exp_mom_sa < -2, "desaceleração efetiva além do calendário normal", "tração subjacente resiliente na entressafra")
      )
    )
  }
  # Eixo 2: Efeito Preço Implícito vs Volume (US$/t)
  if (is.finite(m$preco_imp_usd_t) && is.finite(m$preco_imp_yoy)) {
    cands[[length(cands) + 1L]] <- list(
      score = 17 + abs(m$preco_imp_yoy) * 0.7,
      eixo = "Efeito Preço vs. Volume Físico",
      texto = sprintf(
        "o preço médio implícito da pauta agro exportada situou-se em US$ %s/t (%s frente ao mesmo mês do ano anterior), mostrando que a receita cambial recente foi %s",
        fmt_br_dec(m$preco_imp_usd_t, 0L), fmt_pct_s(m$preco_imp_yoy),
        ifelse(m$preco_imp_yoy < 0, "pressionada por cotações internacionais menores mesmo com fluxo físico ativo", "sustentada por prêmios portuários e valorização de proteínas/grãos")
      )
    )
  }
  # Eixo 3: Concentração de Pauta/Destino e Saldo Comercial Agro
  cands[[length(cands) + 1L]] <- list(
    score = 15 + ifelse(is.finite(m$top1_pais_share), m$top1_pais_share * 0.1, 0),
    eixo = "Saldo Agropecuário e Importações de Insumos",
    texto = sprintf(
      "a pauta agro mantém forte concentração em %s (%s%% do valor exportado no mês) e no principal destino (%s, %s%%); descontadas as importações totais do agro (US$ %s mi, somando insumos/máquinas e produtos agropecuários, %s em 12 meses), o saldo setorial permanece superavitário em US$ %s mi",
      m$top1_prod_nome, fmt_br_dec(m$top1_prod_share, 1L),
      m$top1_pais_nome, fmt_br_dec(m$top1_pais_share, 1L),
      fmt_br_dec(m$agro_imp_total_mi, 1L), fmt_pct_s(m$agro_imp_total_yoy), fmt_br_dec(m$agro_saldo_mi, 1L)
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 3L)
  hook <- sprintf(
    "Em %s, o ajuste de época e o preço médio (US$/t) mostram o que sustenta de fato a receita externa:",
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
  padrao <- "A abertura líquida de empresas no setor agropecuário segue positiva frente às baixas e concentrada em portes societários acima do MEI, com registro ágil no Estado."
  padrao_bullets <- list()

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
      "enquanto na economia geral o MEI domina a base, no agro formal os MEIs respondem por apenas %s%% dos CNPJs ativos, com %s%% concentrados em Microempresas, EPPs e Demais portes — sinalizando estrutura societária voltada a crédito estruturado, arrendamento e sucessão patrimonial",
      fmt_br_dec(m$agro_pct_mei, 1L), fmt_br_dec(100 - m$agro_pct_mei, 1L)
    )
  )

  # Eixo 3: Ambiente de Negócios & Interiorização (Tempo de Abertura + Polos)
  cands[[length(cands) + 1L]] <- list(
    score = 13,
    eixo = "Agilidade de Abertura e Interiorização",
    texto = sprintf(
      "com tempo médio estadual de abertura de %sh no mês (Mapa de Empresas), as empresas ativas no agro seguem lideradas pela agricultura, pecuária e serviços relacionados (%s%% do setor), ganhando tração em polos como %s",
      fmt_br_dec(m$tempo_abertura_h, 1L), fmt_br_dec(m$div01_share_pct, 1L), m$top_mun_agro_str
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 3L)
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

# ==============================================================================
# 7B. NOVO CAGED & ESTOQUE AGRO — Análise Padrão & Pré-Análise Mercado de Trabalho
# ==============================================================================
analisar_caged_trabalho <- function(mc) {
  padrao <- if (is.finite(mc$agro_saldo_mes) && mc$agro_saldo_mes < 0) {
    "Na contramão do saldo positivo na economia estadual, a agropecuária registrou desligamentos líquidos na entressafra, sustentando porém salários de admissão acima da média tocantinense."
  } else {
    "O saldo formal positivo no campo acompanhou o ritmo das demais atividades urbanas do Tocantins, reforçando a geração de renda e a contratação com carteira assinada."
  }

  cands <- list()
  cands[[length(cands) + 1L]] <- list(
    score = 20 + abs(ifelse(is.finite(mc$agro_saldo_12m), mc$agro_saldo_12m / 100, 0)),
    eixo = "Sazonalidade Rural e Fluxo de Vagas (Novo CAGED)",
    texto = sprintf(
      "na agropecuária, %s registrou %s admissões e %s desligamentos (saldo de %s vagas no mês e %s em 12 meses), refletindo a transição do calendário entre entressafra e preparo de solo",
      mc$mes_lbl, fmt_br_dec(mc$agro_adm_mes, 0L), fmt_br_dec(mc$agro_desl_mes, 0L),
      paste0(ifelse(mc$agro_saldo_mes > 0, "+", ""), fmt_br_dec(mc$agro_saldo_mes, 0L)),
      paste0(ifelse(mc$agro_saldo_12m > 0, "+", ""), fmt_br_dec(mc$agro_saldo_12m, 0L))
    )
  )
  cands[[length(cands) + 1L]] <- list(
    score = 17,
    eixo = "Prêmio no Salário de Admissão Rural vs. Estado",
    texto = sprintf(
      "as contratações na agropecuária pagaram salário médio de admissão de R$ %s (%s%% acima dos R$ %s pagos na média estadual), evidenciando maior qualificação técnica exigida por mecanização, logística e pecuária intensiva",
      fmt_br_dec(mc$agro_sal_adm, 0L),
      fmt_br_dec(((mc$agro_sal_adm / max(1, mc$geral_sal_adm)) - 1) * 100, 1L),
      fmt_br_dec(mc$geral_sal_adm, 0L)
    )
  )
  cands[[length(cands) + 1L]] <- list(
    score = 15,
    eixo = "Emprego Formal no Agro e Concentração Municipal",
    texto = sprintf(
      "o emprego formal na agropecuária fechou %s em %s vínculos ativos (%s frente a %s, saldo acumulado de %s vagas em 12 meses), com maior movimentação de vagas em polos como %s",
      mc$mes_lbl, fmt_br_dec(mc$agro_estoque_est, 0L), mc$agro_estoque_yoy_lbl, mc$mes_yoy_lbl,
      paste0(ifelse(mc$agro_saldo_12m > 0, "+", ""), fmt_br_dec(mc$agro_saldo_12m, 0L)), mc$top_mun_caged_str
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 3L)
  hook <- sprintf(
    "Os microdados do Novo CAGED (%s) apontam três vetores decisivos de contratação e renda rural:",
    mc$mes_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Além disso, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, hook = hook, secretFull = secret, secretBullets = secret_bullets)
}

# ==============================================================================
# 8. ARRECADAÇÃO DO AGRO (SEFAZ-TO) — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_arrecadacao <- function(m) {
  padrao <- if (is.finite(m$agro_yoy) && m$agro_yoy >= 2) {
    "A arrecadação direta de ICMS da agropecuária avançou frente ao mesmo mês do ano anterior, acompanhando o giro de comercialização agrícola e pecuária no Estado."
  } else if (is.finite(m$agro_yoy) && m$agro_yoy <= -5) {
    "O recolhimento direto de ICMS na porteira recuou na comparação anual, refletindo o ritmo de comercialização interna frente à isenção das exportações e ao diferimento industrial."
  } else {
    "A arrecadação direta de ICMS da agropecuária manteve patamar próximo à estabilidade anual, com peso majoritário da agricultura e parcela complementar da pecuária."
  }

  cands <- list()
  cands[[length(cands) + 1L]] <- list(
    score = 20 + abs(ifelse(is.finite(m$agro_yoy), m$agro_yoy, 0)) * 0.4,
    eixo = "Composição Interna: Lavoura vs. Pecuária",
    texto = sprintf(
      "em %s, a Agricultura respondeu por %s%% do ICMS direto agropecuário (R$ %s mi, %s em 12 meses), enquanto a Pecuária somou R$ %s mi (%s frente ao mesmo mês do ano anterior) e a Silvicultura/Pesca R$ %s mi — mostrando qual cadeia sustentou o caixa tributário na origem",
      m$periodo_lbl, fmt_br_dec(m$agr_share_agro, 1L),
      fmt_br_dec(m$agr_val_mi, 2L), fmt_pct_s(m$agr_yoy),
      fmt_br_dec(m$pec_val_mi, 2L), fmt_pct_s(m$pec_yoy),
      fmt_br_dec(m$silv_pesca_mi, 2L)
    )
  )
  cands[[length(cands) + 1L]] <- list(
    score = 18,
    eixo = "Efeito Lei Kandir e Diferimento Tributário",
    texto = sprintf(
      "embora a agropecuária direta represente %s%% do ICMS total estadual (R$ %s mi sobre R$ %s mi), essa fatia mede apenas a tributação na origem: grãos e carnes exportados são desonerados pela Lei Kandir e grande parte do imposto incide nas etapas seguintes de Combustíveis (%s%%), Comércio (%s%%) e Indústria (%s%%)",
      fmt_br_dec(m$agro_share_icms, 2L), fmt_br_dec(m$agro_val_mi, 2L), fmt_br_dec(m$icms_tot_mi, 1L),
      fmt_br_dec(m$comb_share, 1L), fmt_br_dec(m$com_share, 1L), fmt_br_dec(m$ind_share, 1L)
    )
  )
  cands[[length(cands) + 1L]] <- list(
    score = 16 + abs(ifelse(is.finite(m$agro_acum_yoy), m$agro_acum_yoy, 0)) * 0.5,
    eixo = "Tendência no Acumulado e Poder de Compra (Nominal vs. IPCA)",
    texto = if (is.finite(m$icms_tot_real_yoy) && is.finite(m$ipca_12m)) {
      sprintf(
        "no acumulado do ano até %s, o ICMS direto do agro soma R$ %s mi (%s na agricultura e %s na pecuária frente ao mesmo intervalo do ano passado), enquanto o ICMS estadual total de R$ %s mi avançou %s em termos nominais — equivalente a %s reais após descontar o IPCA de %s%% em 12 meses",
        m$periodo_lbl, fmt_br_dec(m$agro_acum_mi, 1L),
        fmt_pct_s(m$agr_acum_yoy), fmt_pct_s(m$pec_acum_yoy),
        fmt_br_dec(m$icms_tot_mi, 1L), fmt_pct_s(m$icms_tot_yoy),
        fmt_pct_s(m$icms_tot_real_yoy), fmt_br_dec(m$ipca_12m, 2L)
      )
    } else {
      sprintf(
        "no acumulado do ano até %s, o ICMS direto do agro soma R$ %s mi (%s na agricultura e %s na pecuária frente ao mesmo intervalo do ano passado), contrastando com um ICMS estadual de R$ %s mi (%s em 12 meses)",
        m$periodo_lbl, fmt_br_dec(m$agro_acum_mi, 1L),
        fmt_pct_s(m$agr_acum_yoy), fmt_pct_s(m$pec_acum_yoy),
        fmt_br_dec(m$icms_tot_mi, 1L), fmt_pct_s(m$icms_tot_yoy)
      )
    }
  )

  top <- selecionar_sinais_prioritarios(cands, 3L)
  hook <- sprintf(
    "Por trás dos %s%% de fatia direta do agro no ICMS estadual em %s, três efeitos fiscais explicam a arrecadação:",
    fmt_br_dec(m$agro_share_icms, 2L), m$periodo_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". Do ponto de vista fiscal, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = list(), hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}

# ==============================================================================
# 9. IPAR-TO — Análise Padrão & Pré-Análise Priorizada
# ==============================================================================
analisar_ipar_to <- function(m) {
  padrao <- if (is.finite(m$mom_sa) && m$mom_sa >= 1) {
    "Com ajuste sazonal, o índice agropecuário tocantinense avançou frente ao mês anterior, sinalizando ganho real de ritmo após descontar o calendário concentrado de colheita."
  } else if (is.finite(m$mom_sa) && m$mom_sa <= -1) {
    "Descontados os efeitos sazonais típicos da colheita, o IPAR-TO recuou na comparação mensal, em movimento acompanhado por acomodação regional."
  } else {
    "Após o ajuste sazonal que neutraliza os efeitos de calendário, a atividade física agropecuária manteve estabilidade frente ao mês anterior."
  }

  cands <- list()
  cands[[length(cands) + 1L]] <- list(
    score = 21 + abs(ifelse(is.finite(m$mom_sa), m$mom_sa, 0)),
    eixo = "Tendência Mensal vs. Base do Ano Anterior",
    texto = sprintf(
      "enquanto a série com ajuste sazonal avançou %s na margem até %s pts em %s (contra %s sem ajuste), o volume físico anual ainda recua %s frente a um ano atrás (%s no acumulado de janeiro ao mês de referência), sugerindo retomada gradual após base alta em 2025",
      fmt_pct_s(m$mom_sa), fmt_br_dec(m$idx_sa, 1L), m$periodo_lbl, fmt_pct_s(m$mom_raw),
      fmt_pct_s(m$yoy_orig), fmt_pct_s(m$acum_ano)
    )
  )
  cands[[length(cands) + 1L]] <- list(
    score = 19 + abs(m$top_micro_idx - m$bot_micro_idx) * 0.05,
    eixo = "Desempenho Desigual entre as 8 Microrregiões",
    texto = sprintf(
      "a diferença frente à própria base de 2019 vai de %s (%s pts, %s no mês) até %s (%s pts, %s), enquanto %s concentrou a maior oscilação mensal com ajuste sazonal (%s), refletindo o peso distinto entre grãos e pecuária em cada região",
      m$top_micro_nome, fmt_br_dec(m$top_micro_idx, 1L), fmt_pct_s(m$top_micro_mom),
      m$bot_micro_nome, fmt_br_dec(m$bot_micro_idx, 1L), fmt_pct_s(m$bot_micro_mom),
      m$var_micro_nome, fmt_pct_s(m$var_micro_mom)
    )
  )
  cands[[length(cands) + 1L]] <- list(
    score = 17,
    eixo = "Vetores do Campo e Termômetro do PIB Rural",
    texto = sprintf(
      "no mês, Lavouras (%s pts, %s em 12 meses) e Pecuária (%s pts, %s) puxam o indicador ao lado da silvicultura/PEVS (%s pts); com aderência histórica de %s%% ao VAB Agro oficial do IBGE, a média móvel de 12 meses em %s pts antecipa a direção do produto agropecuário",
      fmt_br_dec(m$lav_ult, 1L), fmt_pct_s(m$lav_yoy),
      fmt_br_dec(m$pec_ult, 1L), fmt_pct_s(m$pec_yoy),
      fmt_br_dec(m$pevs_ult, 1L), fmt_br_dec(m$corr_vab * 100, 1L), fmt_br_dec(m$media_12m_sa, 1L)
    )
  )

  top <- selecionar_sinais_prioritarios(cands, 3L)
  hook <- sprintf(
    "A leitura conjunta do índice com ajuste sazonal e das 8 microrregiões em %s aponta três movimentos-chave:",
    m$periodo_lbl
  )
  secret <- paste0(
    paste(vapply(seq_along(top), function(i) if (i == 1L) uc_first(top[[i]]$texto) else lc_first(top[[i]]$texto), character(1)), collapse = ". No recorte regional, "),
    "."
  )
  secret_bullets <- lapply(top, function(x) mk_b(x$eixo, paste0(uc_first(x$texto), ".")))
  list(padrao = padrao, padraoBullets = list(), hook = hook, secretFull = secret, secretBullets = secret_bullets, sinais = top)
}
