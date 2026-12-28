# ==============================================================================
# LASTRO NORTE — PUBLICADOR DO BANCO DE DADOS AGRO
# Script: scripts/portal/gerar_publicacoes_banco_agro.R
# Objetivo:
#   A partir dos 8 arquivos .rds históricos em 'banco_dados/rds/', gerar de
#   forma 100% automatizada, separada por pesquisa e padronizada:
#     1. Um arquivo Excel (.xlsx) enxuto e navegável em 'banco_dados/excel/'
#        contendo Guia/Dicionário, Estatística Descritiva, Série Estadual e
#        Base Municipal organizada em abas temáticas com AutoFiltro;
#     2. Um relatório PDF (.pdf) em LaTeX ('banco_dados/pdf/') com arquitetura
#        visual fixa e comentários objetivos de ESTATÍSTICA DESCRITIVA;
#     3. O catálogo mestre 'dados/catalogo_banco_agro.rds' e '.json' com tamanhos,
#        cobertura temporal e links diretos para o módulo Banco de Dados do Lastro Norte.
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) {
    setwd(cand_dir)
    break
  }
}

suppressPackageStartupMessages({
  library(data.table)
  library(openxlsx)
  library(ggplot2)
  library(jsonlite)
})

dir.create("banco_dados/excel", recursive = TRUE, showWarnings = FALSE)
dir.create("banco_dados/pdf", recursive = TRUE, showWarnings = FALSE)
dir.create("banco_dados/build_tex/figuras", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# Formatadores numéricos e escapador LaTeX
# ------------------------------------------------------------------------------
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

fmt_var <- function(x, dec = 1) {
  v <- suppressWarnings(as.numeric(x))
  ifelse(is.na(v) | !is.finite(v), "—",
         paste0(ifelse(v > 0, "+", ""), formatC(round(v, dec), format = "f", digits = dec, big.mark = ".", decimal.mark = ","), "%"))
}

fmt_var_tex <- function(x, dec = 1) {
  esc_tex(fmt_var(x, dec))
}

esc_tex <- function(x) {
  s <- as.character(x)
  s[is.na(s)] <- "—"
  s <- gsub("\\\\", "\\\\textbackslash{}", s)
  s <- gsub("([#$%&_{}])", "\\\\\\1", s, perl = TRUE)
  s <- gsub("~", "\\\\textasciitilde{}", s, fixed = TRUE)
  s <- gsub("^", "\\\\textasciicircum{}", s, fixed = TRUE)
  s
}

trunc_str <- function(x, n = 42) {
  s <- as.character(x)
  ifelse(nchar(s) > n, paste0(substr(s, 1, n - 1), "..."), s)
}

# ------------------------------------------------------------------------------
# Cálculo padronizado de estatísticas descritivas de uma série temporal
# ------------------------------------------------------------------------------
calc_descritiva_serie <- function(nome_ind, periodos, valores, dec = 1) {
  ok <- !is.na(valores) & is.finite(valores)
  p <- as.character(periodos[ok])
  v <- as.numeric(valores[ok])
  if (length(v) == 0) return(NULL)
  i_min <- which.min(v)[1]
  i_max <- which.max(v)[1]
  media <- mean(v)
  mediana <- median(v)
  dp <- if (length(v) > 1) sd(v) else 0
  cv <- if (!is.na(media) && abs(media) > 1e-9) (dp / abs(media)) * 100 else NA_real_
  v_ini <- v[1]; v_fim <- tail(v, 1)
  var_total <- if (abs(v_ini) > 1e-9) ((v_fim / v_ini) - 1) * 100 else NA_real_
  var_ult <- if (length(v) >= 2 && abs(v[length(v) - 1]) > 1e-9) ((v_fim / v[length(v) - 1]) - 1) * 100 else NA_real_

  data.frame(
    Indicador = nome_ind,
    N_Obs = length(v),
    Periodo_Inicial = p[1],
    Valor_Inicial = round(v_ini, dec),
    Minimo = round(v[i_min], dec),
    Periodo_Min = p[i_min],
    Media = round(media, dec),
    Mediana = round(mediana, dec),
    Desvio_Padrao = round(dp, dec),
    Coef_Variacao_Pct = round(cv, 1),
    Maximo = round(v[i_max], dec),
    Periodo_Max = p[i_max],
    Ultimo_Periodo = tail(p, 1),
    Ultimo_Valor = round(v_fim, dec),
    Var_Ultimo_Periodo_Pct = round(var_ult, 2),
    Var_Acumulada_Serie_Pct = round(var_total, 1),
    Decimais = dec,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Tema gráfico padronizado para os PDFs de Estatística Descritiva
# ------------------------------------------------------------------------------
tema_pdf_dados <- function() {
  theme_minimal(base_size = 9.5) +
    theme(
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.grid.major.y = element_line(color = "#E2E8F0", linewidth = 0.35, linetype = "dotted"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line.x = element_line(color = "#0F2537", linewidth = 0.4),
      plot.title = element_text(face = "bold", size = 10, color = "#0F2537", hjust = 0),
      plot.subtitle = element_text(size = 8, color = "#475569", hjust = 0, margin = margin(b = 6)),
      axis.title = element_text(size = 8, color = "#475569", face = "bold"),
      axis.text = element_text(size = 7.5, color = "#334155"),
      plot.margin = margin(6, 8, 6, 4)
    )
}

salvar_fig_serie <- function(df_s, col_x, col_y, titulo, subtitulo, ylab_txt, arq_pdf) {
  d <- df_s[!is.na(df_s[[col_y]]) & is.finite(df_s[[col_y]]), , drop = FALSE]
  d$x_num <- seq_len(nrow(d))
  media_hist <- mean(d[[col_y]], na.rm = TRUE)
  idx_ticks <- unique(round(seq(1, nrow(d), length.out = min(7, nrow(d)))))

  p <- ggplot(d, aes(x = x_num, y = .data[[col_y]])) +
    geom_area(fill = "#0F2537", alpha = 0.08) +
    geom_hline(yintercept = media_hist, linetype = "dashed", color = "#C8942B", linewidth = 0.55) +
    geom_line(color = "#0F2537", linewidth = 0.9) +
    geom_point(data = d[c(1, nrow(d)), , drop = FALSE], color = "#C8942B", size = 2.0) +
    scale_x_continuous(breaks = idx_ticks, labels = as.character(d[[col_x]][idx_ticks])) +
    scale_y_continuous(labels = function(v) fmt_br(v, ifelse(max(abs(v), na.rm = TRUE) >= 100, 0, 1))) +
    labs(title = titulo, subtitle = paste0(subtitulo, " (linha tracejada = média histórica)"), x = NULL, y = ylab_txt) +
    tema_pdf_dados() +
    theme(axis.text.x = element_text(angle = 25, hjust = 1))

  ggsave(arq_pdf, plot = p, width = 4.6, height = 2.85, units = "in", device = "pdf")
}

salvar_fig_barras <- function(df_b, col_cat, col_val, titulo, subtitulo, xlab_txt, arq_pdf) {
  d <- head(df_b[!is.na(df_b[[col_val]]) & df_b[[col_val]] > 0, , drop = FALSE], 8)
  rots <- make.unique(trunc_str(d[[col_cat]], 26), sep = " · ")
  d$Rotulo_Cat <- factor(rots, levels = rev(rots))

  p <- ggplot(d, aes(x = Rotulo_Cat, y = .data[[col_val]])) +
    geom_col(fill = "#0F2537", width = 0.68) +
    coord_flip() +
    scale_y_continuous(labels = function(v) fmt_br(v, ifelse(max(abs(v), na.rm = TRUE) >= 100, 0, 1)),
                       expand = expansion(mult = c(0, 0.12))) +
    labs(title = titulo, subtitle = subtitulo, x = NULL, y = xlab_txt) +
    tema_pdf_dados() +
    theme(panel.grid.major.x = element_line(color = "#E2E8F0", linewidth = 0.35, linetype = "dotted"),
          panel.grid.major.y = element_blank())

  ggsave(arq_pdf, plot = p, width = 4.6, height = 2.85, units = "in", device = "pdf")
}

# ------------------------------------------------------------------------------
# Construtor Excel enxuto e padronizado (openxlsx)
# ------------------------------------------------------------------------------
gerar_excel_padronizado <- function(meta, dic, desc_df, abas_dados, caminho_xlsx) {
  wb <- createWorkbook(creator = "Lastro Norte")
  modifyBaseFont(wb, fontSize = 10, fontName = "Calibri")

  st_hdr <- createStyle(fontColour = "#FFFFFF", fgFill = "#0F2537", halign = "left",
                        valign = "center", textDecoration = "bold", border = "Bottom",
                        borderColour = "#C8942B", borderStyle = "medium")
  st_title <- createStyle(fontSize = 13, textDecoration = "bold", fontColour = "#0F2537")
  st_sub   <- createStyle(fontSize = 10, textDecoration = "bold", fontColour = "#9A6C11")
  st_num_int <- createStyle(numFmt = "#,##0")
  st_num_dec <- createStyle(numFmt = "#,##0.00")

  # Aba 1: Guia e Dicionário
  addWorksheet(wb, "01_Guia_e_Dicionario", gridLines = TRUE)
  guia_df <- data.frame(
    Campo = c("Sigla da Pesquisa", "Nome Oficial", "Instituição Produtora", "Periodicidade",
              "Abrangência Territorial", "Início da Série no Tocantins", "Último Período Disponível",
              "Registros na Base Estadual", "Registros na Base Municipal", "Data de Extração/Atualização",
              "Nota Metodológica Territorial"),
    Informacao = c(meta$sigla, meta$nome_completo, meta$instituicao, meta$periodicidade,
                   meta$abrangencia, meta$primeiro_periodo, meta$ultimo_periodo,
                   fmt_int(meta$total_registros_est), fmt_int(meta$total_registros_mun),
                   meta$atualizado_em,
                   if (!is.null(meta$nota_municipal)) meta$nota_municipal else "Contém séries integrais em nível Estadual (UF = Tocantins) e Municipal (139 municípios, registros ativos/não-nulos para máxima eficiência).")
  )
  writeData(wb, 1, paste0(meta$sigla, " — ", meta$nome_completo, " (Tocantins)"), startRow = 1, startCol = 1)
  addStyle(wb, 1, st_title, rows = 1, cols = 1)
  writeData(wb, 1, "Ficha Técnica do Arquivo", startRow = 3, startCol = 1)
  addStyle(wb, 1, st_sub, rows = 3, cols = 1)
  writeData(wb, 1, guia_df, startRow = 4, startCol = 1, headerStyle = st_hdr)

  r_dic <- nrow(guia_df) + 7
  writeData(wb, 1, "Dicionário de Variáveis", startRow = r_dic - 1, startCol = 1)
  addStyle(wb, 1, st_sub, rows = r_dic - 1, cols = 1)
  writeData(wb, 1, dic, startRow = r_dic, startCol = 1, headerStyle = st_hdr)

  r_mapa <- r_dic + nrow(dic) + 3
  mapa_abas <- data.frame(
    Aba = c("01_Guia_e_Dicionario", "02_Estatistica_Descritiva", names(abas_dados)),
    Conteudo = c("Identificação da pesquisa, cobertura histórica e dicionário de variáveis",
                 "Medidas de posição, dispersão, extremos e variação acumulada das séries principais",
                 vapply(abas_dados, function(x) attr(x, "descricao_aba") %||% "Base de dados estruturada com filtro rápido", "")),
    Linhas = c(nrow(dic), nrow(desc_df), vapply(abas_dados, nrow, 0L))
  )
  writeData(wb, 1, "Mapa de Navegação das Planilhas", startRow = r_mapa - 1, startCol = 1)
  addStyle(wb, 1, st_sub, rows = r_mapa - 1, cols = 1)
  writeData(wb, 1, mapa_abas, startRow = r_mapa, startCol = 1, headerStyle = st_hdr)
  setColWidths(wb, 1, cols = 1:3, widths = c(32, 78, 16))

  # Aba 2: Estatística Descritiva
  addWorksheet(wb, "02_Estatistica_Descritiva", gridLines = TRUE)
  desc_clean <- desc_df[, setdiff(names(desc_df), "Decimais"), drop = FALSE]
  writeData(wb, 2, desc_clean, startRow = 1, startCol = 1, headerStyle = st_hdr, withFilter = TRUE)
  freezePane(wb, 2, firstRow = TRUE)
  setColWidths(wb, 2, cols = seq_len(ncol(desc_clean)), widths = "auto")

  # Abas temáticas de dados (Estaduais e Municipais enxutas)
  for (nm in names(abas_dados)) {
    nm_curto <- substr(nm, 1, 31)
    df_aba <- as.data.frame(abas_dados[[nm]])
    addWorksheet(wb, nm_curto, gridLines = TRUE)
    writeData(wb, nm_curto, df_aba, startRow = 1, startCol = 1, headerStyle = st_hdr, withFilter = nrow(df_aba) > 0)
    freezePane(wb, nm_curto, firstRow = TRUE)

    # Formatação leve apenas nas colunas numéricas (sem explodir XML para bases > 50k linhas)
    if (nrow(df_aba) > 0 && nrow(df_aba) <= 60000) {
      for (j in seq_len(ncol(df_aba))) {
        col_nm <- names(df_aba)[j]
        if (is.numeric(df_aba[[j]]) && !grepl("^(Ano|Mes|Trimestre|Cod)", col_nm)) {
          eh_int <- all(is.na(df_aba[[j]]) | abs(df_aba[[j]] - round(df_aba[[j]])) < 1e-6)
          addStyle(wb, nm_curto, if (eh_int) st_num_int else st_num_dec,
                   rows = 2:(nrow(df_aba) + 1), cols = j, gridExpand = TRUE)
        }
      }
    }
    larguras <- pmin(pmax(nchar(names(df_aba)) + 4, 12), 34)
    setColWidths(wb, nm_curto, cols = seq_len(ncol(df_aba)), widths = larguras)
  }

  saveWorkbook(wb, caminho_xlsx, overwrite = TRUE)
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
rotular_aba <- function(df, desc) { attr(df, "descricao_aba") <- desc; df }

# ------------------------------------------------------------------------------
# Helpers LaTeX para tabelas padronizadas
# ------------------------------------------------------------------------------
gerar_kpis_tex <- function(k1_rot, k1_val, k2_rot, k2_val, k3_rot, k3_val, k4_rot, k4_val) {
  sprintf(
    "\\noindent\\begin{tabularx}{\\textwidth}{@{}*{4}{>{\\raggedright\\arraybackslash}X}@{}}
\\toprule
{\\scriptsize\\bfseries\\textcolor{lngray}{%s}} & {\\scriptsize\\bfseries\\textcolor{lngray}{%s}} & {\\scriptsize\\bfseries\\textcolor{lngray}{%s}} & {\\scriptsize\\bfseries\\textcolor{lngray}{%s}} \\\\[2pt]
{\\large\\bfseries\\textcolor{lnnavy}{%s}} & {\\large\\bfseries\\textcolor{lnnavy}{%s}} & {\\large\\bfseries\\textcolor{lnnavy}{%s}} & {\\large\\bfseries\\textcolor{lngolddeep}{%s}} \\\\
\\bottomrule
\\end{tabularx}\\vspace{4pt}",
    esc_tex(toupper(k1_rot)), esc_tex(toupper(k2_rot)), esc_tex(toupper(k3_rot)), esc_tex(toupper(k4_rot)),
    esc_tex(k1_val), esc_tex(k2_val), esc_tex(k3_val), esc_tex(k4_val)
  )
}

gerar_tabela_estatisticas_tex <- function(desc_df) {
  linhas <- character(nrow(desc_df))
  for (i in seq_len(nrow(desc_df))) {
    r <- desc_df[i, ]
    d <- r$Decimais
    bg <- if (i %% 2 == 0) "\\rowcolor{lnrow}" else ""
    linhas[i] <- sprintf(
      "%s %s & %s & %s (%s) & %s & %s & %s & %s\\%% & %s (%s) & \\textbf{%s} \\\\",
      bg,
      esc_tex(r$Indicador),
      fmt_int(r$N_Obs),
      esc_tex(fmt_br(r$Minimo, d)), esc_tex(r$Periodo_Min),
      esc_tex(fmt_br(r$Media, d)),
      esc_tex(fmt_br(r$Mediana, d)),
      esc_tex(fmt_br(r$Desvio_Padrao, d)),
      esc_tex(fmt_br(r$Coef_Variacao_Pct, 1)),
      esc_tex(fmt_br(r$Maximo, d)), esc_tex(r$Periodo_Max),
      esc_tex(fmt_br(r$Ultimo_Valor, d))
    )
  }
  paste0(
    "{\\footnotesize\n\\begin{tabularx}{\\textwidth}{@{}Y r r r r r r r r@{}}\n\\toprule\n",
    "\\textbf{Série / Indicador} & \\textbf{N} & \\textbf{Mínimo} & \\textbf{Média} & \\textbf{Mediana} & \\textbf{Desv.Pad.} & \\textbf{CV} & \\textbf{Máximo} & \\textbf{Último} \\\\\n\\midrule\n",
    paste(linhas, collapse = "\n"),
    "\n\\bottomrule\n\\end{tabularx}\n}\n"
  )
}

gerar_tabela_generica_tex <- function(df_in, col_align, nomes_cab, max_linhas = 14) {
  d <- head(df_in, max_linhas)
  linhas <- character(nrow(d))
  for (i in seq_len(nrow(d))) {
    vals <- vapply(seq_len(ncol(d)), function(j) esc_tex(d[i, j]), "")
    bg <- if (i %% 2 == 0) "\\rowcolor{lnrow} " else ""
    linhas[i] <- paste0(bg, paste(vals, collapse = " & "), " \\\\")
  }
  cab <- paste(sprintf("\\textbf{%s}", esc_tex(nomes_cab)), collapse = " & ")
  paste0(
    "{\\footnotesize\n\\begin{tabularx}{\\textwidth}{@{}" , col_align, "@{}}\n\\toprule\n",
    cab, " \\\\\n\\midrule\n",
    paste(linhas, collapse = "\n"),
    "\n\\bottomrule\n\\end{tabularx}\n}\n"
  )
}

selecionar_marcos_e_recentes <- function(df_crono, n_ultimos = 10) {
  n <- nrow(df_crono)
  if (n <= (n_ultimos + 4)) return(df_crono)
  marcos <- unique(c(1, round(n * 0.25), round(n * 0.50), round(n * 0.75), seq(max(1, n - n_ultimos + 1), n)))
  df_crono[sort(marcos), , drop = FALSE]
}

compilar_pdf_pesquisa <- function(id_pesq, campos_subst) {
  tpl <- paste(readLines("templates_dados/template_relatorio_dados_agro.tex", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  tex_str <- tpl
  for (ch in names(campos_subst)) {
    tex_str <- gsub(paste0("%%", ch, "%%"), campos_subst[[ch]], tex_str, fixed = TRUE)
  }
  arq_tex <- sprintf("banco_dados/build_tex/%s_tocantins.tex", id_pesq)
  writeLines(enc2utf8(tex_str), arq_tex, useBytes = TRUE)

  pdflatex_bin <- Sys.which("pdflatex")
  if (!nzchar(pdflatex_bin) && file.exists("C:/Program Files/MiKTeX/miktex/bin/x64/pdflatex.exe")) {
    pdflatex_bin <- "C:/Program Files/MiKTeX/miktex/bin/x64/pdflatex.exe"
  }
  # Duas passagens para resolver \pageref{LastPage}
  for (pass in 1:2) {
    system2(pdflatex_bin,
            args = c("-interaction=nonstopmode", "-halt-on-error", "-output-directory=banco_dados/build_tex", arq_tex),
            stdout = FALSE, stderr = FALSE)
  }
  pdf_gerado <- sprintf("banco_dados/build_tex/%s_tocantins.pdf", id_pesq)
  pdf_final  <- sprintf("banco_dados/pdf/%s_tocantins.pdf", id_pesq)
  if (file.exists(pdf_gerado)) {
    file.copy(pdf_gerado, pdf_final, overwrite = TRUE)
    return(TRUE)
  }
  FALSE
}

# ==============================================================================
# PROCESSADORES ESPECÍFICOS DE CADA UMA DAS 8 PESQUISAS (SEM MISTURAR BASES)
# ==============================================================================
processar_pesquisa_individual <- function(id_pesq) {
  arq_rds <- sprintf("banco_dados/rds/%s_tocantins.rds", id_pesq)
  if (!file.exists(arq_rds)) stop("RDS ausente: ", arq_rds)
  obj <- readRDS(arq_rds)
  meta <- obj$metadados
  dic  <- obj$dicionario
  est  <- as.data.table(obj$estadual)
  mun  <- if (!is.null(obj$municipal)) as.data.table(obj$municipal) else NULL

  fig1_path <- sprintf("banco_dados/build_tex/figuras/%s_serie.pdf", id_pesq)
  fig2_path <- sprintf("banco_dados/build_tex/figuras/%s_estrutura.pdf", id_pesq)

  # ----------------------------------------------------------------------------
  # 1. PAM
  # ----------------------------------------------------------------------------
  if (id_pesq == "pam") {
    tot_uf <- est[Cod_Cultura == "0"][order(Ano)]
    prod_uf <- est[Cod_Cultura != "0", .(Producao_Mil_Ton = sum(Quantidade_Produzida_Ton, na.rm = TRUE) / 1000), by = Ano]
    s_anual <- merge(tot_uf[, .(Ano, Area_Plantada_Mil_Ha = Area_Plantada_Ha / 1000,
                                Area_Colhida_Mil_Ha = Area_Colhida_Ha / 1000,
                                Valor_Mi_RS = Valor_Producao_Mil_RS / 1000)],
                     prod_uf, by = "Ano", all.x = TRUE)[order(Ano)]
    s_anual[, Var_Area_Pct := (Area_Colhida_Mil_Ha / shift(Area_Colhida_Mil_Ha) - 1) * 100]

    desc_df <- rbind(
      calc_descritiva_serie("Área Colhida Total (Mil ha)", s_anual$Ano, s_anual$Area_Colhida_Mil_Ha, 1),
      calc_descritiva_serie("Área Plantada Total (Mil ha)", s_anual$Ano, s_anual$Area_Plantada_Mil_Ha, 1),
      calc_descritiva_serie("Produção Física Agregada (Mil t)", s_anual$Ano, s_anual$Producao_Mil_Ton, 1),
      calc_descritiva_serie("Valor Nominal pós-Real 1995+ (R$ Mi)", s_anual[Ano >= 1995]$Ano, s_anual[Ano >= 1995]$Valor_Mi_RS, 1)
    )

    ult_ano <- max(est$Ano, na.rm = TRUE)
    cult_ult <- est[Ano == ult_ano & Cod_Cultura != "0"][order(-Valor_Producao_Mil_RS)]
    cult_ult[, Valor_Mi_RS := Valor_Producao_Mil_RS / 1000]
    tot_val_ult <- sum(cult_ult$Valor_Mi_RS, na.rm = TRUE)
    cult_ult[, Part_Valor_Pct := if (tot_val_ult > 0) round(Valor_Mi_RS / tot_val_ult * 100, 2) else 0]

    mun_tot_ult <- mun[Ano == ult_ano & Cod_Cultura == "0"][order(-Valor_Producao_Mil_RS)]
    tot_mun_v <- sum(mun_tot_ult$Valor_Producao_Mil_RS, na.rm = TRUE)
    mun_tot_ult[, `:=`(
      Posicao = seq_len(.N),
      Valor_Mi_RS = round(Valor_Producao_Mil_RS / 1000, 2),
      Part_Pct = if (tot_mun_v > 0) round(Valor_Producao_Mil_RS / tot_mun_v * 100, 2) else 0
    )]
    cr5 <- sum(head(mun_tot_ult$Part_Pct, 5), na.rm = TRUE)
    cr10 <- sum(head(mun_tot_ult$Part_Pct, 10), na.rm = TRUE)

    salvar_fig_serie(as.data.frame(s_anual), "Ano", "Area_Colhida_Mil_Ha",
                     "Área Colhida Total das Lavouras no Tocantins",
                     sprintf("Série anual %s–%s (Mil hectares)", meta$primeiro_periodo, meta$ultimo_periodo),
                     "Mil hectares", fig1_path)
    salvar_fig_barras(as.data.frame(cult_ult), "Cultura", "Valor_Mi_RS",
                      sprintf("Principais Culturas por Valor Bruto (%d)", ult_ano),
                      "Participação nominal em R$ Milhões", "R$ Milhões", fig2_path)

    r1 <- desc_df[1, ]; r3 <- desc_df[3, ]; r4 <- desc_df[4, ]
    texto <- sprintf(
      "A série histórica da \\textbf{Produção Agrícola Municipal (PAM/IBGE)} para o Tocantins abrange \\textbf{%d anos} consecutivos (%s a %s), totalizando %s registros estaduais e %s registros municipais ativos. A área colhida total no Estado passou de \\textbf{%s mil ha} em %s para \\textbf{%s mil ha} em %s (variação acumulada de %s), registrando média histórica de %s mil ha, mediana de %s mil ha e coeficiente de variação de %s\\%%.\n\nNo ano de referência mais recente (%s), o volume físico somado das lavouras atingiu \\textbf{%s mil toneladas} e o valor bruto nominal da produção alcançou \\textbf{R\\$ %s milhões}. Na desagregação territorial entre os %d municípios com produção registrada em %d, os 5 maiores municípios responderam por \\textbf{%s\\%%} do valor agrícola estadual (CR5) e os 10 maiores concentraram \\textbf{%s\\%%} (CR10), liderados por %s (%s\\%%) e %s (%s\\%%).",
      r1$N_Obs, meta$primeiro_periodo, meta$ultimo_periodo, fmt_int(nrow(est)), fmt_int(nrow(mun)),
      fmt_br(r1$Valor_Inicial, 1), r1$Periodo_Inicial, fmt_br(r1$Ultimo_Valor, 1), r1$Ultimo_Periodo, fmt_var_tex(r1$Var_Acumulada_Serie_Pct, 1),
      fmt_br(r1$Media, 1), fmt_br(r1$Mediana, 1), fmt_br(r1$Coef_Variacao_Pct, 1),
      ult_ano, fmt_br(r3$Ultimo_Valor, 1), fmt_br(r4$Ultimo_Valor, 1),
      nrow(mun_tot_ult), ult_ano, fmt_br(cr5, 1), fmt_br(cr10, 1),
      esc_tex(mun_tot_ult$Municipio[1]), fmt_br(mun_tot_ult$Part_Pct[1], 1),
      esc_tex(mun_tot_ult$Municipio[2]), fmt_br(mun_tot_ult$Part_Pct[2], 1)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_anual), 10)
    tab_cron <- data.frame(
      Ano = as.character(cron_sel$Ano),
      Area_Plant = fmt_br(cron_sel$Area_Plantada_Mil_Ha, 1),
      Area_Colh = fmt_br(cron_sel$Area_Colhida_Mil_Ha, 1),
      Prod_Mil_T = fmt_br(cron_sel$Producao_Mil_Ton, 1),
      Valor_Mi = fmt_br(cron_sel$Valor_Mi_RS, 1),
      Var_Area = fmt_var(cron_sel$Var_Area_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Pos = paste0(head(mun_tot_ult$Posicao, 12), "º"),
      Municipio = head(mun_tot_ult$Municipio, 12),
      Area_Colh_Ha = fmt_int(head(mun_tot_ult$Area_Colhida_Ha, 12)),
      Valor_Mi_RS = fmt_br(head(mun_tot_ult$Valor_Mi_RS, 12), 2),
      Part_UF = paste0(fmt_br(head(mun_tot_ult$Part_Pct, 12), 2), "%")
    )

    abas_xl <- list(
      "03_Estadual_Totais_Anuais" = rotular_aba(s_anual, "Série anual agregada do Tocantins (área, volume e valor)"),
      "04_Estadual_Por_Cultura"   = rotular_aba(est[Cod_Cultura != "0"], "Série histórica estadual aberta por cultura temporária e permanente"),
      "05_Ranking_Municipios_Rec" = rotular_aba(mun_tot_ult[, .(Posicao, Cod_IBGE, Municipio, Area_Plantada_Ha, Area_Colhida_Ha, Valor_Mi_RS, Part_Pct)], sprintf("Ranking completo dos municípios do Tocantins em %d", ult_ano)),
      "06_Municipal_Totais_Anuais"= rotular_aba(mun[Cod_Cultura == "0"], "Série histórica anual do total das lavouras nos 139 municípios"),
      "07_Municipal_Por_Cultura"  = rotular_aba(mun[Cod_Cultura != "0"], "Base municipal histórica enxuta (apenas lavouras com registro ativo no município/ano)")
    )

    kpis_tex <- gerar_kpis_tex("Janela Histórica", paste0(meta$primeiro_periodo, "–", meta$ultimo_periodo),
                               "Área Colhida Recente", paste0(fmt_br(r1$Ultimo_Valor, 1), " mil ha"),
                               "Volume Produzido", paste0(fmt_br(r3$Ultimo_Valor, 1), " mil t"),
                               "Valor da Produção", paste0("R$ ", fmt_br(r4$Ultimo_Valor, 1), " Mi"))
    tit_s5 <- sprintf("Distribuição Municipal da Produção Agrícola (%d — Top 12 Municípios)", ult_ano)
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "r Y r r r", c("Pos.", "Município", "Área Colhida (ha)", "Valor (R$ Mi)", "Part. UF"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "l r r r r r", c("Ano", "Área Plant. (mil ha)", "Área Colh. (mil ha)", "Produção (mil t)", "Valor (R$ Mi)", "Var. Área"), 16)
  }

  # ----------------------------------------------------------------------------
  # 2. PPM
  # ----------------------------------------------------------------------------
  else if (id_pesq == "ppm") {
    bov_s <- est[Categoria == "Efetivo de Rebanho" & grepl("^Bovino", Item, ignore.case = TRUE)][order(Ano)]
    vac_s <- est[Categoria == "Ordenha"][order(Ano)]
    lei_s <- est[Categoria == "Origem Animal" & grepl("Leite", Item, ignore.case = TRUE)][order(Ano)]
    ovo_s <- est[Categoria == "Origem Animal" & grepl("Ovos de galinha", Item, ignore.case = TRUE)][order(Ano)]

    s_anual <- Reduce(function(x, y) merge(x, y, by = "Ano", all = TRUE), list(
      bov_s[, .(Ano, Bovinos_Mil_Cab = Quantidade / 1000)],
      vac_s[, .(Ano, Vacas_Ord_Mil_Cab = Quantidade / 1000)],
      lei_s[, .(Ano, Leite_Milhoes_L = Quantidade / 1000)],
      ovo_s[, .(Ano, Ovos_Milhoes_Dz = Quantidade / 1000)]
    ))[order(Ano)]
    s_anual[, Var_Bov_Pct := (Bovinos_Mil_Cab / shift(Bovinos_Mil_Cab) - 1) * 100]

    desc_df <- rbind(
      calc_descritiva_serie("Rebanho Bovino (Mil cabeças)", s_anual$Ano, s_anual$Bovinos_Mil_Cab, 1),
      calc_descritiva_serie("Vacas Ordenhadas (Mil cabeças)", s_anual$Ano, s_anual$Vacas_Ord_Mil_Cab, 1),
      calc_descritiva_serie("Produção de Leite (Milhões de litros)", s_anual$Ano, s_anual$Leite_Milhoes_L, 1),
      calc_descritiva_serie("Ovos de Galinha (Milhões de dúzias)", s_anual$Ano, s_anual$Ovos_Milhoes_Dz, 2)
    )

    ult_ano <- max(est$Ano, na.rm = TRUE)
    reb_ult <- est[Ano == ult_ano & Categoria == "Efetivo de Rebanho"][order(-Quantidade)]
    reb_ult[, Mil_Cabecas := Quantidade / 1000]

    mun_bov <- mun[Ano == ult_ano & Categoria == "Efetivo de Rebanho" & grepl("^Bovino", Item, ignore.case = TRUE)][order(-Quantidade)]
    tot_bov <- sum(mun_bov$Quantidade, na.rm = TRUE)
    mun_bov[, `:=`(Posicao = seq_len(.N), Part_Pct = if (tot_bov > 0) round(Quantidade / tot_bov * 100, 2) else 0)]
    cr5 <- sum(head(mun_bov$Part_Pct, 5), na.rm = TRUE)
    cr10 <- sum(head(mun_bov$Part_Pct, 10), na.rm = TRUE)

    salvar_fig_serie(as.data.frame(s_anual), "Ano", "Bovinos_Mil_Cab",
                     "Evolução do Efetivo Bovino no Tocantins",
                     sprintf("Série anual %s–%s (Mil cabeças em 31/12)", meta$primeiro_periodo, meta$ultimo_periodo),
                     "Mil cabeças", fig1_path)
    salvar_fig_barras(as.data.frame(reb_ult), "Item", "Mil_Cabecas",
                      sprintf("Efetivo dos Rebanhos por Espécie (%d)", ult_ano),
                      "Estoque estadual em mil cabeças/aves", "Mil cabeças", fig2_path)

    r1 <- desc_df[1, ]; r3 <- desc_df[3, ]
    texto <- sprintf(
      "A \\textbf{Pesquisa da Pecuária Municipal (PPM/IBGE)} documenta %d anos de evolução dos rebanhos e da produção animal no Tocantins (%s a %s). O efetivo bovino estadual expandiu-se de \\textbf{%s mil cabeças} em %s para \\textbf{%s mil cabeças} em %s (%s no acumulado da série), apresentando média histórica de %s mil cabeças, mediana de %s mil cabeças e desvio-padrão de %s mil cabeças (CV de %s\\%%).\n\nNa produção anual de origem animal, o volume de leite atingiu \\textbf{%s milhões de litros} em %s (média histórica de %s milhões L). Entre os %d municípios tocantinenses, os 5 maiores detentores de rebanho bovino reúnem \\textbf{%s\\%%} do plantel estadual (CR5) e os 10 maiores somam \\textbf{%s\\%%} (CR10), destacando-se %s (%s cabeças; %s\\%%) e %s (%s cabeças; %s\\%%).",
      r1$N_Obs, meta$primeiro_periodo, meta$ultimo_periodo,
      fmt_br(r1$Valor_Inicial, 1), r1$Periodo_Inicial, fmt_br(r1$Ultimo_Valor, 1), r1$Ultimo_Periodo, fmt_var_tex(r1$Var_Acumulada_Serie_Pct, 1),
      fmt_br(r1$Media, 1), fmt_br(r1$Mediana, 1), fmt_br(r1$Desvio_Padrao, 1), fmt_br(r1$Coef_Variacao_Pct, 1),
      fmt_br(r3$Ultimo_Valor, 1), r3$Ultimo_Periodo, fmt_br(r3$Media, 1),
      nrow(mun_bov), fmt_br(cr5, 1), fmt_br(cr10, 1),
      esc_tex(mun_bov$Municipio[1]), fmt_int(mun_bov$Quantidade[1]), fmt_br(mun_bov$Part_Pct[1], 2),
      esc_tex(mun_bov$Municipio[2]), fmt_int(mun_bov$Quantidade[2]), fmt_br(mun_bov$Part_Pct[2], 2)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_anual), 10)
    tab_cron <- data.frame(
      Ano = as.character(cron_sel$Ano),
      Bovinos = fmt_br(cron_sel$Bovinos_Mil_Cab, 1),
      Vacas = fmt_br(cron_sel$Vacas_Ord_Mil_Cab, 1),
      Leite = fmt_br(cron_sel$Leite_Milhoes_L, 1),
      Ovos = fmt_br(cron_sel$Ovos_Milhoes_Dz, 2),
      Var_Bov = fmt_var(cron_sel$Var_Bov_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Pos = paste0(head(mun_bov$Posicao, 12), "º"),
      Municipio = head(mun_bov$Municipio, 12),
      Cabecas = fmt_int(head(mun_bov$Quantidade, 12)),
      Part_UF = paste0(fmt_br(head(mun_bov$Part_Pct, 12), 2), "%")
    )

    abas_xl <- list(
      "03_Estadual_Rebanhos_Ordenha" = rotular_aba(est[Categoria %in% c("Efetivo de Rebanho", "Ordenha")], "Série estadual anual dos efetivos pecuários e vacas ordenhadas"),
      "04_Estadual_Origem_Aquic"     = rotular_aba(est[Categoria %in% c("Origem Animal", "Aquicultura")], "Série estadual anual de produtos de origem animal e aquicultura"),
      "05_Ranking_Mun_Bovinos"       = rotular_aba(mun_bov[, .(Posicao, Cod_IBGE, Municipio, Quantidade, Part_Pct)], sprintf("Ranking municipal do efetivo bovino em %d", ult_ano)),
      "06_Municipal_Rebanhos"        = rotular_aba(mun[Categoria %in% c("Efetivo de Rebanho", "Ordenha")], "Base municipal histórica de efetivos de rebanho e vacas ordenhadas"),
      "07_Municipal_Origem_Aquic"    = rotular_aba(mun[Categoria %in% c("Origem Animal", "Aquicultura")], "Base municipal histórica de origem animal e aquicultura")
    )

    kpis_tex <- gerar_kpis_tex("Janela Histórica", paste0(meta$primeiro_periodo, "–", meta$ultimo_periodo),
                               "Rebanho Bovino", paste0(fmt_br(r1$Ultimo_Valor / 1000, 2), " Mi cab."),
                               "Leite Anual", paste0(fmt_br(r3$Ultimo_Valor, 1), " Mi L"),
                               "Concentração CR10", paste0(fmt_br(cr10, 1), "% dos mun."))
    tit_s5 <- sprintf("Distribuição Municipal do Rebanho Bovino (%d — Top 12 Municípios)", ult_ano)
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "r Y r r", c("Pos.", "Município", "Efetivo Bovino (cabeças)", "Part. UF"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "l r r r r r", c("Ano", "Bovinos (mil cab.)", "Vacas Ord. (mil)", "Leite (Mi L)", "Ovos (Mi dz)", "Var. Bov."), 16)
  }

  # ----------------------------------------------------------------------------
  # 3. LSPA
  # ----------------------------------------------------------------------------
  else if (id_pesq == "lspa") {
    est_limpo <- est[!grepl("^Total", Produto, ignore.case = TRUE)]
    # Último levantamento de cada ano para comparação interanual consistente + série mensal
    ult_mes_por_ano <- est_limpo[, .(Max_Mes_Cod = max(Mes_Codigo)), by = Ano]
    s_anual <- est_limpo[Mes_Codigo %in% ult_mes_por_ano$Max_Mes_Cod, .(
      Mes_Ref = Mes_Codigo[1],
      Area_Plantada_Mil_Ha = sum(Area_Plantada_Ha, na.rm = TRUE) / 1000,
      Area_Colhida_Mil_Ha = sum(Area_Colhida_Ha, na.rm = TRUE) / 1000,
      Producao_Mil_Ton = sum(Producao_Estimada_Ton, na.rm = TRUE) / 1000
    ), by = Ano][order(Ano)]
    s_anual[, Var_Prod_Pct := (Producao_Mil_Ton / shift(Producao_Mil_Ton) - 1) * 100]

    desc_df <- rbind(
      calc_descritiva_serie("Produção Estimada Anualizada (Mil t)", s_anual$Ano, s_anual$Producao_Mil_Ton, 1),
      calc_descritiva_serie("Área Colhida Estimada (Mil ha)", s_anual$Ano, s_anual$Area_Colhida_Mil_Ha, 1),
      calc_descritiva_serie("Área Plantada Estimada (Mil ha)", s_anual$Ano, s_anual$Area_Plantada_Mil_Ha, 1)
    )

    ult_mc <- max(est_limpo$Mes_Codigo)
    ult_rot <- est_limpo[Mes_Codigo == ult_mc, Mes_Nome][1]
    ult_df <- est_limpo[Mes_Codigo == ult_mc][order(-Producao_Estimada_Ton)]
    ult_df[, Producao_Mil_Ton := Producao_Estimada_Ton / 1000]
    tot_p <- sum(ult_df$Producao_Mil_Ton, na.rm = TRUE)
    ult_df[, Part_Pct := if (tot_p > 0) round(Producao_Mil_Ton / tot_p * 100, 2) else 0]

    salvar_fig_serie(as.data.frame(s_anual), "Ano", "Producao_Mil_Ton",
                     "Estimativa de Produção Agrícola no Tocantins (LSPA)",
                     "Fechamento anual / último levantamento disponível por ano (Mil t)",
                     "Mil toneladas", fig1_path)
    salvar_fig_barras(as.data.frame(ult_df), "Produto", "Producao_Mil_Ton",
                      sprintf("Culturas Monitoradas no Levantamento Recente (%s)", ult_rot),
                      "Volume estimado em mil toneladas", "Mil toneladas", fig2_path)

    r1 <- desc_df[1, ]; r2 <- desc_df[2, ]
    n_meses <- length(unique(est$Mes_Codigo))
    texto <- sprintf(
      "O \\textbf{Levantamento Sistemático da Produção Agrícola (LSPA/IBGE)} soma \\textbf{%d competências mensais} acompanhadas para o Tocantins desde %s até %s (%s registros). Considerando o fechamento anual de cada safra civil, o volume estimado passou de \\textbf{%s mil t} (%s) para \\textbf{%s mil t} (%s), com média de %s mil t, mediana de %s mil t e coeficiente de variação de %s\\%%.\n\nNo levantamento mensal mais recente (%s), a área colhida estimada soma \\textbf{%s mil ha} e o volume total alcança \\textbf{%s mil t}, concentrado principalmente em %s (%s mil t; %s\\%%) e %s (%s mil t; %s\\%%). Conforme metodologia oficial do IBGE, o LSPA é divulgado estritamente em âmbito estadual (UF).",
      n_meses, esc_tex(meta$primeiro_periodo), esc_tex(meta$ultimo_periodo), fmt_int(nrow(est)),
      fmt_br(r1$Valor_Inicial, 1), r1$Periodo_Inicial, fmt_br(r1$Ultimo_Valor, 1), r1$Ultimo_Periodo,
      fmt_br(r1$Media, 1), fmt_br(r1$Mediana, 1), fmt_br(r1$Coef_Variacao_Pct, 1),
      esc_tex(ult_rot), fmt_br(r2$Ultimo_Valor, 1), fmt_br(tot_p, 1),
      esc_tex(ult_df$Produto[1]), fmt_br(ult_df$Producao_Mil_Ton[1], 1), fmt_br(ult_df$Part_Pct[1], 1),
      esc_tex(ult_df$Produto[2]), fmt_br(ult_df$Producao_Mil_Ton[2], 1), fmt_br(ult_df$Part_Pct[2], 1)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_anual), 10)
    tab_cron <- data.frame(
      Ano = as.character(cron_sel$Ano),
      Mes_Ref = cron_sel$Mes_Ref,
      Area_Plant = fmt_br(cron_sel$Area_Plantada_Mil_Ha, 1),
      Area_Colh = fmt_br(cron_sel$Area_Colhida_Mil_Ha, 1),
      Prod_Mil_T = fmt_br(cron_sel$Producao_Mil_Ton, 1),
      Var_Prod = fmt_var(cron_sel$Var_Prod_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Cultura = head(ult_df$Produto, 12),
      Area_Colh_Ha = fmt_int(head(ult_df$Area_Colhida_Ha, 12)),
      Producao_Ton = fmt_int(head(ult_df$Producao_Estimada_Ton, 12)),
      Rend_Kg_Ha = fmt_int(head(ult_df$Rendimento_Medio_Kg_Ha, 12)),
      Part_Pct = paste0(fmt_br(head(ult_df$Part_Pct, 12), 2), "%")
    )

    abas_xl <- list(
      "03_Fechamento_Anual_LSPA"  = rotular_aba(s_anual, "Síntese anual considerando o último levantamento mensal de cada ano"),
      "04_Ultima_Competencia_TO"  = rotular_aba(ult_df, sprintf("Detalhamento por lavoura na competência mais recente (%s)", ult_rot)),
      "05_Serie_Mensal_Completa"  = rotular_aba(est, "Série histórica mensal completa do LSPA para o Tocantins (2006–atual)")
    )

    kpis_tex <- gerar_kpis_tex("Meses na Série", fmt_int(n_meses),
                               "Última Competência", ult_rot,
                               "Área Estimada", paste0(fmt_br(r2$Ultimo_Valor, 1), " mil ha"),
                               "Produção Estimada", paste0(fmt_br(tot_p, 1), " mil t"))
    tit_s5 <- sprintf("Estrutura por Lavoura no Levantamento Mais Recente (%s)", ult_rot)
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "Y r r r r", c("Lavoura", "Área Colhida (ha)", "Produção (t)", "Rend. (kg/ha)", "Part. Vol."))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "l l r r r r", c("Ano", "Ref.", "Área Plant. (mil ha)", "Área Colh. (mil ha)", "Produção (mil t)", "Var. %"), 15)
  }

  # ----------------------------------------------------------------------------
  # 4. CONAB
  # ----------------------------------------------------------------------------
  else if (id_pesq == "conab") {
    s_safra <- est[, .(
      Ano_Inicio = Ano_Inicio_Safra[1],
      Area_Mil_Ha = sum(Area_Plantada_Mil_Ha, na.rm = TRUE),
      Producao_Mil_Ton = sum(Producao_Mil_Ton, na.rm = TRUE)
    ), by = Safra][order(Ano_Inicio, Safra)]
    s_safra[, `:=`(
      Produtividade_Media_Kg_Ha = ifelse(Area_Mil_Ha > 0, round((Producao_Mil_Ton / Area_Mil_Ha) * 1000, 0), NA_real_),
      Var_Prod_Pct = (Producao_Mil_Ton / shift(Producao_Mil_Ton) - 1) * 100
    )]

    desc_df <- rbind(
      calc_descritiva_serie("Produção Total de Grãos (Mil t)", s_safra$Safra, s_safra$Producao_Mil_Ton, 1),
      calc_descritiva_serie("Área Plantada de Grãos (Mil ha)", s_safra$Safra, s_safra$Area_Mil_Ha, 1),
      calc_descritiva_serie("Produtividade Média Ponderada (kg/ha)", s_safra$Safra, s_safra$Produtividade_Media_Kg_Ha, 0)
    )

    ult_safra <- tail(s_safra$Safra, 1)
    ult_df <- est[Safra == ult_safra, .(
      Area_Mil_Ha = sum(Area_Plantada_Mil_Ha, na.rm = TRUE),
      Producao_Mil_Ton = sum(Producao_Mil_Ton, na.rm = TRUE)
    ), by = Produto][order(-Producao_Mil_Ton)]
    ult_df[, `:=`(
      Rend_Kg_Ha = ifelse(Area_Mil_Ha > 0, round((Producao_Mil_Ton / Area_Mil_Ha) * 1000, 0), NA_real_),
      Part_Pct = round(Producao_Mil_Ton / sum(Producao_Mil_Ton, na.rm = TRUE) * 100, 2)
    )]

    mat_prod <- dcast(est, Safra ~ Produto, value.var = "Producao_Mil_Ton", fun.aggregate = sum, na.rm = TRUE)

    salvar_fig_serie(as.data.frame(s_safra), "Safra", "Producao_Mil_Ton",
                     "Produção Histórica de Grãos no Tocantins (CONAB)",
                     sprintf("Série integral %s a %s (Mil toneladas)", meta$primeiro_periodo, meta$ultimo_periodo),
                     "Mil toneladas", fig1_path)
    salvar_fig_barras(as.data.frame(ult_df), "Produto", "Producao_Mil_Ton",
                      sprintf("Produção de Grãos por Cultura (Safra %s)", ult_safra),
                      "Volume em mil toneladas", "Mil toneladas", fig2_path)

    r1 <- desc_df[1, ]; r2 <- desc_df[2, ]; r3 <- desc_df[3, ]
    texto <- sprintf(
      "A série histórica oficial da \\textbf{CONAB} para o Estado do Tocantins abrange \\textbf{%d safras agrícolas} (%s a %s). Ao longo desse intervalo, a colheita estadual de grãos evoluiu de \\textbf{%s mil t} na safra %s para \\textbf{%s mil t} na safra %s, com média histórica de %s mil t, mediana de %s mil t e máximo de %s mil t (%s).\n\nParalelamente, a produtividade física média ponderada passou de \\textbf{%s kg/ha} (%s) para \\textbf{%s kg/ha} (%s), enquanto a área plantada atingiu \\textbf{%s mil ha}. Na safra %s, %s responde por \\textbf{%s\\%%} do volume total (%s mil t), seguida por %s (%s mil t; %s\\%%).",
      r1$N_Obs, esc_tex(meta$primeiro_periodo), esc_tex(meta$ultimo_periodo),
      fmt_br(r1$Valor_Inicial, 1), esc_tex(r1$Periodo_Inicial), fmt_br(r1$Ultimo_Valor, 1), esc_tex(r1$Ultimo_Periodo),
      fmt_br(r1$Media, 1), fmt_br(r1$Mediana, 1), fmt_br(r1$Maximo, 1), esc_tex(r1$Periodo_Max),
      fmt_int(r3$Valor_Inicial), esc_tex(r3$Periodo_Inicial), fmt_int(r3$Ultimo_Valor), esc_tex(r3$Ultimo_Periodo),
      fmt_br(r2$Ultimo_Valor, 1), esc_tex(ult_safra),
      esc_tex(ult_df$Produto[1]), fmt_br(ult_df$Part_Pct[1], 1), fmt_br(ult_df$Producao_Mil_Ton[1], 1),
      esc_tex(ult_df$Produto[2]), fmt_br(ult_df$Producao_Mil_Ton[2], 1), fmt_br(ult_df$Part_Pct[2], 1)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_safra), 10)
    tab_cron <- data.frame(
      Safra = cron_sel$Safra,
      Area_Mil_Ha = fmt_br(cron_sel$Area_Mil_Ha, 1),
      Prod_Mil_T = fmt_br(cron_sel$Producao_Mil_Ton, 1),
      Rend_Kg_Ha = fmt_int(cron_sel$Produtividade_Media_Kg_Ha),
      Var_Prod = fmt_var(cron_sel$Var_Prod_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Cultura = head(ult_df$Produto, 12),
      Area_Mil_Ha = fmt_br(head(ult_df$Area_Mil_Ha, 12), 1),
      Prod_Mil_T = fmt_br(head(ult_df$Producao_Mil_Ton, 12), 1),
      Rend_Kg_Ha = fmt_int(head(ult_df$Rend_Kg_Ha, 12)),
      Part_Pct = paste0(fmt_br(head(ult_df$Part_Pct, 12), 2), "%")
    )

    abas_xl <- list(
      "03_Consolidado_Por_Safra"  = rotular_aba(s_safra, "Total estadual de área, produção e produtividade por ano-safra"),
      "04_Serie_Completa_CONAB"   = rotular_aba(est, "Base integral por safra, época (1ª/2ª/3ª/Única) e cultura no Tocantins"),
      "05_Matriz_Safra_x_Cultura" = rotular_aba(mat_prod, "Matriz cruzada de produção (mil t) por Safra x Cultura")
    )

    kpis_tex <- gerar_kpis_tex("Safras na Série", fmt_int(r1$N_Obs),
                               "Safra Atual", ult_safra,
                               "Área Plantada", paste0(fmt_br(r2$Ultimo_Valor, 1), " mil ha"),
                               "Safra de Grãos", paste0(fmt_br(r1$Ultimo_Valor, 1), " mil t"))
    tit_s5 <- sprintf("Desempenho por Cultura de Grãos no Tocantins (Safra %s)", ult_safra)
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "Y r r r r", c("Grão / Cultura", "Área (mil ha)", "Produção (mil t)", "Produtiv. (kg/ha)", "Part. %"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "l r r r r", c("Ano-Safra", "Área Plantada (mil ha)", "Produção (mil t)", "Produtiv. (kg/ha)", "Var. Safra"), 16)
  }

  # ----------------------------------------------------------------------------
  # 5. PTL
  # ----------------------------------------------------------------------------
  else if (id_pesq == "ptl") {
    s_trim <- est[Tipo_Inspecao == "Total"][order(Trimestre_Cod)]
    s_trim[, Rotulo_Curto := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
    s_trim[, Var_Trim_Pct := (Leite_Cru_Adquirido_Mil_L / shift(Leite_Cru_Adquirido_Mil_L, 4) - 1) * 100]

    s_anual <- s_trim[, .(
      Trimestres = .N,
      Informantes_Med = round(mean(Informantes_Unid, na.rm = TRUE), 1),
      Leite_Adq_Mil_L = sum(Leite_Cru_Adquirido_Mil_L, na.rm = TRUE),
      Leite_Ind_Mil_L = sum(Leite_Industrializado_Mil_L, na.rm = TRUE)
    ), by = Ano][order(Ano)]

    desc_df <- rbind(
      calc_descritiva_serie("Leite Cru Adquirido Trimestral (Mil L)", s_trim$Rotulo_Curto, s_trim$Leite_Cru_Adquirido_Mil_L, 1),
      calc_descritiva_serie("Leite Industrializado Trimestral (Mil L)", s_trim$Rotulo_Curto, s_trim$Leite_Industrializado_Mil_L, 1),
      calc_descritiva_serie("Estabelecimentos Informantes (Unid.)", s_trim$Rotulo_Curto, s_trim$Informantes_Unid, 0)
    )

    ult_tc <- tail(s_trim$Trimestre_Cod, 1)
    ult_tn <- tail(s_trim$Trimestre_Nome, 1)
    insp_ult <- est[Trimestre_Cod == ult_tc & Tipo_Inspecao != "Total"][order(-Leite_Cru_Adquirido_Mil_L)]
    tot_l <- s_trim[Trimestre_Cod == ult_tc, Leite_Cru_Adquirido_Mil_L][1]
    insp_ult[, Part_Pct := if (!is.na(tot_l) && tot_l > 0) round(Leite_Cru_Adquirido_Mil_L / tot_l * 100, 2) else 0]

    salvar_fig_serie(as.data.frame(s_trim), "Rotulo_Curto", "Leite_Cru_Adquirido_Mil_L",
                     "Captação Trimestral de Leite Cru Inspecionado (PTL)",
                     sprintf("Tocantins — %d trimestres (%s a %s)", nrow(s_trim), s_trim$Rotulo_Curto[1], tail(s_trim$Rotulo_Curto, 1)),
                     "Mil litros", fig1_path)
    salvar_fig_barras(as.data.frame(tail(s_anual, 8)), "Ano", "Leite_Adq_Mil_L",
                      "Volume Anualizado de Leite Adquirido (Últimos 8 Anos)",
                      "Soma dos trimestres divulgados em cada ano (Mil litros)", "Mil litros", fig2_path)

    r1 <- desc_df[1, ]; r3 <- desc_df[3, ]
    texto <- sprintf(
      "A \\textbf{Pesquisa Trimestral do Leite (PTL/IBGE)} contabiliza \\textbf{%d trimestres} observados no Tocantins (%s a %s). O volume trimestral de leite cru adquirido por laticínios sob inspeção sanitária registrou mínimo de \\textbf{%s mil litros} (%s), máximo de \\textbf{%s mil litros} (%s), média histórica de %s mil litros e mediana de %s mil litros (CV de %s\\%%).\n\nNo trimestre mais recente (%s), foram adquiridos \\textbf{%s mil litros} junto a \\textbf{%s estabelecimentos informantes} (variação interanual frente ao mesmo trimestre do ano anterior de %s). A divulgação municipal não é realizada pelo IBGE nesta pesquisa para proteção do sigilo industrial das unidades processadoras.",
      r1$N_Obs, esc_tex(meta$primeiro_periodo), esc_tex(meta$ultimo_periodo),
      fmt_br(r1$Minimo, 1), esc_tex(r1$Periodo_Min), fmt_br(r1$Maximo, 1), esc_tex(r1$Periodo_Max),
      fmt_br(r1$Media, 1), fmt_br(r1$Mediana, 1), fmt_br(r1$Coef_Variacao_Pct, 1),
      esc_tex(ult_tn), fmt_br(r1$Ultimo_Valor, 1), fmt_int(r3$Ultimo_Valor), fmt_var_tex(tail(s_trim$Var_Trim_Pct, 1), 1)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_trim), 10)
    tab_cron <- data.frame(
      Trimestre = cron_sel$Trimestre_Nome,
      Informantes = fmt_int(cron_sel$Informantes_Unid),
      Adquirido = fmt_br(cron_sel$Leite_Cru_Adquirido_Mil_L, 1),
      Industrializ = fmt_br(cron_sel$Leite_Industrializado_Mil_L, 1),
      Var_YoY = fmt_var(cron_sel$Var_Trim_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Ano = as.character(tail(s_anual$Ano, 12)),
      Trim = fmt_int(tail(s_anual$Trimestres, 12)),
      Inform_Med = fmt_br(tail(s_anual$Informantes_Med, 12), 1),
      Leite_Adq = fmt_br(tail(s_anual$Leite_Adq_Mil_L, 12), 1),
      Leite_Ind = fmt_br(tail(s_anual$Leite_Ind_Mil_L, 12), 1)
    )

    abas_xl <- list(
      "03_Serie_Trimestral_Total" = rotular_aba(s_trim, "Série trimestral consolidada de captação e industrialização de leite (1997–atual)"),
      "04_Consolidado_Anual_PTL"  = rotular_aba(s_anual, "Volume anual acumulado e média de laticínios informantes por ano"),
      "05_Detalhe_Por_Inspecao"   = rotular_aba(est, "Base completa aberta por esfera de inspeção sanitária (Federal, Estadual, Municipal)")
    )

    kpis_tex <- gerar_kpis_tex("Trimestres na Série", fmt_int(r1$N_Obs),
                               "Último Trimestre", tail(s_trim$Rotulo_Curto, 1),
                               "Leite Adquirido", paste0(fmt_br(r1$Ultimo_Valor, 1), " mil L"),
                               "Laticínios Ativos", paste0(fmt_int(r3$Ultimo_Valor), " unid."))
    tit_s5 <- "Consolidado Anual da Captação e Industrialização de Leite (Últimos 12 Anos)"
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "l r r r r", c("Ano", "Trim. Apurados", "Informantes (méd.)", "Adquirido (mil L)", "Industrializado (mil L)"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "Y r r r r", c("Trimestre", "Informantes", "Leite Adquirido (mil L)", "Industrializado (mil L)", "Var. YoY"), 14)
  }

  # ----------------------------------------------------------------------------
  # 6. ABATE
  # ----------------------------------------------------------------------------
  else if (id_pesq == "abate") {
    s_tot <- est[Categoria_Animal == "Total" & Tipo_Inspecao == "Total"]
    bov_t <- s_tot[Especie == "Bovinos"][order(Trimestre_Cod)]
    bov_t[, Rotulo_Curto := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
    bov_t[, Var_YoY_Pct := (Peso_Carcacas_Ton / shift(Peso_Carcacas_Ton, 4) - 1) * 100]

    sui_t <- s_tot[Especie == "Suínos"][order(Trimestre_Cod)]
    fra_t <- s_tot[Especie == "Frangos"][order(Trimestre_Cod)]
    sui_t[, Rotulo_Curto := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
    fra_t[, Rotulo_Curto := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]

    desc_df <- rbind(
      calc_descritiva_serie("Abate Bovino — Cabeças/Trim.", bov_t$Rotulo_Curto, bov_t$Animais_Abatidos_Cabecas, 0),
      calc_descritiva_serie("Abate Bovino — Carcaça (Ton/Trim.)", bov_t$Rotulo_Curto, bov_t$Peso_Carcacas_Ton, 1),
      calc_descritiva_serie("Abate de Frangos — Cabeças/Trim.", fra_t$Rotulo_Curto, fra_t$Animais_Abatidos_Cabecas, 0),
      calc_descritiva_serie("Abate Suíno — Cabeças/Trim.", sui_t$Rotulo_Curto, sui_t$Animais_Abatidos_Cabecas, 0)
    )

    ult_tc <- tail(bov_t$Trimestre_Cod, 1)
    ult_tn <- tail(bov_t$Trimestre_Nome, 1)
    cat_bov_ult <- est[Trimestre_Cod == ult_tc & Especie == "Bovinos" & Tipo_Inspecao == "Total" & Categoria_Animal != "Total"][order(-Peso_Carcacas_Ton)]

    s_anual <- s_tot[, .(
      Cabecas = sum(Animais_Abatidos_Cabecas, na.rm = TRUE),
      Carcaca_Ton = round(sum(Peso_Carcacas_Ton, na.rm = TRUE), 1)
    ), by = .(Ano, Especie)][order(Ano, Especie)]
    s_anual_w <- dcast(s_anual, Ano ~ Especie, value.var = c("Cabecas", "Carcaca_Ton"), fill = 0)

    salvar_fig_serie(as.data.frame(bov_t), "Rotulo_Curto", "Peso_Carcacas_Ton",
                     "Produção Trimestral de Carcaça Bovina no Tocantins",
                     sprintf("Série trimestral %s a %s (Toneladas de carcaça)", bov_t$Rotulo_Curto[1], tail(bov_t$Rotulo_Curto, 1)),
                     "Toneladas", fig1_path)
    salvar_fig_barras(as.data.frame(cat_bov_ult), "Categoria_Animal", "Peso_Carcacas_Ton",
                      sprintf("Composição do Abate Bovino por Categoria (%s)", tail(bov_t$Rotulo_Curto, 1)),
                      "Peso das carcaças em toneladas", "Toneladas", fig2_path)

    r1 <- desc_df[1, ]; r2 <- desc_df[2, ]; r3 <- desc_df[3, ]
    texto <- sprintf(
      "As \\textbf{Pesquisas Trimestrais do Abate de Animais (IBGE)} acompanham o parque frigorífico do Tocantins ao longo de \\textbf{%d trimestres} (%s a %s). No segmento bovino — principal cadeia agroindustrial exportadora de proteína do Estado —, o abate trimestral médio na série histórica foi de \\textbf{%s cabeças} (%s t de carcaça), oscilando entre o mínimo de %s cabeças (%s) e o máximo de %s cabeças (%s), com CV de %s\\%%.\n\nNo trimestre mais recente (%s), foram abatidas \\textbf{%s cabeças bovinas}, equivalentes a \\textbf{%s toneladas de carcaça} (%s frente ao mesmo trimestre do ano anterior), além de \\textbf{%s aves/frangos}. Em virtude do sigilo estatístico industrial dos frigoríficos, o IBGE disponibiliza os resultados apenas em nível estadual.",
      r1$N_Obs, esc_tex(meta$primeiro_periodo), esc_tex(meta$ultimo_periodo),
      fmt_int(r1$Media), fmt_br(r2$Media, 1), fmt_int(r1$Minimo), esc_tex(r1$Periodo_Min),
      fmt_int(r1$Maximo), esc_tex(r1$Periodo_Max), fmt_br(r1$Coef_Variacao_Pct, 1),
      esc_tex(ult_tn), fmt_int(r1$Ultimo_Valor), fmt_br(r2$Ultimo_Valor, 1), fmt_var_tex(tail(bov_t$Var_YoY_Pct, 1), 1),
      fmt_int(r3$Ultimo_Valor)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(bov_t), 10)
    tab_cron <- data.frame(
      Trimestre = cron_sel$Trimestre_Nome,
      Inform = fmt_int(cron_sel$Informantes_Unid),
      Bov_Cab = fmt_int(cron_sel$Animais_Abatidos_Cabecas),
      Bov_Ton = fmt_br(cron_sel$Peso_Carcacas_Ton, 1),
      Var_YoY = fmt_var(cron_sel$Var_YoY_Pct, 1)
    )
    ult_12a <- tail(s_anual_w, 12)
    tab_sec5 <- data.frame(
      Ano = as.character(ult_12a$Ano),
      Bov_Cab = fmt_int(ult_12a$Cabecas_Bovinos),
      Bov_Ton = fmt_br(ult_12a$Carcaca_Ton_Bovinos, 1),
      Fra_Cab = fmt_int(ult_12a$Cabecas_Frangos),
      Sui_Cab = fmt_int(ult_12a$Cabecas_Suínos)
    )

    abas_xl <- list(
      "03_Trimestral_Consolidado" = rotular_aba(s_tot, "Série trimestral total por espécie (Bovinos, Suínos e Frangos)"),
      "04_Consolidado_Anual"      = rotular_aba(s_anual_w, "Soma anual de cabeças abatidas e toneladas de carcaça por espécie"),
      "05_Base_Completa_Abate"    = rotular_aba(est, "Base integral aberta por categoria animal (Bois, Vacas, Novilhos, Novilhas) e esfera de inspeção")
    )

    kpis_tex <- gerar_kpis_tex("Trimestres na Série", fmt_int(r1$N_Obs),
                               "Último Trimestre", tail(bov_t$Rotulo_Curto, 1),
                               "Bovinos Abatidos", paste0(fmt_int(r1$Ultimo_Valor), " cab."),
                               "Carcaça Bovina", paste0(fmt_br(r2$Ultimo_Valor, 1), " t"))
    tit_s5 <- "Consolidado Anual do Abate Industrial por Espécie (Últimos 12 Anos)"
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "l r r r r", c("Ano", "Bovinos (cab.)", "Carcaça Bov. (t)", "Frangos (cab.)", "Suínos (cab.)"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "Y r r r r", c("Trimestre", "Frigoríficos", "Bovinos (cabeças)", "Peso Carcaça (t)", "Var. YoY"), 14)
  }

  # ----------------------------------------------------------------------------
  # 6B. POG — PRODUÇÃO DE OVOS DE GALINHA (TABELA 915)
  # ----------------------------------------------------------------------------
  else if (id_pesq == "pog") {
    s_trim <- copy(est)[order(Trimestre_Cod)]
    s_trim[, Rotulo_Curto := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
    s_trim[, Var_YoY_Pct := (Ovos_Total_Mil_Dz / shift(Ovos_Total_Mil_Dz, 4) - 1) * 100]

    desc_df <- rbind(
      calc_descritiva_serie("Ovos Produzidos Total (Mil dúzias/Trim.)", s_trim$Rotulo_Curto, s_trim$Ovos_Total_Mil_Dz, 1),
      calc_descritiva_serie("Ovos para Consumo (Mil dúzias/Trim.)", s_trim$Rotulo_Curto, s_trim$Ovos_Consumo_Mil_Dz, 1),
      calc_descritiva_serie("Galinhas Poedeiras (Cabeças/Trim.)", s_trim$Rotulo_Curto, s_trim$Galinhas_Poedeiras_Cabecas, 0),
      calc_descritiva_serie("Granjas Informantes (Unid.)", s_trim$Rotulo_Curto, s_trim$Informantes_Unid, 0)
    )

    s_anual <- s_trim[, .(
      Trimestres = .N,
      Informantes_Med = round(mean(Informantes_Unid, na.rm = TRUE), 1),
      Poedeiras_Med_Cab = round(mean(Galinhas_Poedeiras_Cabecas, na.rm = TRUE), 0),
      Ovos_Total_Mil_Dz = sum(Ovos_Total_Mil_Dz, na.rm = TRUE),
      Ovos_Consumo_Mil_Dz = sum(Ovos_Consumo_Mil_Dz, na.rm = TRUE),
      Ovos_Incubacao_Mil_Dz = sum(Ovos_Incubacao_Mil_Dz, na.rm = TRUE)
    ), by = Ano][order(Ano)]

    salvar_fig_serie(as.data.frame(s_trim), "Rotulo_Curto", "Ovos_Total_Mil_Dz",
                     "Produção Trimestral de Ovos de Galinha no Tocantins (POG)",
                     sprintf("Série trimestral %s a %s (Mil dúzias)", s_trim$Rotulo_Curto[1], tail(s_trim$Rotulo_Curto, 1)),
                     "Mil dúzias", fig1_path)
    salvar_fig_barras(as.data.frame(tail(s_anual, 8)), "Ano", "Ovos_Total_Mil_Dz",
                      "Produção Anual Acumulada de Ovos de Galinha (Últimos 8 Anos)",
                      "Soma anual dos trimestres apurados em mil dúzias", "Mil dúzias", fig2_path)

    r1 <- desc_df[1, ]; r2 <- desc_df[3, ]; r3 <- desc_df[4, ]
    ult_tn <- tail(s_trim$Trimestre_Nome, 1)
    texto <- sprintf(
      "A \\textbf{Pesquisa Trimestral de Produção de Ovos de Galinha (POG/IBGE — Tabela 915)} monitora as granjas comerciais com 10.000 ou mais galinhas poedeiras no Tocantins ao longo de \\textbf{%d trimestres} (%s a %s). Na série histórica, a produção trimestral média atingiu \\textbf{%s mil dúzias} (com plantel médio de %s galinhas poedeiras), variando entre o mínimo de %s mil dúzias (%s) e o máximo de %s mil dúzias (%s), com coeficiente de variação de %s\\%%.\n\nNo trimestre mais recente (%s), foram produzidas \\textbf{%s mil dúzias} (%s frente ao mesmo trimestre do ano anterior), com efetivo ativo de \\textbf{%s galinhas poedeiras} distribuídas em \\textbf{%s granjas informantes}. Por sigilo estatístico empresarial, o IBGE divulga os dados da POG apenas em nível estadual.",
      r1$N_Obs, esc_tex(meta$primeiro_periodo), esc_tex(meta$ultimo_periodo),
      fmt_br(r1$Media, 1), fmt_int(r2$Media), fmt_br(r1$Minimo, 1), esc_tex(r1$Periodo_Min),
      fmt_br(r1$Maximo, 1), esc_tex(r1$Periodo_Max), fmt_br(r1$Coef_Variacao_Pct, 1),
      esc_tex(ult_tn), fmt_br(r1$Ultimo_Valor, 1), fmt_var_tex(tail(s_trim$Var_YoY_Pct, 1), 1),
      fmt_int(r2$Ultimo_Valor), fmt_int(r3$Ultimo_Valor)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_trim), 10)
    tab_cron <- data.frame(
      Trimestre = cron_sel$Trimestre_Nome,
      Inform = fmt_int(cron_sel$Informantes_Unid),
      Poedeiras = fmt_int(cron_sel$Galinhas_Poedeiras_Cabecas),
      Ovos_Mil_Dz = fmt_br(cron_sel$Ovos_Total_Mil_Dz, 1),
      Var_YoY = fmt_var(cron_sel$Var_YoY_Pct, 1)
    )
    ult_12a <- tail(s_anual, 12)
    tab_sec5 <- data.frame(
      Ano = as.character(ult_12a$Ano),
      Trim = fmt_int(ult_12a$Trimestres),
      Poedeiras = fmt_int(ult_12a$Poedeiras_Med_Cab),
      Total_Mil_Dz = fmt_br(ult_12a$Ovos_Total_Mil_Dz, 1),
      Consumo_Mil_Dz = fmt_br(ult_12a$Ovos_Consumo_Mil_Dz, 1)
    )

    abas_xl <- list(
      "03_Serie_Trimestral_POG" = rotular_aba(s_trim, "Série trimestral de produção de ovos de galinha e plantel de poedeiras no Tocantins"),
      "04_Consolidado_Anual_POG" = rotular_aba(s_anual, "Volume anual acumulado de ovos (consumo e incubação) e média de poedeiras por ano")
    )

    kpis_tex <- gerar_kpis_tex("Trimestres na Série", fmt_int(r1$N_Obs),
                               "Último Trimestre", tail(s_trim$Rotulo_Curto, 1),
                               "Ovos Produzidos", paste0(fmt_br(r1$Ultimo_Valor, 1), " mil dz"),
                               "Galinhas Poedeiras", paste0(fmt_int(r2$Ultimo_Valor), " cab."))
    tit_s5 <- "Consolidado Anual da Produção de Ovos de Galinha (Últimos 12 Anos)"
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "l r r r r", c("Ano", "Trim. Apurados", "Poedeiras (méd.)", "Ovos Total (mil dz)", "Ovos Consumo (mil dz)"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "Y r r r r", c("Trimestre", "Granjas", "Poedeiras (cab.)", "Produção (mil dz)", "Var. YoY"), 14)
  }

  # ----------------------------------------------------------------------------
  # 7. PEVS
  # ----------------------------------------------------------------------------
  else if (id_pesq == "pevs") {
    est_limpo <- est[!grepl("^Total$", Produto, ignore.case = TRUE) & !grepl("^[0-9]+\\s*Total", Produto, ignore.case = TRUE)]
    s_seg <- est_limpo[Segmento %in% c("Extração Vegetal", "Silvicultura"), .(
      Valor_Mi_RS = sum(Valor_Mil_RS, na.rm = TRUE) / 1000
    ), by = .(Ano, Segmento)]
    s_w <- dcast(s_seg, Ano ~ Segmento, value.var = "Valor_Mi_RS", fill = 0)[order(Ano)]
    if (!("Extração Vegetal" %in% names(s_w))) s_w[, `Extração Vegetal` := 0]
    if (!("Silvicultura" %in% names(s_w))) s_w[, Silvicultura := 0]
    s_w[, Valor_Total_Mi_RS := `Extração Vegetal` + Silvicultura]

    area_s <- est_limpo[Segmento == "Área de Silvicultura", .(Area_Silv_Mil_Ha = sum(Quantidade, na.rm = TRUE) / 1000), by = Ano]
    s_anual <- merge(s_w, area_s, by = "Ano", all.x = TRUE)[order(Ano)]
    s_anual[, Var_Total_Pct := (Valor_Total_Mi_RS / shift(Valor_Total_Mi_RS) - 1) * 100]

    s_pos95 <- s_anual[Ano >= 1995]
    desc_df <- rbind(
      calc_descritiva_serie("Valor Total PEVS pós-Real 1995+ (R$ Mi)", s_pos95$Ano, s_pos95$Valor_Total_Mi_RS, 2),
      calc_descritiva_serie("Valor da Silvicultura 1995+ (R$ Mi)", s_pos95$Ano, s_pos95$Silvicultura, 2),
      calc_descritiva_serie("Valor da Extração Vegetal 1995+ (R$ Mi)", s_pos95$Ano, s_pos95$`Extração Vegetal`, 2),
      calc_descritiva_serie("Área de Florestas Plantadas (Mil ha)", s_anual$Ano, s_anual$Area_Silv_Mil_Ha, 1)
    )

    ult_ano <- max(est_limpo$Ano, na.rm = TRUE)
    prod_ult <- est_limpo[Ano == ult_ano & Segmento %in% c("Extração Vegetal", "Silvicultura") & !is.na(Valor_Mil_RS)][order(-Valor_Mil_RS)]
    prod_ult[, Valor_Mi_RS := Valor_Mil_RS / 1000]

    mun_ult <- mun[Ano == ult_ano & Segmento %in% c("Extração Vegetal", "Silvicultura") & !grepl("^Total", Produto, ignore.case = TRUE),
                   .(Valor_Mil_RS = sum(Valor_Mil_RS, na.rm = TRUE)), by = .(Cod_IBGE, Municipio)][order(-Valor_Mil_RS)]
    tot_mv <- sum(mun_ult$Valor_Mil_RS, na.rm = TRUE)
    mun_ult[, `:=`(Posicao = seq_len(.N), Valor_Mi_RS = round(Valor_Mil_RS / 1000, 2),
                   Part_Pct = if (tot_mv > 0) round(Valor_Mil_RS / tot_mv * 100, 2) else 0)]
    cr5 <- sum(head(mun_ult$Part_Pct, 5), na.rm = TRUE)

    salvar_fig_serie(as.data.frame(s_anual), "Ano", "Valor_Total_Mi_RS",
                     "Valor Bruto da Produção Florestal e Extrativa (PEVS)",
                     sprintf("Tocantins — %s a %s (R$ Milhões nominais)", meta$primeiro_periodo, meta$ultimo_periodo),
                     "R$ Milhões", fig1_path)
    salvar_fig_barras(as.data.frame(prod_ult), "Produto", "Valor_Mi_RS",
                      sprintf("Principais Produtos Florestais e Extrativos (%d)", ult_ano),
                      "Valor nominal da produção em R$ Milhões", "R$ Milhões", fig2_path)

    r1 <- desc_df[1, ]; r2 <- desc_df[2, ]; r3 <- desc_df[3, ]; r4 <- desc_df[4, ]
    texto <- sprintf(
      "A \\textbf{Produção da Extração Vegetal e da Silvicultura (PEVS/IBGE)} cobre \\textbf{%d anos} de registros para o Tocantins (%s a %s). Em %s, o valor bruto combinado atingiu \\textbf{R\\$ %s milhões}, sendo \\textbf{R\\$ %s milhões} provenientes da silvicultura e \\textbf{R\\$ %s milhões} do extrativismo vegetal, enquanto a área existente de florestas plantadas somou \\textbf{%s mil hectares}.\n\nNa distribuição espacial de %d (%d municípios com valor positivo), os 5 maiores polos florestais responderam por \\textbf{%s\\%%} do valor estadual (CR5), liderados por %s (R\\$ %s milhões; %s\\%%) e %s (R\\$ %s milhões; %s\\%%).",
      r1$N_Obs, meta$primeiro_periodo, meta$ultimo_periodo, ult_ano,
      fmt_br(r1$Ultimo_Valor, 2), fmt_br(r2$Ultimo_Valor, 2), fmt_br(r3$Ultimo_Valor, 2), fmt_br(r4$Ultimo_Valor, 1),
      ult_ano, nrow(mun_ult[Valor_Mil_RS > 0]), fmt_br(cr5, 1),
      esc_tex(mun_ult$Municipio[1]), fmt_br(mun_ult$Valor_Mi_RS[1], 2), fmt_br(mun_ult$Part_Pct[1], 1),
      esc_tex(mun_ult$Municipio[2]), fmt_br(mun_ult$Valor_Mi_RS[2], 2), fmt_br(mun_ult$Part_Pct[2], 1)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_anual), 10)
    tab_cron <- data.frame(
      Ano = as.character(cron_sel$Ano),
      Silvic = fmt_br(cron_sel$Silvicultura, 2),
      Extrat = fmt_br(cron_sel$`Extração Vegetal`, 2),
      Total = fmt_br(cron_sel$Valor_Total_Mi_RS, 2),
      Area_Mil_Ha = fmt_br(cron_sel$Area_Silv_Mil_Ha, 1),
      Var_Pct = fmt_var(cron_sel$Var_Total_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Pos = paste0(head(mun_ult$Posicao, 12), "º"),
      Municipio = head(mun_ult$Municipio, 12),
      Valor_Mi_RS = fmt_br(head(mun_ult$Valor_Mi_RS, 12), 2),
      Part_UF = paste0(fmt_br(head(mun_ult$Part_Pct, 12), 2), "%")
    )

    abas_xl <- list(
      "03_Consolidado_Anual_PEVS"    = rotular_aba(s_anual, "Série anual do valor da Silvicultura, Extração Vegetal e área plantada no Tocantins"),
      "04_Estadual_Serie_Completa"   = rotular_aba(est, "Base estadual completa por produto extrativo e espécie florestal"),
      "05_Ranking_Municipios_PEVS"   = rotular_aba(mun_ult, sprintf("Ranking municipal por valor da produção florestal/extrativa em %d", ult_ano)),
      "06_Municipal_Extrativismo"    = rotular_aba(mun[Segmento == "Extração Vegetal"], "Série histórica municipal da Extração Vegetal"),
      "07_Municipal_Silvicultura"    = rotular_aba(mun[Segmento != "Extração Vegetal"], "Série histórica municipal de Silvicultura e área plantada")
    )

    kpis_tex <- gerar_kpis_tex("Janela Histórica", paste0(meta$primeiro_periodo, "–", meta$ultimo_periodo),
                               "Valor Total PEVS", paste0("R$ ", fmt_br(r1$Ultimo_Valor, 1), " Mi"),
                               "Silvicultura", paste0("R$ ", fmt_br(r2$Ultimo_Valor, 1), " Mi"),
                               "Área Plantada", paste0(fmt_br(r4$Ultimo_Valor, 1), " mil ha"))
    tit_s5 <- sprintf("Principais Municípios Produtores Florestais e Extrativos (%d — Top 12)", ult_ano)
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "r Y r r", c("Pos.", "Município", "Valor PEVS (R$ Mi)", "Part. UF"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "l r r r r r", c("Ano", "Silvic. (R$ Mi)", "Extrat. (R$ Mi)", "Total (R$ Mi)", "Área (mil ha)", "Var. %"), 15)
  }

  # ----------------------------------------------------------------------------
  # 8. COMEX STAT AGRO
  # ----------------------------------------------------------------------------
  else if (id_pesq == "comex_agro") {
    exp_a <- est[Fluxo == "Exportação" & Categoria_Agro == "Produto do Agronegócio", .(
      Exp_Agro_Mi_USD = sum(Valor_FOB_USD, na.rm = TRUE) / 1e6,
      Exp_Agro_Mil_Ton = sum(Peso_Liquido_Ton, na.rm = TRUE) / 1000
    ), by = Ano]
    imp_a <- est[Fluxo == "Importação", .(
      Imp_Cadeia_Mi_USD = sum(Valor_FOB_USD, na.rm = TRUE) / 1e6,
      Imp_Cadeia_Mil_Ton = sum(Peso_Liquido_Ton, na.rm = TRUE) / 1000
    ), by = Ano]
    s_anual <- merge(exp_a, imp_a, by = "Ano", all = TRUE)[order(Ano)]
    for (cl in c("Exp_Agro_Mi_USD", "Exp_Agro_Mil_Ton", "Imp_Cadeia_Mi_USD", "Imp_Cadeia_Mil_Ton")) s_anual[is.na(get(cl)), (cl) := 0]
    s_anual[, `:=`(
      Saldo_Cadeia_Mi_USD = Exp_Agro_Mi_USD - Imp_Cadeia_Mi_USD,
      Preco_Medio_Exp_USD_Ton = ifelse(Exp_Agro_Mil_Ton > 0, round((Exp_Agro_Mi_USD * 1e6) / (Exp_Agro_Mil_Ton * 1000), 1), NA_real_),
      Var_Exp_Pct = (Exp_Agro_Mi_USD / shift(Exp_Agro_Mi_USD) - 1) * 100
    )]

    desc_df <- rbind(
      calc_descritiva_serie("Exportações do Agronegócio (US$ Mi FOB)", s_anual$Ano, s_anual$Exp_Agro_Mi_USD, 1),
      calc_descritiva_serie("Volume Exportado Agro (Mil toneladas)", s_anual$Ano, s_anual$Exp_Agro_Mil_Ton, 1),
      calc_descritiva_serie("Importações de Agro e Insumos (US$ Mi FOB)", s_anual$Ano, s_anual$Imp_Cadeia_Mi_USD, 1),
      calc_descritiva_serie("Saldo Comercial da Cadeia Agro (US$ Mi)", s_anual$Ano, s_anual$Saldo_Cadeia_Mi_USD, 1)
    )

    ult_ano <- max(est$Ano, na.rm = TRUE)
    prod_exp <- est[Ano == ult_ano & Fluxo == "Exportação" & Categoria_Agro == "Produto do Agronegócio", .(
      Valor_Mi_USD = sum(Valor_FOB_USD, na.rm = TRUE) / 1e6,
      Mil_Ton = sum(Peso_Liquido_Ton, na.rm = TRUE) / 1000
    ), by = .(SH4, Produto_SH4)][order(-Valor_Mi_USD)]

    mun_exp <- mun[Ano == ult_ano & Fluxo == "Exportação" & Categoria_Agro == "Produto do Agronegócio", .(
      Valor_Mi_USD = sum(Valor_FOB_USD, na.rm = TRUE) / 1e6,
      Mil_Ton = sum(Peso_Liquido_Ton, na.rm = TRUE) / 1000
    ), by = Municipio][order(-Valor_Mi_USD)]
    tot_me <- sum(mun_exp$Valor_Mi_USD, na.rm = TRUE)
    mun_exp[, `:=`(Posicao = seq_len(.N), Part_Pct = if (tot_me > 0) round(Valor_Mi_USD / tot_me * 100, 2) else 0)]
    cr5 <- sum(head(mun_exp$Part_Pct, 5), na.rm = TRUE)

    salvar_fig_serie(as.data.frame(s_anual), "Ano", "Exp_Agro_Mi_USD",
                     "Exportações Anuais do Agronegócio do Tocantins",
                     sprintf("Série MDIC Comex Stat %d–%d (US$ Milhões FOB)", min(s_anual$Ano), ult_ano),
                     "US$ Milhões FOB", fig1_path)
    salvar_fig_barras(as.data.frame(prod_exp), "Produto_SH4", "Valor_Mi_USD",
                      sprintf("Principais Posições SH4 Exportadas (%d)", ult_ano),
                      "Acumulado no ano em US$ Milhões FOB", "US$ Milhões", fig2_path)

    r1 <- desc_df[1, ]; r2 <- desc_df[2, ]; r4 <- desc_df[4, ]
    texto <- sprintf(
      "A base histórica do \\textbf{Comex Stat (MDIC)} filtrada para a cadeia do agronegócio do Tocantins abrange \\textbf{%d anos} (%s a %s), somando %s registros estaduais (SH4 $\\times$ País $\\times$ Mês) e %s registros municipais. As exportações agropecuárias anuais evoluíram de \\textbf{US\\$ %s milhões} (%s) para \\textbf{US\\$ %s milhões} em %s (máximo histórico de US\\$ %s milhões em %s), com média anual de US\\$ %s milhões.\n\nNo acumulado de %d, foram embarcadas \\textbf{%s mil toneladas} de produtos agropecuários, gerando saldo comercial da cadeia agro (exportações menos importações de produtos e insumos agrícolas como fertilizantes) de \\textbf{US\\$ %s milhões}. Os 5 principais municípios exportadores concentraram \\textbf{%s\\%%} do valor embarcado no Estado, liderados por %s (US\\$ %s Mi; %s\\%%) e %s (US\\$ %s Mi; %s\\%%).",
      r1$N_Obs, min(s_anual$Ano), ult_ano, fmt_int(nrow(est)), fmt_int(nrow(mun)),
      fmt_br(r1$Valor_Inicial, 1), r1$Periodo_Inicial, fmt_br(r1$Ultimo_Valor, 1), r1$Ultimo_Periodo,
      fmt_br(r1$Maximo, 1), r1$Periodo_Max, fmt_br(r1$Media, 1),
      ult_ano, fmt_br(r2$Ultimo_Valor, 1), fmt_br(r4$Ultimo_Valor, 1), fmt_br(cr5, 1),
      esc_tex(mun_exp$Municipio[1]), fmt_br(mun_exp$Valor_Mi_USD[1], 1), fmt_br(mun_exp$Part_Pct[1], 1),
      esc_tex(mun_exp$Municipio[2]), fmt_br(mun_exp$Valor_Mi_USD[2], 1), fmt_br(mun_exp$Part_Pct[2], 1)
    )

    cron_sel <- selecionar_marcos_e_recentes(as.data.frame(s_anual), 10)
    tab_cron <- data.frame(
      Ano = as.character(cron_sel$Ano),
      Exp_Mi = fmt_br(cron_sel$Exp_Agro_Mi_USD, 1),
      Exp_Ton = fmt_br(cron_sel$Exp_Agro_Mil_Ton, 1),
      Imp_Mi = fmt_br(cron_sel$Imp_Cadeia_Mi_USD, 1),
      Saldo_Mi = fmt_br(cron_sel$Saldo_Cadeia_Mi_USD, 1),
      Var_Exp = fmt_var(cron_sel$Var_Exp_Pct, 1)
    )
    tab_sec5 <- data.frame(
      Pos = paste0(head(mun_exp$Posicao, 12), "º"),
      Municipio = head(mun_exp$Municipio, 12),
      Valor_Mi_USD = fmt_br(head(mun_exp$Valor_Mi_USD, 12), 2),
      Mil_Ton = fmt_br(head(mun_exp$Mil_Ton, 12), 1),
      Part_UF = paste0(fmt_br(head(mun_exp$Part_Pct, 12), 2), "%")
    )

    abas_xl <- list(
      "03_Balanca_Anual_Cadeia_Agro" = rotular_aba(s_anual, "Balança comercial anual do agronegócio e insumos agrícolas do Tocantins (1997–atual)"),
      "04_Estadual_Exportacoes"      = rotular_aba(est[Fluxo == "Exportação"], "Série mensal estadual de exportações agro por SH4 e País"),
      "05_Estadual_Importacoes"      = rotular_aba(est[Fluxo == "Importação"], "Série mensal estadual de importações de produtos e insumos agro por SH4 e País"),
      "06_Ranking_Municipios_Exp"    = rotular_aba(mun_exp, sprintf("Ranking dos municípios exportadores do agronegócio em %d", ult_ano)),
      "07_Municipal_Exportacoes"     = rotular_aba(mun[Fluxo == "Exportação"], "Base mensal municipal de exportações agropecuárias"),
      "08_Municipal_Importacoes"     = rotular_aba(mun[Fluxo == "Importação"], "Base mensal municipal de importações agropecuárias e fertilizantes")
    )

    kpis_tex <- gerar_kpis_tex("Janela Histórica", paste0(min(s_anual$Ano), "–", ult_ano),
                               sprintf("Exp. Agro (%d)", ult_ano), paste0("US$ ", fmt_br(r1$Ultimo_Valor, 1), " Mi"),
                               "Volume Embarcado", paste0(fmt_br(r2$Ultimo_Valor, 1), " mil t"),
                               "Saldo Cadeia Agro", paste0("US$ ", fmt_br(r4$Ultimo_Valor, 1), " Mi"))
    tit_s5 <- sprintf("Municípios Exportadores do Agronegócio Tocantinense (%d — Top 12)", ult_ano)
    cnt_s5 <- gerar_tabela_generica_tex(tab_sec5, "r Y r r r", c("Pos.", "Município", "Exportações (US$ Mi)", "Volume (mil t)", "Part. UF"))
    cron_tex <- gerar_tabela_generica_tex(tab_cron, "l r r r r r", c("Ano", "Exp. Agro (US$ Mi)", "Volume (mil t)", "Imp. Insumos/Agro", "Saldo (US$ Mi)", "Var. Exp."), 15)
  }

  # Gera Excel (.xlsx)
  arq_xlsx <- sprintf("banco_dados/excel/%s_tocantins.xlsx", id_pesq)
  gerar_excel_padronizado(meta, dic, desc_df, abas_xl, arq_xlsx)

  # Compila PDF (.pdf) via LaTeX
  abrang_curta <- if (!is.null(mun) && nrow(mun) > 0) "Estadual + 139 Municípios" else "Nível Estadual (UF)"
  campos_tex <- list(
    SIGLA = esc_tex(meta$sigla),
    NOME_COMPLETO = esc_tex(meta$nome_completo),
    PERIODO_CAPA = esc_tex(paste0(meta$primeiro_periodo, " a ", meta$ultimo_periodo)),
    ABRANGENCIA_CURTA = esc_tex(abrang_curta),
    SUBTITULO_METODOLOGICO = esc_tex(paste0("Fonte: ", meta$instituicao, " | Periodicidade: ", meta$periodicidade, " | Abrangência: ", meta$abrangencia)),
    INSTITUICAO = esc_tex(meta$instituicao),
    DATA_GERACAO = format(Sys.Date(), "%d/%m/%Y"),
    BLOCO_KPIS = kpis_tex,
    TEXTO_DESCRITIVO = texto,
    TABELA_ESTATISTICAS = gerar_tabela_estatisticas_tex(desc_df),
    FIGURA_SERIE = fig1_path,
    FIGURA_ESTRUTURA = fig2_path,
    TABELA_CRONOLOGICA = cron_tex,
    TITULO_SECAO_5 = esc_tex(tit_s5),
    CONTEUDO_SECAO_5 = cnt_s5
  )
  ok_pdf <- compilar_pdf_pesquisa(id_pesq, campos_tex)
  arq_pdf <- sprintf("banco_dados/pdf/%s_tocantins.pdf", id_pesq)

  tam_fmt <- function(p) {
    if (!file.exists(p)) return("—")
    b <- file.info(p)$size
    if (b >= 1048576) sprintf("%.2f MB", b / 1048576) else sprintf("%.0f KB", max(1, b / 1024))
  }

  cat(sprintf("[%s] Publicações geradas | XLSX: %s | PDF (%s): %s | RDS: %s\n",
              meta$sigla, tam_fmt(arq_xlsx), ifelse(ok_pdf, "OK", "ERRO"), tam_fmt(arq_pdf), tam_fmt(arq_rds)))

  list(
    id = id_pesq,
    sigla = meta$sigla,
    nome_completo = meta$nome_completo,
    titulo_caixa = sprintf("%s — %s", meta$sigla, meta$nome_completo),
    instituicao = meta$instituicao,
    periodicidade = meta$periodicidade,
    abrangencia = meta$abrangencia,
    tem_municipal = (!is.null(mun) && nrow(mun) > 0),
    primeiro_periodo = meta$primeiro_periodo,
    ultimo_periodo = meta$ultimo_periodo,
    registros_est = meta$total_registros_est,
    registros_mun = meta$total_registros_mun,
    atualizado_em = format(Sys.Date(), "%d/%m/%Y"),
    url_excel = arq_xlsx,
    tam_excel = tam_fmt(arq_xlsx),
    url_pdf = arq_pdf,
    tam_pdf = tam_fmt(arq_pdf),
    url_rds = arq_rds,
    tam_rds = tam_fmt(arq_rds),
    resumo_curto = switch(id_pesq,
      pam = "Área plantada, área colhida, quantidade produzida, rendimento médio e valor da produção das lavouras temporárias e permanentes.",
      ppm = "Efetivo dos rebanhos, vacas ordenhadas, produção de leite, ovos, mel e aquicultura no Estado e nos 139 municípios.",
      lspa = "Acompanhamento mensal de estimativas de área, produção e rendimento físico da safra agrícola tocantinense.",
      conab = "Série histórica completa por ano-safra de área, produtividade e produção de grãos (1ª, 2ª, 3ª safras e safra única).",
      ptl = "Captação trimestral de leite cru resfriado e volume industrializado sob inspeção sanitária no Tocantins.",
      abate = "Série trimestral de cabeças abatidas e peso total das carcaças de bovinos, suínos e frangos em frigoríficos inspecionados.",
      pog = "Série trimestral do efetivo de galinhas poedeiras e produção comercial de ovos para consumo e incubação no Tocantins.",
      pevs = "Produção e valor bruto da silvicultura, extração vegetal (babaçu, pequi, madeira, carvão) e área de florestas plantadas.",
      comex_agro = "Exportações e importações mensais de produtos do agronegócio e insumos agrícolas por posição SH4, país parceiro e município."
    )
  )
}

executar_publicacao_banco_agro <- function() {
  ids <- c("pam", "ppm", "lspa", "conab", "ptl", "abate", "pog", "pevs", "comex_agro")
  catalogo <- lapply(ids, processar_pesquisa_individual)
  names(catalogo) <- ids
  saveRDS(catalogo, "dados/catalogo_banco_agro.rds", compress = "xz")
  jsonlite::write_json(catalogo, "banco_dados/catalogo_banco_agro.json", auto_unbox = TRUE, pretty = TRUE)
  cat("[OK] Catálogo mestre salvo em 'dados/catalogo_banco_agro.rds' e 'banco_dados/catalogo_banco_agro.json'!\n")
  invisible(catalogo)
}

if (sys.nframe() == 0L) {
  executar_publicacao_banco_agro()
}
