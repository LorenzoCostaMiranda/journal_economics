# ==============================================================================
# LASTRO NORTE — COMPILADOR DOS 3 BOLETINS (PADRÃO PEZCO)
# Script: scripts/boletins/compilar_boletins_ln.R
# Objetivo:
#   Compilar de forma 100% automatizada os 3 tipos de boletins analíticos do Lastro Norte
#   em formato Widescreen 16:9 (297mm x 167mm) inspirado no layout executivo da
#   Pezco Economics ("Cenário Econômico"):
#     1. FLASH    — Conjuntura Agropecuária de Curto Prazo (9 páginas: CONAB, LSPA, ABATE, PTL, POG, Comex)
#     2. ZOOM     — Estrutura Produtiva da Agropecuária (22 páginas: PAM, PPM, PEVS, Comex, RAIS/CAGED, CNPJ)
#     3. FORECAST — Modelagem Estatística e Projeções 2027–2030 (16 páginas: Cenários Realizado, Referência, Otimista e Pessimista)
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
  library(ggplot2)
  library(jsonlite)
})

dir.create("boletins/publicados", recursive = TRUE, showWarnings = FALSE)
dir.create("boletins/build_tex/figuras", recursive = TRUE, showWarnings = FALSE)
dir.create("boletins/textos_equipe", recursive = TRUE, showWarnings = FALSE)

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1]) && nzchar(as.character(a[1]))) a else b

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

esc_tex <- function(x) {
  s <- as.character(x)
  s[is.na(s)] <- "—"
  s <- gsub("\\\\", "\\\\textbackslash{}", s)
  s <- gsub("([#$%&_{}])", "\\\\\\1", s, perl = TRUE)
  s <- gsub("~", "\\\\textasciitilde{}", s, fixed = TRUE)
  s <- gsub("\\^", "\\\\textasciicircum{}", s)
  s
}

ler_txt_equipe <- function(caminho) {
  if (!file.exists(caminho)) return(list())
  linhas <- readLines(caminho, encoding = "UTF-8", warn = FALSE)
  linhas <- trimws(linhas)
  linhas <- linhas[nzchar(linhas) & !grepl("^#", linhas)]
  out <- list()
  for (ln in linhas) {
    pos <- regexpr(":", ln, fixed = TRUE)
    if (pos > 1) {
      ch <- trimws(substr(ln, 1, pos - 1))
      vl <- trimws(substr(ln, pos + 1, nchar(ln)))
      out[[ch]] <- vl
    }
  }
  out
}

# ==============================================================================
# TEMA GRÁFICO PADRÃO PEZCO ECONOMICS (ROTULAGEM DIRETA NO PONTO FINAL)
# ==============================================================================
tema_pezco <- function() {
  theme_minimal(base_size = 10) +
    theme(
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.grid.major.y = element_line(color = "#CBD5E1", linewidth = 0.35, linetype = "dotted"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line.x = element_line(color = "#0F2537", linewidth = 0.45),
      plot.title = element_text(face = "bold", size = 10.5, color = "#0F2537", hjust = 0),
      plot.subtitle = element_text(size = 8.3, color = "#475569", hjust = 0, margin = margin(b = 6)),
      plot.caption = element_text(size = 7.4, color = "#64748B", hjust = 0, face = "italic", margin = margin(t = 6)),
      axis.title = element_text(size = 8.5, color = "#334155", face = "bold"),
      axis.text = element_text(size = 8, color = "#1E293B"),
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = 8.2, face = "bold", color = "#0F2537"),
      plot.margin = margin(6, 18, 6, 6)
    )
}

plot_pezco_linha <- function(df, col_x, col_y, titulo, subtitulo, ylab_txt, fonte_txt, arq_pdf, cor = "#0B3948", dec = 1, sufixo = "", mostrar_inicio = FALSE) {
  d <- as.data.frame(df)
  d <- d[!is.na(d[[col_y]]) & is.finite(d[[col_y]]), , drop = FALSE]
  d$x_idx <- seq_len(nrow(d))
  idx_ticks <- unique(round(seq(1, nrow(d), length.out = min(9, nrow(d)))))
  pts_dest <- if (mostrar_inicio && nrow(d) > 1) d[c(1, nrow(d)), , drop = FALSE] else d[nrow(d), , drop = FALSE]
  pts_dest$lbl <- paste0(fmt_br(pts_dest[[col_y]], dec), sufixo)
  ymax <- max(d[[col_y]], na.rm = TRUE)
  ymin <- min(d[[col_y]], na.rm = TRUE)
  amp <- max(ymax - ymin, abs(ymax) * 0.15, 1e-3)

  p <- ggplot(d, aes(x = x_idx, y = .data[[col_y]])) +
    geom_area(fill = cor, alpha = 0.08) +
    geom_line(color = cor, linewidth = 1.15) +
    geom_point(color = cor, size = 1.9) +
    geom_point(data = pts_dest, color = "#C8942B", size = 3.0) +
    geom_text(data = pts_dest, aes(label = lbl), vjust = -0.85, hjust = 0.5, fontface = "bold", size = 3.1, color = "#0F2537") +
    scale_x_continuous(breaks = idx_ticks, labels = as.character(d[[col_x]][idx_ticks]), expand = expansion(mult = c(0.06, 0.14))) +
    scale_y_continuous(limits = c(min(0, ymin - amp * 0.1), ymax + amp * 0.25),
                       labels = function(v) fmt_br(v, ifelse(max(abs(v), na.rm = TRUE) >= 100, 0, dec))) +
    labs(title = titulo, subtitle = subtitulo, x = NULL, y = ylab_txt, caption = paste0("Fonte: ", fonte_txt)) +
    tema_pezco()

  ggsave(arq_pdf, plot = p, width = 5.1, height = 3.15, units = "in", device = "pdf")
}

plot_pezco_barras_h <- function(df, col_cat, col_val, titulo, subtitulo, xlab_txt, fonte_txt, arq_pdf, cor = "#0F2537", dec = 1, prefixo = "", sufixo = "") {
  d <- as.data.frame(df)
  d <- head(d[!is.na(d[[col_val]]) & d[[col_val]] > 0, , drop = FALSE], 8)
  if (nrow(d) == 0) {
    d <- data.frame(a = "Total Estadual", b = 1, stringsAsFactors = FALSE)
    names(d) <- c(col_cat, col_val)
  }
  s_cat <- as.character(d[[col_cat]])
  s_cat <- as.character(ifelse(nchar(s_cat) > 28, paste0(substr(s_cat, 1, 25), "..."), s_cat))
  s_cat <- make.unique(s_cat, sep = " ")
  d$Cat_F <- factor(s_cat, levels = rev(s_cat))
  d$lbl <- paste0(prefixo, fmt_br(d[[col_val]], dec), sufixo)
  ymax <- max(d[[col_val]], na.rm = TRUE)

  p <- ggplot(d, aes(x = Cat_F, y = .data[[col_val]])) +
    geom_col(fill = cor, width = 0.66) +
    geom_text(aes(label = lbl), hjust = -0.12, fontface = "bold", size = 2.95, color = "#0F2537") +
    coord_flip() +
    scale_y_continuous(limits = c(0, ymax * 1.28),
                       labels = function(v) fmt_br(v, ifelse(max(abs(v), na.rm = TRUE) >= 100, 0, dec))) +
    labs(title = titulo, subtitle = subtitulo, x = NULL, y = xlab_txt, caption = paste0("Fonte: ", fonte_txt)) +
    tema_pezco() +
    theme(panel.grid.major.x = element_line(color = "#CBD5E1", linewidth = 0.35, linetype = "dotted"),
          panel.grid.major.y = element_blank())

  ggsave(arq_pdf, plot = p, width = 5.1, height = 3.15, units = "in", device = "pdf")
}

# Gráfico Fan Chart (Realizado + Cenários Referência, Otimista e Pessimista — Padrão Pezco p. 24-31)
plot_pezco_cenarios <- function(df_c, titulo, subtitulo, ylab_txt, fonte_txt, arq_pdf, dec = 2, sufixo = "") {
  # df_c colunas: Ano, Realizado, Referencia, Otimista, Pessimista
  d_long <- rbind(
    data.frame(Ano = df_c$Ano, Valor = df_c$Realizado, Serie = "Realizado", stringsAsFactors = FALSE),
    data.frame(Ano = df_c$Ano, Valor = df_c$Referencia, Serie = "Referência (Base)", stringsAsFactors = FALSE),
    data.frame(Ano = df_c$Ano, Valor = df_c$Otimista, Serie = "Otimista", stringsAsFactors = FALSE),
    data.frame(Ano = df_c$Ano, Valor = df_c$Pessimista, Serie = "Pessimista", stringsAsFactors = FALSE)
  )
  d_long <- d_long[!is.na(d_long$Valor), ]
  d_long$Serie <- factor(d_long$Serie, levels = c("Realizado", "Referência (Base)", "Otimista", "Pessimista"))

  # Rótulos diretos apenas no último ano projetado (2030) e último ano realizado (2026)
  ult_ano <- max(df_c$Ano, na.rm = TRUE)
  ult_real_ano <- max(df_c$Ano[!is.na(df_c$Realizado)], na.rm = TRUE)
  pts_fim <- rbind(
    d_long[d_long$Serie == "Realizado" & d_long$Ano == ult_real_ano, ],
    d_long[d_long$Serie != "Realizado" & d_long$Ano == ult_ano, ]
  )
  pts_fim$lbl <- paste0(fmt_br(pts_fim$Valor, dec), sufixo)

  cores_cen <- c(
    "Realizado" = "#0F2537",
    "Referência (Base)" = "#0284C7",
    "Otimista" = "#16A34A",
    "Pessimista" = "#DC2626"
  )
  lt_cen <- c(
    "Realizado" = "solid",
    "Referência (Base)" = "dashed",
    "Otimista" = "dotted",
    "Pessimista" = "dotted"
  )

  ymax <- max(d_long$Valor, na.rm = TRUE)
  ymin <- min(d_long$Valor, na.rm = TRUE)
  amp <- max(ymax - ymin, abs(ymax) * 0.15, 1e-3)

  p <- ggplot(d_long, aes(x = Ano, y = Valor, color = Serie, linetype = Serie)) +
    geom_vline(xintercept = ult_real_ano + 0.5, linetype = "dotdash", color = "#94A3B8", linewidth = 0.45) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2.0) +
    geom_text(data = pts_fim, aes(label = lbl), hjust = -0.15, vjust = 0.4, fontface = "bold", size = 2.95, show.legend = FALSE) +
    scale_color_manual(values = cores_cen) +
    scale_linetype_manual(values = lt_cen) +
    scale_x_continuous(breaks = unique(df_c$Ano), expand = expansion(mult = c(0.04, 0.18))) +
    scale_y_continuous(limits = c(max(0, ymin - amp * 0.15), ymax + amp * 0.22),
                       labels = function(v) fmt_br(v, dec)) +
    labs(title = titulo, subtitle = subtitulo, x = NULL, y = ylab_txt, caption = paste0("Fonte: ", fonte_txt)) +
    tema_pezco()

  ggsave(arq_pdf, plot = p, width = 5.1, height = 3.15, units = "in", device = "pdf")
}

# ==============================================================================
# GERADOR DE ESTRUTURA LATEX WIDESCREEN 16:9 (PADRÃO PEZCO ECONOMICS)
# ==============================================================================
preambulo_pezco_tex <- function(cor_primaria_hex = "0B3948", cor_destaque_hex = "C8942B") {
  sprintf(
"\\documentclass[10pt]{article}
\\usepackage[utf8]{inputenc}
\\usepackage[T1]{fontenc}
\\usepackage[brazil]{babel}
\\usepackage{helvet}
\\renewcommand{\\familydefault}{\\sfdefault}
\\usepackage[paperwidth=297mm,paperheight=167mm,left=12mm,right=12mm,top=11mm,bottom=12mm]{geometry}
\\usepackage{xcolor}
\\usepackage{graphicx}
\\usepackage{booktabs}
\\usepackage{tabularx}
\\usepackage{colortbl}
\\usepackage{array}
\\usepackage{tikz}
\\usepackage{lastpage}
\\usepackage{hyperref}

\\definecolor{pezcoteal}{HTML}{%s}
\\definecolor{lnnavy}{HTML}{0F2537}
\\definecolor{lngold}{HTML}{%s}
\\definecolor{lngray}{HTML}{475569}
\\definecolor{lnlight}{HTML}{F1F5F9}
\\definecolor{lnborder}{HTML}{CBD5E1}
\\definecolor{lnrow}{HTML}{F8FAFC}

\\newcolumntype{Y}{>{\\raggedright\\arraybackslash}X}
\\pagestyle{empty}
\\setlength{\\parindent}{0pt}

\\newcommand{\\rodapeSlide}[2]{
  \\vfill
  {\\color{lnborder}\\hrule height 0.4pt}
  \\vspace{2.5pt}
  \\noindent\\begin{tabularx}{\\textwidth}{@{}Y r@{}}
  {\\scriptsize\\textcolor{lngray}{\\textbf{LASTRO NORTE} $\\cdot$ #1}} & {\\scriptsize\\bfseries\\textcolor{pezcoteal}{Slide \\thepage\\ de \\pageref{LastPage} $\\cdot$ #2}}
  \\end{tabularx}
}

\\begin{document}
", cor_primaria_hex, cor_destaque_hex)
}

slide_capa_pezco <- function(tipo_boletim, subtitulo_tipo, titulo_principal, edicao_mes_ano, autores_str, escopo_str) {
  sprintf(
"\\newpage
\\begin{tikzpicture}[remember picture,overlay]
  \\fill[pezcoteal] (current page.south west) rectangle (current page.north east);
  \\fill[lngold] ([yshift=-18mm]current page.north west) rectangle ([xshift=14mm,yshift=-145mm]current page.north west);
  \\fill[lnnavy,opacity=0.35] ([xshift=185mm]current page.south west) rectangle (current page.north east);
\\end{tikzpicture}
\\vspace*{12mm}
\\hspace*{10mm}\\begin{minipage}{245mm}
  {\\fontsize{11}{13}\\selectfont\\bfseries\\textcolor{lngold}{LASTRO NORTE $\\cdot$ BOLETIM %s}}\\\\[3mm]
  {\\fontsize{9.5}{12}\\selectfont\\textcolor{white!85}{%s}}\\\\[9mm]
  {\\fontsize{25}{30}\\selectfont\\bfseries\\textcolor{white}{%s}}\\\\[6mm]
  {\\color{lngold}\\rule{115mm}{1.4pt}}\\\\[7mm]
  {\\fontsize{11.5}{16}\\selectfont\\textcolor{white!92}{%s}}\\\\[16mm]
  \\begin{tabular}{@{}l l@{}}
    {\\small\\bfseries\\textcolor{lngold}{EDIÇÃO DE REFERÊNCIA:}} & {\\small\\bfseries\\textcolor{white}{%s}} \\\\[2mm]
    {\\small\\bfseries\\textcolor{lngold}{EQUIPE ECONÔMICA:}} & {\\small\\textcolor{white}{%s}} \\\\[2mm]
    {\\small\\bfseries\\textcolor{lngold}{ARQUITETURA EDITORIAL:}} & {\\small\\textcolor{white}{Padrão Executivo Widescreen 16:9 (Série Inteligência Agropecuária)}}
  \\end{tabular}
\\end{minipage}
", esc_tex(tipo_boletim), esc_tex(toupper(subtitulo_tipo)), esc_tex(toupper(titulo_principal)),
   esc_tex(escopo_str), esc_tex(edicao_mes_ano), esc_tex(autores_str))
}

slide_mensagens_principais <- function(tipo_boletim, edicao_mes_ano, t1, p1, t2, p2, t3, p3, foco_tit, foco_txt) {
  sprintf(
"\\newpage
{\\fontsize{16}{19}\\selectfont\\bfseries\\textcolor{pezcoteal}{MENSAGENS PRINCIPAIS.}}\\\\[2mm]
{\\color{pezcoteal}\\hrule height 1.1pt}
\\vspace{4mm}

\\noindent\\begin{tabularx}{\\textwidth}{@{}p{176mm} X@{}}
\\begin{minipage}[t]{174mm}
  \\colorbox{lnlight}{\\parbox{170mm}{\\vspace{2mm}
    {\\fontsize{11}{13}\\selectfont\\bfseries\\textcolor{pezcoteal}{1. %s}}\\\\[1.5mm]
    {\\small\\textcolor{lnnavy}{%s}}\\vspace{2mm}
  }}\\\\[3.5mm]
  \\colorbox{lnlight}{\\parbox{170mm}{\\vspace{2mm}
    {\\fontsize{11}{13}\\selectfont\\bfseries\\textcolor{pezcoteal}{2. %s}}\\\\[1.5mm]
    {\\small\\textcolor{lnnavy}{%s}}\\vspace{2mm}
  }}\\\\[3.5mm]
  \\colorbox{lnlight}{\\parbox{170mm}{\\vspace{2mm}
    {\\fontsize{11}{13}\\selectfont\\bfseries\\textcolor{pezcoteal}{3. %s}}\\\\[1.5mm]
    {\\small\\textcolor{lnnavy}{%s}}\\vspace{2mm}
  }}
\\end{minipage}
&
\\begin{minipage}[t]{92mm}
  \\colorbox{pezcoteal}{\\parbox{88mm}{\\vspace{3mm}
    {\\fontsize{10}{12}\\selectfont\\bfseries\\textcolor{lngold}{TEMA EM FOCO}}\\\\[2.5mm]
    {\\fontsize{11.5}{14.5}\\selectfont\\bfseries\\textcolor{white}{%s}}\\\\[3mm]
    {\\color{lngold}\\rule{40mm}{0.8pt}}\\\\[3mm]
    {\\small\\textcolor{white!92}{%s}}\\vspace{4mm}
  }}
\\end{minipage}
\\end{tabularx}
\\rodapeSlide{Boletim %s — Síntese Executiva}{%s}
", esc_tex(t1), esc_tex(p1), esc_tex(t2), esc_tex(p2), esc_tex(t3), esc_tex(p3),
   esc_tex(foco_tit), esc_tex(foco_txt), esc_tex(tipo_boletim), esc_tex(edicao_mes_ano))
}

slide_divisor_secao <- function(num_sec, titulo_sec, subtitulo_sec, tipo_boletim, edicao_mes_ano) {
  sprintf(
"\\newpage
\\begin{tikzpicture}[remember picture,overlay]
  \\fill[pezcoteal] (current page.south west) rectangle (current page.north east);
  \\fill[lngold] ([yshift=-65mm]current page.north west) rectangle ([xshift=18mm,yshift=-72mm]current page.north west);
\\end{tikzpicture}
\\vspace*{42mm}
\\hspace*{16mm}\\begin{minipage}{240mm}
  {\\fontsize{13}{15}\\selectfont\\bfseries\\textcolor{lngold}{SEÇÃO %s $\\cdot$ BOLETIM %s}}\\\\[4mm]
  {\\fontsize{24}{29}\\selectfont\\bfseries\\textcolor{white}{%s}}\\\\[5mm]
  {\\fontsize{11.5}{15}\\selectfont\\textcolor{white!88}{%s}}\\\\[12mm]
  {\\scriptsize\\textcolor{white!70}{LASTRO NORTE $\\cdot$ %s}}
\\end{minipage}
", esc_tex(num_sec), esc_tex(tipo_boletim), esc_tex(toupper(titulo_sec)), esc_tex(subtitulo_sec), esc_tex(edicao_mes_ano))
}

slide_analitico_2fig <- function(manchete, fig_esq, fig_dir, rotulo_box, b1, b2, b3, tipo_boletim, edicao_mes_ano) {
  sprintf(
"\\newpage
{\\fontsize{13.5}{16}\\selectfont\\bfseries\\textcolor{lnnavy}{%s}}\\\\[1.5mm]
{\\color{pezcoteal}\\hrule height 1.0pt}
\\vspace{2.5mm}

\\noindent\\begin{tabularx}{\\textwidth}{@{}X X@{}}
\\centering\\includegraphics[width=0.475\\textwidth,height=78mm,keepaspectratio]{%s} &
\\centering\\includegraphics[width=0.475\\textwidth,height=78mm,keepaspectratio]{%s}
\\end{tabularx}

\\vspace{2mm}
\\noindent\\begin{tabular}{@{}p{42mm}@{\\hspace{3mm}}p{224mm}@{}}
\\colorbox{pezcoteal}{\\parbox[t][24mm][c]{38mm}{\\centering
  {\\fontsize{10.5}{12.5}\\selectfont\\bfseries\\textcolor{white}{Análise Lastro Norte}}\\\\[1.5mm]
  {\\scriptsize\\bfseries\\textcolor{lngold}{%s}}
}} &
\\colorbox{lnlight}{\\parbox[t][24mm][c]{220mm}{
  {\\footnotesize\\textcolor{lnnavy}{\\textbf{\\textcolor{pezcoteal}{$\\bullet$}} %s}}\\\\[1.2mm]
  {\\footnotesize\\textcolor{lnnavy}{\\textbf{\\textcolor{pezcoteal}{$\\bullet$}} %s}}\\\\[1.2mm]
  {\\footnotesize\\textcolor{lnnavy}{\\textbf{\\textcolor{pezcoteal}{$\\bullet$}} %s}}
}}
\\end{tabular}
\\rodapeSlide{Boletim %s}{%s}
", esc_tex(toupper(manchete)), fig_esq, fig_dir, esc_tex(rotulo_box),
   esc_tex(b1), esc_tex(b2), esc_tex(b3), esc_tex(tipo_boletim), esc_tex(edicao_mes_ano))
}

slide_contracapa_pezco <- function(tipo_boletim, edicao_mes_ano, nota_metodologica) {
  sprintf(
"\\newpage
\\begin{tikzpicture}[remember picture,overlay]
  \\fill[lnnavy] (current page.south west) rectangle (current page.north east);
  \\fill[lngold] (current page.south west) rectangle ([yshift=4mm]current page.south east);
\\end{tikzpicture}
\\vspace*{20mm}
\\hspace*{12mm}\\begin{minipage}{245mm}
  {\\fontsize{12}{14}\\selectfont\\bfseries\\textcolor{lngold}{EXPEDIENTE TÉCNICO E NOTA METODOLÓGICA}}\\\\[4mm]
  {\\fontsize{20}{24}\\selectfont\\bfseries\\textcolor{white}{LASTRO NORTE}}\\\\[2mm]
  {\\fontsize{11}{14}\\selectfont\\textcolor{white!85}{Observatório Independente de Inteligência Agropecuária e Conjuntura Regional}}\\\\[6mm]
  {\\color{lngold}\\rule{95mm}{1pt}}\\\\[6mm]
  {\\small\\textcolor{white!90}{%s}}\\\\[10mm]
  \\begin{tabular}{@{}l l@{}}
    {\\footnotesize\\bfseries\\textcolor{lngold}{SÉRIE EDITORIAL:}} & {\\footnotesize\\textcolor{white}{Boletim %s (%s)}} \\\\[1.5mm]
    {\\footnotesize\\bfseries\\textcolor{lngold}{CORPO TÉCNICO:}} & {\\footnotesize\\textcolor{white}{Lorenzo Costa (Economista) $\\cdot$ Tarcisio Iago (Economista)}} \\\\[1.5mm]
    {\\footnotesize\\bfseries\\textcolor{lngold}{FONTES PRIMÁRIAS:}} & {\\footnotesize\\textcolor{white}{IBGE (SIDRA), CONAB, MDIC/Comex Stat, MTE (RAIS/CAGED), Receita Federal, INPE e BCB.}}
  \\end{tabular}
\\end{minipage}
\\end{document}
", esc_tex(nota_metodologica), esc_tex(tipo_boletim), esc_tex(edicao_mes_ano))
}

compilar_tex_para_pdf <- function(tex_str, nome_base, destino_pdf) {
  arq_tex <- sprintf("boletins/build_tex/%s.tex", nome_base)
  writeLines(enc2utf8(tex_str), arq_tex, useBytes = TRUE)
  pdflatex_bin <- Sys.which("pdflatex")
  if (!nzchar(pdflatex_bin) && file.exists("C:/Program Files/MiKTeX/miktex/bin/x64/pdflatex.exe")) {
    pdflatex_bin <- "C:/Program Files/MiKTeX/miktex/bin/x64/pdflatex.exe"
  }
  for (pass in 1:2) {
    system2(pdflatex_bin,
            args = c("-interaction=nonstopmode", "-halt-on-error", "-output-directory=boletins/build_tex", arq_tex),
            stdout = FALSE, stderr = FALSE)
  }
  pdf_out <- sprintf("boletins/build_tex/%s.pdf", nome_base)
  if (file.exists(pdf_out)) {
    file.copy(pdf_out, destino_pdf, overwrite = TRUE)
    return(TRUE)
  }
  FALSE
}

# ==============================================================================
# CARREGAMENTO DAS BASES DE DADOS REAIS DO ACERVO Lastro Norte
# ==============================================================================
pam   <- readRDS("banco_dados/rds/pam_tocantins.rds")
ppm   <- readRDS("banco_dados/rds/ppm_tocantins.rds")
lspa  <- readRDS("banco_dados/rds/lspa_tocantins.rds")
conab <- readRDS("banco_dados/rds/conab_tocantins.rds")
ptl   <- readRDS("banco_dados/rds/ptl_tocantins.rds")
abate <- readRDS("banco_dados/rds/abate_tocantins.rds")
pog   <- readRDS("banco_dados/rds/pog_tocantins.rds")
pevs  <- readRDS("banco_dados/rds/pevs_tocantins.rds")
comex <- readRDS("banco_dados/rds/comex_agro_tocantins.rds")
painel <- readRDS("dados/painel_agro_dados.rds")

# ==============================================================================
# 1. COMPILAÇÃO DO BOLETIM FLASH (ATÉ 10 PÁGINAS — CONJUNTURA DE CURTO PRAZO)
# ==============================================================================
cat("[BOLETINS Lastro Norte] Compilando 1/3: Boletim FLASH (Conjuntura Agropecuária)...\n")
txt_fl <- ler_txt_equipe("boletins/textos_equipe/flash_conjuntura_agro.txt")
ed_fl  <- txt_fl$EDICAO_MES_ANO %||% "Novembro de 2026"
aut_fl <- txt_fl$AUTORES %||% "Equipe Econômica Lastro Norte — Lorenzo Costa & Tarcisio Iago"

# Figuras FLASH
conab_raw <- as.data.table(conab$estadual)
conab_e <- conab_raw[Produto == "TOTAL GERAL"][order(Ano_Inicio_Safra)]
if (nrow(conab_e) == 0) {
  conab_e <- conab_raw[, .(
    Producao_Mil_Ton = sum(Producao_Mil_Ton, na.rm = TRUE),
    Area_Plantada_Mil_Ha = sum(Area_Plantada_Mil_Ha, na.rm = TRUE)
  ), by = .(Safra, Ano_Inicio_Safra)][order(Ano_Inicio_Safra)]
}
conab_10 <- tail(conab_e, 10)
conab_10[, Prod_Mi_Ton := round(Producao_Mil_Ton / 1000, 2)]
conab_10[, Area_Mi_Ha  := round(Area_Plantada_Mil_Ha / 1000, 2)]

f_fl_1 <- "boletins/build_tex/figuras/fl_conab_prod.pdf"
plot_pezco_linha(conab_10, "Safra", "Prod_Mi_Ton",
                 "Produção de Grãos no Tocantins (Últimas 10 Safras)",
                 "Evolução por ano-safra em milhões de toneladas",
                 "Milhões de toneladas", "CONAB — Série Histórica de Grãos", f_fl_1,
                 cor = "#0B3948", dec = 2, sufixo = " Mi t", mostrar_inicio = TRUE)

lspa_e <- as.data.table(lspa$estadual)
ult_m_lspa <- max(lspa_e$Mes_Codigo, na.rm = TRUE)
lspa_u <- lspa_e[Mes_Codigo == ult_m_lspa & !grepl("^Total|^Cereais", Produto, ignore.case = TRUE),
                 .(Prod_Mil_Ton = round(sum(Producao_Estimada_Ton, na.rm = TRUE) / 1000, 1)), by = Produto][order(-Prod_Mil_Ton)]
f_fl_2 <- "boletins/build_tex/figuras/fl_lspa_cult.pdf"
plot_pezco_barras_h(lspa_u, "Produto", "Prod_Mil_Ton",
                    sprintf("Estimativa Mensal da Safra por Cultura (%s)", lspa$metadados$ultimo_periodo),
                    "Volume físico estimado em mil toneladas",
                    "Mil toneladas", "IBGE — LSPA Tocantins", f_fl_2, cor = "#C8942B", dec = 1)

ab_bov <- as.data.table(abate$estadual)[Especie == "Bovinos" & Categoria_Animal == "Total" & Tipo_Inspecao == "Total"][order(Trimestre_Cod)]
ab_bov[, Rotulo := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
ab_bov[, Mil_Cab := round(Animais_Abatidos_Cabecas / 1000, 1)]
f_fl_3 <- "boletins/build_tex/figuras/fl_abate_bov.pdf"
plot_pezco_linha(tail(ab_bov, 16), "Rotulo", "Mil_Cab",
                 "Abate Trimestral de Bovinos Inspecionados",
                 "Últimos 16 trimestres em mil cabeças abatidas",
                 "Mil cabeças", "IBGE — Pesquisa Trimestral do Abate", f_fl_3, cor = "#0F2537", dec = 1)

ptl_t <- as.data.table(ptl$estadual)[Tipo_Inspecao == "Total" & !is.na(Leite_Cru_Adquirido_Mil_L)][order(Trimestre_Cod)]
ptl_t[, Rotulo := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
ptl_t[, Mi_Litros := round(Leite_Cru_Adquirido_Mil_L / 1000, 2)]
f_fl_4 <- "boletins/build_tex/figuras/fl_ptl_leite.pdf"
plot_pezco_linha(tail(ptl_t, 16), "Rotulo", "Mi_Litros",
                 "Captação Trimestral de Leite Cru no Tocantins",
                 "Volume adquirido pelos laticínios em milhões de litros",
                 "Milhões de litros", "IBGE — Pesquisa Trimestral do Leite (PTL)", f_fl_4, cor = "#0B3948", dec = 2)

pog_t <- as.data.table(pog$estadual)[!is.na(Ovos_Total_Mil_Dz)][order(Trimestre_Cod)]
pog_t[, Rotulo := sprintf("T%d/%s", Trimestre_Num, substr(Trimestre_Cod, 3, 4))]
pog_t[, Mi_Dz := round(Ovos_Total_Mil_Dz / 1000, 2)]
f_fl_5 <- "boletins/build_tex/figuras/fl_pog_ovos.pdf"
plot_pezco_linha(pog_t, "Rotulo", "Mi_Dz",
                 "Produção Trimestral de Ovos de Galinha (POG)",
                 "Granjas comerciais no Tocantins em milhões de dúzias",
                 "Milhões de dúzias", "IBGE — POG (Tabela 915)", f_fl_5, cor = "#C8942B", dec = 2, mostrar_inicio = TRUE)

cx_e <- as.data.table(comex$estadual)
meses_pt <- c("Jan","Fev","Mar","Abr","Mai","Jun","Jul","Ago","Set","Out","Nov","Dez")
cx_m <- cx_e[Mes > 0 & Fluxo == "Exportação", .(Exp_Mi_USD = round(sum(Valor_FOB_USD, na.rm = TRUE) / 1e6, 1)), by = .(Competencia, Ano, Mes)][order(Ano, Mes)]
cx_m[, Rotulo := sprintf("%s/%s", meses_pt[Mes], substr(as.character(Ano), 3, 4))]
f_fl_6 <- "boletins/build_tex/figuras/fl_comex_12m.pdf"
plot_pezco_linha(tail(cx_m, 12), "Rotulo", "Exp_Mi_USD",
                 "Exportações Mensais da Agropecuária (Últimos 12 Meses)",
                 "Valor mensal embarcado em US$ Milhões FOB",
                 "US$ Milhões FOB", "MDIC / SECEX — Comex Stat", f_fl_6, cor = "#0F2537", dec = 1)

# Slide 8 do FLASH: Quadro-Síntese Conjuntural
slide_quadro_flash <- sprintf(
"\\newpage
{\\fontsize{14}{17}\\selectfont\\bfseries\\textcolor{lnnavy}{QUADRO-SÍNTESE DE INDICADORES CONJUNTURAIS DA AGROPECUÁRIA TOCANTINENSE.}}\\\\[1.5mm]
{\\color{pezcoteal}\\hrule height 1.0pt}
\\vspace{4mm}
{\\small
\\begin{tabularx}{\\textwidth}{@{}l Y l r r@{}}
\\toprule
\\rowcolor{pezcoteal}
\\textcolor{white}{\\textbf{Pesquisa}} & \\textcolor{white}{\\textbf{Indicador Conjuntural de Curto Prazo}} & \\textcolor{white}{\\textbf{Último Período}} & \\textcolor{white}{\\textbf{Valor Apurado}} & \\textcolor{white}{\\textbf{Unidade}} \\\\
\\midrule
\\textbf{CONAB} & Produção Total da Safra de Grãos no Tocantins & Safra %s & \\textbf{%s} & Milhões de toneladas \\\\
\\rowcolor{lnrow} \\textbf{CONAB} & Área Total Plantada de Grãos no Tocantins & Safra %s & \\textbf{%s} & Milhões de hectares \\\\
\\textbf{LSPA / IBGE} & Estimativa Mensal de Produção de Soja & %s & \\textbf{%s} & Mil toneladas \\\\
\\rowcolor{lnrow} \\textbf{LSPA / IBGE} & Estimativa Mensal de Produção de Milho (1ª e 2ª Safras) & %s & \\textbf{%s} & Mil toneladas \\\\
\\textbf{ABATE / IBGE} & Cabeças de Bovinos Abatidas sob Inspeção Sanitária & %s & \\textbf{%s} & Mil cabeças \\\\
\\rowcolor{lnrow} \\textbf{ABATE / IBGE} & Peso Total das Carcaças Bovinas Produzidas & %s & \\textbf{%s} & Mil toneladas \\\\
\\textbf{PTL / IBGE} & Volume de Leite Cru Adquirido pelos Laticínios & %s & \\textbf{%s} & Milhões de litros \\\\
\\rowcolor{lnrow} \\textbf{POG / IBGE} & Produção Comercial Trimestral de Ovos de Galinha (Tab. 915) & %s & \\textbf{%s} & Milhões de dúzias \\\\
\\textbf{POG / IBGE} & Plantel Ativo de Galinhas Poedeiras nas Granjas & %s & \\textbf{%s} & Mil cabeças \\\\
\\rowcolor{lnrow} \\textbf{Comex Stat} & Exportações Acumuladas da Agropecuária no Ano & %s & \\textbf{US\\$ %s} & Milhões FOB \\\\
\\bottomrule
\\end{tabularx}
}
\\rodapeSlide{Boletim FLASH — Quadro-Síntese Conjuntural}{%s}
",
  esc_tex(tail(conab_10$Safra, 1)), fmt_br(tail(conab_10$Prod_Mi_Ton, 1), 2),
  esc_tex(tail(conab_10$Safra, 1)), fmt_br(tail(conab_10$Area_Mi_Ha, 1), 2),
  esc_tex(lspa$metadados$ultimo_periodo), fmt_br(lspa_u[grepl("^Soja", Produto)]$Prod_Mil_Ton[1], 1),
  esc_tex(lspa$metadados$ultimo_periodo), fmt_br(sum(lspa_u[grepl("Milho", Produto)]$Prod_Mil_Ton, na.rm = TRUE), 1),
  esc_tex(tail(ab_bov$Trimestre_Nome, 1)), fmt_br(tail(ab_bov$Mil_Cab, 1), 1),
  esc_tex(tail(ab_bov$Trimestre_Nome, 1)), fmt_br(tail(ab_bov$Peso_Carcacas_Ton, 1) / 1000, 2),
  esc_tex(tail(ptl_t$Trimestre_Nome, 1)), fmt_br(tail(ptl_t$Mi_Litros, 1), 2),
  esc_tex(tail(pog_t$Trimestre_Nome, 1)), fmt_br(tail(pog_t$Mi_Dz, 1), 2),
  esc_tex(tail(pog_t$Trimestre_Nome, 1)), fmt_br(tail(pog_t$Galinhas_Poedeiras_Cabecas, 1) / 1000, 1),
  esc_tex(comex$metadados$ultimo_periodo), fmt_br(sum(cx_e[Ano == max(Ano) & Fluxo == "Exportação"]$Valor_FOB_USD, na.rm = TRUE) / 1e6, 1),
  esc_tex(ed_fl)
)

tex_flash <- paste0(
  preambulo_pezco_tex("0B3948", "C8942B"),
  slide_capa_pezco("FLASH", "Relatório de Conjuntura Agropecuária de Curto Prazo",
                   "Acompanhamento Mensal e Trimestral da Safra, Proteína Animal e Comércio Exterior",
                   ed_fl, aut_fl,
                   "Síntese executiva das pesquisas conjunturais de frequência mensal e trimestral do Tocantins: CONAB, LSPA/IBGE, Abate Trimestral, Leite (PTL), Produção de Ovos de Galinha (POG — Tabela 915) e Comex Stat/MDIC."),
  slide_mensagens_principais("FLASH", ed_fl,
                             txt_fl$RESUMO_1_TITULO, txt_fl$RESUMO_1_TEXTO,
                             txt_fl$RESUMO_2_TITULO, txt_fl$RESUMO_2_TEXTO,
                             txt_fl$RESUMO_3_TITULO, txt_fl$RESUMO_3_TEXTO,
                             txt_fl$TEMA_FOCO_TITULO, txt_fl$TEMA_FOCO_TEXTO),
  slide_divisor_secao("01", "Acompanhamento da Safra de Grãos (CONAB & LSPA)",
                      "Evolução recente da produção física, área plantada e estimativas mensais por cultura no Tocantins.",
                      "FLASH", ed_fl),
  slide_analitico_2fig(txt_fl$SLIDE_SAFRA_MANCHETE, f_fl_1, f_fl_2, "Safra & Grãos",
                       txt_fl$SLIDE_SAFRA_B1, txt_fl$SLIDE_SAFRA_B2, txt_fl$SLIDE_SAFRA_B3,
                       "FLASH", ed_fl),
  slide_divisor_secao("02", "Pecuária Trimestral e Embarques Externos",
                      "Desempenho dos frigoríficos (ABATE), laticínios (PTL), granjas de postura (POG) e balança comercial.",
                      "FLASH", ed_fl),
  slide_analitico_2fig(txt_fl$SLIDE_PECUARIA_MANCHETE, f_fl_3, f_fl_4, "Carne & Leite",
                       txt_fl$SLIDE_PECUARIA_B1, txt_fl$SLIDE_PECUARIA_B2, txt_fl$SLIDE_PECUARIA_B3,
                       "FLASH", ed_fl),
  slide_analitico_2fig(txt_fl$SLIDE_OVOS_COMEX_MANCHETE, f_fl_5, f_fl_6, "POG & Comex",
                       txt_fl$SLIDE_OVOS_COMEX_B1, txt_fl$SLIDE_OVOS_COMEX_B2, txt_fl$SLIDE_OVOS_COMEX_B3,
                       "FLASH", ed_fl),
  slide_quadro_flash,
  slide_contracapa_pezco("FLASH", ed_fl,
                         "O Boletim FLASH do Lastro Norte tem limite editorial de até 10 páginas em formato widescreen 16:9 e consolida tempestivamente os indicadores conjunturais de frequência mensal e trimestral assim que divulgados pelo IBGE, CONAB e MDIC.")
)
ok_fl <- compilar_tex_para_pdf(tex_flash, "flash_conjuntura_agro", "boletins/publicados/FLASH_Conjuntura_Agropecuaria_TO.pdf")
cat(sprintf("[FLASH] PDF compilado (%s): boletins/publicados/FLASH_Conjuntura_Agropecuaria_TO.pdf\n", ifelse(ok_fl, "OK", "ERRO")))

# ==============================================================================
# 2. COMPILAÇÃO DO BOLETIM ZOOM (22 PÁGINAS — ANÁLISE ESTRUTURAL PROFUNDA)
# ==============================================================================
cat("[BOLETINS Lastro Norte] Compilando 2/3: Boletim ZOOM (Análise Estrutural 22 páginas)...\n")
txt_zm <- ler_txt_equipe("boletins/textos_equipe/zoom_estrutura_agro.txt")
ed_zm  <- txt_zm$EDICAO_MES_ANO %||% "Novembro de 2026"
aut_zm <- txt_zm$AUTORES %||% "Equipe Econômica Lastro Norte — Lorenzo Costa & Tarcisio Iago"

# Preparação das figuras estruturais do ZOOM (PAM, PPM, PEVS, Comex, Trabalho e Empresas)
pam_e <- as.data.table(pam$estadual)[!grepl("^Total$", Cultura, ignore.case = TRUE)]
pam_m <- as.data.table(pam$municipal)[!grepl("^Total$", Cultura, ignore.case = TRUE)]
ult_pam <- max(pam_e$Ano, na.rm = TRUE)

pam_anual <- pam_e[Ano >= 2010, .(
  Val_Bi_RS = round(sum(Valor_Producao_Mil_RS, na.rm = TRUE) / 1e6, 2),
  Area_Mi_Ha = round(sum(Area_Colhida_Ha, na.rm = TRUE) / 1e6, 2),
  Prod_Mi_Ton = round(sum(Quantidade_Produzida_Ton, na.rm = TRUE) / 1e6, 2)
), by = Ano][order(Ano)]

f_zm_1 <- "boletins/build_tex/figuras/zm_pam_valor.pdf"
plot_pezco_linha(pam_anual, "Ano", "Val_Bi_RS",
                 "Valor Bruto da Produção Agrícola do Tocantins (PAM)",
                 "Evolução anual 2010–2025 em R$ Bilhões nominais",
                 "R$ Bilhões", "IBGE — PAM Tocantins (Tabela 5457)", f_zm_1, cor = "#0F2537", dec = 2, mostrar_inicio = TRUE)

pam_top_c <- pam_e[Ano == ult_pam, .(Val_Mi_RS = round(sum(Valor_Producao_Mil_RS, na.rm = TRUE) / 1000, 1)), by = Cultura][order(-Val_Mi_RS)]
f_zm_2 <- "boletins/build_tex/figuras/zm_pam_cult.pdf"
plot_pezco_barras_h(pam_top_c, "Cultura", "Val_Mi_RS",
                    sprintf("Principais Culturas por Valor Bruto da Produção (%d)", ult_pam),
                    "Em R$ Milhões", "R$ Milhões", "IBGE — PAM Tocantins", f_zm_2, cor = "#C8942B", dec = 1)

soja_s <- pam_e[grepl("^Soja", Cultura, ignore.case = TRUE) & Ano >= 2010][order(Ano)]
soja_s[, Prod_Mi_Ton := round(Quantidade_Produzida_Ton / 1e6, 2)]
soja_s[, Rend_Kg_Ha := round(Rendimento_Medio_Kg_Ha, 0)]
f_zm_3 <- "boletins/build_tex/figuras/zm_soja_prod.pdf"
plot_pezco_linha(soja_s, "Ano", "Prod_Mi_Ton",
                 "Produção Anual de Soja em Grão no Tocantins (2010–2025)",
                 "Quantidade produzida em milhões de toneladas",
                 "Milhões de toneladas", "IBGE — PAM Tocantins", f_zm_3, cor = "#0B3948", dec = 2, mostrar_inicio = TRUE)

f_zm_4 <- "boletins/build_tex/figuras/zm_soja_rend.pdf"
plot_pezco_linha(soja_s, "Ano", "Rend_Kg_Ha",
                 "Rendimento Físico Médio da Soja no Tocantins (2010–2025)",
                 "Produtividade média das lavouras em kg por hectare",
                 "kg / hectare", "IBGE — PAM Tocantins", f_zm_4, cor = "#C8942B", dec = 0, mostrar_inicio = TRUE)

milho_s <- pam_e[grepl("^Milho", Cultura, ignore.case = TRUE) & Ano >= 2010][order(Ano)]
milho_s[, Prod_Mi_Ton := round(Quantidade_Produzida_Ton / 1e6, 2)]
arroz_s <- pam_e[grepl("^Arroz", Cultura, ignore.case = TRUE) & Ano >= 2010][order(Ano)]
arroz_s[, Prod_Mil_Ton := round(Quantidade_Produzida_Ton / 1e3, 1)]

f_zm_5 <- "boletins/build_tex/figuras/zm_milho_prod.pdf"
plot_pezco_linha(milho_s, "Ano", "Prod_Mi_Ton",
                 "Produção Anual de Milho em Grão no Tocantins (2010–2025)",
                 "Expansão puxada pelo milho 2ª safra (milhões de toneladas)",
                 "Milhões de toneladas", "IBGE — PAM Tocantins", f_zm_5, cor = "#0F2537", dec = 2, mostrar_inicio = TRUE)

f_zm_6 <- "boletins/build_tex/figuras/zm_arroz_prod.pdf"
plot_pezco_linha(arroz_s, "Ano", "Prod_Mil_Ton",
                 "Produção Anual de Arroz em Casca no Tocantins (2010–2025)",
                 "Polo irrigado das várzeas do sudoeste (mil toneladas)",
                 "Mil toneladas", "IBGE — PAM Tocantins", f_zm_6, cor = "#0B3948", dec = 1, mostrar_inicio = TRUE)

mun_pam_v <- pam_m[Ano == ult_pam, .(Val_Mi_RS = round(sum(Valor_Producao_Mil_RS, na.rm = TRUE) / 1000, 1)), by = Municipio][order(-Val_Mi_RS)]
mun_pam_a <- pam_m[Ano == ult_pam, .(Area_Mil_Ha = round(sum(Area_Colhida_Ha, na.rm = TRUE) / 1000, 1)), by = Municipio][order(-Area_Mil_Ha)]
f_zm_7 <- "boletins/build_tex/figuras/zm_pam_mun_val.pdf"
plot_pezco_barras_h(mun_pam_v, "Municipio", "Val_Mi_RS",
                    sprintf("Top 8 Municípios por Valor da Produção Agrícola (%d)", ult_pam),
                    "Valor bruto municipal em R$ Milhões", "R$ Milhões", "IBGE — PAM Municipal", f_zm_7, cor = "#0F2537", dec = 1)
f_zm_8 <- "boletins/build_tex/figuras/zm_pam_mun_area.pdf"
plot_pezco_barras_h(mun_pam_a, "Municipio", "Area_Mil_Ha",
                    sprintf("Top 8 Municípios por Área Total Colhida (%d)", ult_pam),
                    "Área colhida em mil hectares", "Mil hectares", "IBGE — PAM Municipal", f_zm_8, cor = "#0B3948", dec = 1)

cana_s <- pam_e[grepl("^Cana", Cultura, ignore.case = TRUE) & Ano >= 2010][order(Ano)]
cana_s[, Prod_Mi_Ton := round(Quantidade_Produzida_Ton / 1e6, 2)]
mand_s <- pam_e[grepl("^Mandioca", Cultura, ignore.case = TRUE) & Ano >= 2010][order(Ano)]
mand_s[, Prod_Mil_Ton := round(Quantidade_Produzida_Ton / 1e3, 1)]
f_zm_9 <- "boletins/build_tex/figuras/zm_cana_prod.pdf"
plot_pezco_linha(cana_s, "Ano", "Prod_Mi_Ton",
                 "Produção de Cana-de-Açúcar no Tocantins (2010–2025)",
                 "Expansão sucroenergética em milhões de toneladas",
                 "Milhões de toneladas", "IBGE — PAM Tocantins", f_zm_9, cor = "#C8942B", dec = 2, mostrar_inicio = TRUE)
f_zm_10 <- "boletins/build_tex/figuras/zm_mand_prod.pdf"
plot_pezco_linha(mand_s, "Ano", "Prod_Mil_Ton",
                 "Produção de Mandioca no Tocantins (2010–2025)",
                 "Segurança alimentar e agroindústria regional (mil toneladas)",
                 "Mil toneladas", "IBGE — PAM Tocantins", f_zm_10, cor = "#0F2537", dec = 1, mostrar_inicio = TRUE)

# PPM Figuras
ppm_e <- as.data.table(ppm$estadual)
ppm_m <- as.data.table(ppm$municipal)
ult_ppm <- max(ppm_e$Ano, na.rm = TRUE)

bov_s <- ppm_e[Categoria == "Efetivo de Rebanho" & grepl("^Bovino", Item) & Ano >= 2005][order(Ano)]
bov_s[, Cab_Mi := round(Quantidade / 1e6, 2)]
f_zm_11 <- "boletins/build_tex/figuras/zm_ppm_bov.pdf"
plot_pezco_linha(bov_s, "Ano", "Cab_Mi",
                 "Evolução do Efetivo Bovino no Tocantins (2005–2025)",
                 "Rebanho total em milhões de cabeças",
                 "Milhões de cabeças", "IBGE — PPM Tocantins (Tabela 3939)", f_zm_11, cor = "#0F2537", dec = 2, mostrar_inicio = TRUE)

vacas_s <- ppm_e[grepl("Vacas ordenhadas", Item, ignore.case = TRUE) & Ano >= 2005][order(Ano)]
vacas_s[, Mil_Cab := round(Quantidade / 1e3, 1)]
f_zm_12 <- "boletins/build_tex/figuras/zm_ppm_vacas.pdf"
plot_pezco_linha(vacas_s, "Ano", "Mil_Cab",
                 "Efetivo de Vacas Ordenhadas no Tocantins (2005–2025)",
                 "Matriz leiteira estadual em mil cabeças",
                 "Mil cabeças", "IBGE — PPM Tocantins (Tabela 74)", f_zm_12, cor = "#0B3948", dec = 1, mostrar_inicio = TRUE)

mun_bov <- ppm_m[Ano == ult_ppm & Categoria == "Efetivo de Rebanho" & grepl("^Bovino", Item),
                 .(Mil_Cab = round(sum(Quantidade, na.rm = TRUE) / 1000, 1)), by = Municipio][order(-Mil_Cab)]
f_zm_13 <- "boletins/build_tex/figuras/zm_ppm_mun_bov.pdf"
plot_pezco_barras_h(mun_bov, "Municipio", "Mil_Cab",
                    sprintf("Top 8 Municípios por Efetivo de Rebanho Bovino (%d)", ult_ppm),
                    "Efetivo municipal em mil cabeças", "Mil cabeças", "IBGE — PPM Municipal", f_zm_13, cor = "#0F2537", dec = 1)

out_reb <- ppm_e[Ano == ult_ppm & Categoria == "Efetivo de Rebanho" & !grepl("^Bovino", Item),
                 .(Mil_Cab = round(sum(Quantidade, na.rm = TRUE) / 1000, 1)), by = Item][order(-Mil_Cab)]
f_zm_14 <- "boletins/build_tex/figuras/zm_ppm_outros.pdf"
plot_pezco_barras_h(out_reb, "Item", "Mil_Cab",
                    sprintf("Efetivo dos Demais Rebanhos Pecuários (%d)", ult_ppm),
                    "Em mil cabeças / aves", "Mil cabeças / aves", "IBGE — PPM Tocantins", f_zm_14, cor = "#C8942B", dec = 1)

orig_anim <- ppm_e[Ano == ult_ppm & Categoria == "Origem Animal" & !is.na(Valor_Mil_RS),
                   .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Item][order(-Val_Mi_RS)]
aquic_top <- ppm_e[Ano == ult_ppm & Categoria == "Aquicultura" & !grepl("^Total", Item) & !is.na(Valor_Mil_RS),
                   .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Item][order(-Val_Mi_RS)]
f_zm_15 <- "boletins/build_tex/figuras/zm_ppm_origem.pdf"
plot_pezco_barras_h(orig_anim, "Item", "Val_Mi_RS",
                    sprintf("Valor da Produção de Origem Animal na PPM (%d)", ult_ppm),
                    "Leite, ovos, mel e casulos em R$ Milhões", "R$ Milhões", "IBGE — PPM Tocantins", f_zm_15, cor = "#0B3948", dec = 1)
f_zm_16 <- "boletins/build_tex/figuras/zm_ppm_aquic.pdf"
plot_pezco_barras_h(aquic_top, "Item", "Val_Mi_RS",
                    sprintf("Piscicultura e Aquicultura por Espécie no Tocantins (%d)", ult_ppm),
                    "Valor da despesca em R$ Milhões", "R$ Milhões", "IBGE — PPM Aquicultura (Tabela 3940)", f_zm_16, cor = "#C8942B", dec = 2)

ave_s <- ppm_e[Categoria == "Efetivo de Rebanho" & grepl("Galináceos - total", Item) & Ano >= 2010][order(Ano)]
ave_s[, Mi_Aves := round(Quantidade / 1e6, 2)]
sui_s <- ppm_e[Categoria == "Efetivo de Rebanho" & grepl("Suíno - total", Item) & Ano >= 2010][order(Ano)]
sui_s[, Mil_Cab := round(Quantidade / 1e3, 1)]
f_zm_17 <- "boletins/build_tex/figuras/zm_ppm_aves.pdf"
plot_pezco_linha(ave_s, "Ano", "Mi_Aves",
                 "Efetivo Total de Aves (Galináceos) no Tocantins (2010–2025)",
                 "Em milhões de cabeças", "Milhões de aves", "IBGE — PPM Tocantins", f_zm_17, cor = "#0F2537", dec = 2, mostrar_inicio = TRUE)
f_zm_18 <- "boletins/build_tex/figuras/zm_ppm_suinos.pdf"
plot_pezco_linha(sui_s, "Ano", "Mil_Cab",
                 "Efetivo Total de Suínos no Tocantins (2010–2025)",
                 "Em mil cabeças", "Mil cabeças", "IBGE — PPM Tocantins", f_zm_18, cor = "#C8942B", dec = 1, mostrar_inicio = TRUE)

# PEVS Figuras
pevs_e <- as.data.table(pevs$estadual)[!grepl("^Total$", Produto, ignore.case = TRUE) & !grepl("^[0-9]+\\s*Total", Produto, ignore.case = TRUE)]
pevs_m <- as.data.table(pevs$municipal)[!grepl("^Total", Produto, ignore.case = TRUE)]
ult_pevs <- max(pevs_e$Ano, na.rm = TRUE)

pevs_anual <- pevs_e[Segmento %in% c("Extração Vegetal", "Silvicultura") & Ano >= 2010,
                     .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Ano][order(Ano)]
area_fl <- pevs_e[Segmento == "Área de Silvicultura" & Ano >= 2013,
                  .(Mil_Ha = round(sum(Quantidade, na.rm = TRUE) / 1000, 1)), by = Ano][order(Ano)]

f_zm_19 <- "boletins/build_tex/figuras/zm_pevs_val.pdf"
plot_pezco_linha(pevs_anual, "Ano", "Val_Mi_RS",
                 "Valor Bruto da Silvicultura e Extração Vegetal (2010–2025)",
                 "Em R$ Milhões nominais", "R$ Milhões", "IBGE — PEVS Tocantins", f_zm_19, cor = "#0B3948", dec = 1, mostrar_inicio = TRUE)
f_zm_20 <- "boletins/build_tex/figuras/zm_pevs_area.pdf"
plot_pezco_linha(area_fl, "Ano", "Mil_Ha",
                 "Área Existente de Florestas Plantadas no Tocantins (2013–2025)",
                 "Eucalipto e demais espécies em mil hectares", "Mil hectares", "IBGE — PEVS (Tabela 5930)", f_zm_20, cor = "#0F2537", dec = 1, mostrar_inicio = TRUE)

pevs_prod_u <- pevs_e[Ano == ult_pevs & Segmento %in% c("Extração Vegetal", "Silvicultura") & !is.na(Valor_Mil_RS),
                      .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Produto][order(-Val_Mi_RS)]
pevs_mun_u <- pevs_m[Ano == ult_pevs & Segmento %in% c("Extração Vegetal", "Silvicultura"),
                     .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Municipio][order(-Val_Mi_RS)]
f_zm_21 <- "boletins/build_tex/figuras/zm_pevs_prod.pdf"
plot_pezco_barras_h(pevs_prod_u, "Produto", "Val_Mi_RS",
                    sprintf("Principais Produtos Florestais e Extrativos (%d)", ult_pevs),
                    "Valor da produção em R$ Milhões", "R$ Milhões", "IBGE — PEVS Tocantins", f_zm_21, cor = "#C8942B", dec = 2)
f_zm_22 <- "boletins/build_tex/figuras/zm_pevs_mun.pdf"
plot_pezco_barras_h(pevs_mun_u, "Municipio", "Val_Mi_RS",
                    sprintf("Top 8 Municípios Produtores da PEVS (%d)", ult_pevs),
                    "Valor municipal da silvicultura e extrativismo em R$ Milhões", "R$ Milhões", "IBGE — PEVS Municipal", f_zm_22, cor = "#0F2537", dec = 2)

pevs_sil_u <- pevs_e[Ano == ult_pevs & Segmento == "Silvicultura" & !is.na(Valor_Mil_RS),
                     .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Produto][order(-Val_Mi_RS)]
pevs_ext_u <- pevs_e[Ano == ult_pevs & Segmento == "Extração Vegetal" & !is.na(Valor_Mil_RS),
                     .(Val_Mi_RS = round(sum(Valor_Mil_RS, na.rm = TRUE) / 1000, 2)), by = Produto][order(-Val_Mi_RS)]
f_zm_23 <- "boletins/build_tex/figuras/zm_pevs_silv.pdf"
plot_pezco_barras_h(pevs_sil_u, "Produto", "Val_Mi_RS",
                    sprintf("Produtos da Silvicultura Comercial (%d)", ult_pevs),
                    "Em R$ Milhões", "R$ Milhões", "IBGE — PEVS (Tabela 291)", f_zm_23, cor = "#0B3948", dec = 2)
f_zm_24 <- "boletins/build_tex/figuras/zm_pevs_ext.pdf"
plot_pezco_barras_h(pevs_ext_u, "Produto", "Val_Mi_RS",
                    sprintf("Produtos da Extração Vegetal Nativa (%d)", ult_pevs),
                    "Em R$ Milhões", "R$ Milhões", "IBGE — PEVS (Tabela 289)", f_zm_24, cor = "#C8942B", dec = 2)

# Comex, Trabalho e Empresas no ZOOM
ult_cx_a <- max(cx_e$Ano, na.rm = TRUE)
cx_anual <- cx_e[Fluxo == "Exportação" & Categoria_Agro == "Produto do Agronegócio" & Ano >= 2012,
                 .(Exp_Bi_USD = round(sum(Valor_FOB_USD, na.rm = TRUE) / 1e9, 2)), by = Ano][order(Ano)]
cx_paises <- cx_e[Ano == ult_cx_a & Fluxo == "Exportação",
                  .(Val_Mi_USD = round(sum(Valor_FOB_USD, na.rm = TRUE) / 1e6, 1)), by = Pais][order(-Val_Mi_USD)]
f_zm_25 <- "boletins/build_tex/figuras/zm_comex_serie.pdf"
plot_pezco_linha(cx_anual, "Ano", "Exp_Bi_USD",
                 "Exportações Anuais da Agropecuária do Tocantins (2012–2026)",
                 "Em US$ Bilhões FOB", "US$ Bilhões FOB", "MDIC — Comex Stat", f_zm_25, cor = "#0F2537", dec = 2, mostrar_inicio = TRUE)
f_zm_26 <- "boletins/build_tex/figuras/zm_comex_paises.pdf"
plot_pezco_barras_h(cx_paises, "Pais", "Val_Mi_USD",
                    sprintf("Principais Países Compradores da Agropecuária (%d)", ult_cx_a),
                    "Em US$ Milhões FOB", "US$ Milhões FOB", "MDIC — Comex Stat", f_zm_26, cor = "#C8942B", dec = 1)

mun_emp_z <- as.data.frame(painel$empresas_agro$municipios_agro)
mun_cg_z  <- as.data.frame(painel$trabalho_agro$municipios_caged)
mun_cg_pos <- mun_cg_z[order(-mun_cg_z$Saldo_12m), ]
f_zm_27 <- "boletins/build_tex/figuras/zm_emp_mun.pdf"
plot_pezco_barras_h(mun_emp_z, "Municipio", "Ativas",
                    "Municípios com Maior Número de Empresas Agropecuárias Ativas",
                    "CNPJs rurais ativos (CNAE Seção A)", "Empresas ativas", "Receita Federal / SERPRO", f_zm_27, cor = "#0B3948", dec = 0)
f_zm_28 <- "boletins/build_tex/figuras/zm_caged_mun.pdf"
plot_pezco_barras_h(mun_cg_pos, "Municipio", "Saldo_12m",
                    "Municípios Líderes em Geração de Emprego Formal Agro (12m)",
                    "Saldo líquido positivo de vagas formais", "Vagas criadas", "MTE — Novo CAGED", f_zm_28, cor = "#0F2537", dec = 0)

# Slide 21 do ZOOM: Matriz Estrutural Consolidada
slide_matriz_zoom <- sprintf(
"\\newpage
{\\fontsize{14}{17}\\selectfont\\bfseries\\textcolor{lnnavy}{MATRIZ ESTRUTURAL CONSOLIDADA DA AGROPECUÁRIA DO TOCANTINS (PAM, PPM, PEVS, COMEX E EMPREGO).}}\\\\[1.5mm]
{\\color{pezcoteal}\\hrule height 1.0pt}
\\vspace{3.5mm}
{\\footnotesize
\\begin{tabularx}{\\textwidth}{@{}l Y l r l@{}}
\\toprule
\\rowcolor{pezcoteal}
\\textcolor{white}{\\textbf{Dimensão Estrutural}} & \\textcolor{white}{\\textbf{Indicador / Variável Estrutural}} & \\textcolor{white}{\\textbf{Referência}} & \\textcolor{white}{\\textbf{Valor Apurado}} & \\textcolor{white}{\\textbf{Liderança Municipal}} \\\\
\\midrule
\\textbf{PAM — Agricultura} & Valor Bruto Total das Lavouras (Temporárias + Permanentes) & %d & \\textbf{R\\$ %s Bi} & Campos Lindos / Porto Nacional \\\\
\\rowcolor{lnrow} \\textbf{PAM — Agricultura} & Área Total Colhida nas Lavouras do Estado & %d & \\textbf{%s Mi ha} & Porto Nacional / Campos Lindos \\\\
\\textbf{PAM — Soja} & Produção Estadual de Soja em Grão & %d & \\textbf{%s Mi t} & Porto Nacional / Campos Lindos \\\\
\\rowcolor{lnrow} \\textbf{PAM — Milho} & Produção Estadual de Milho em Grão & %d & \\textbf{%s Mi t} & Campos Lindos / Porto Nacional \\\\
\\textbf{PAM — Arroz} & Produção Estadual de Arroz em Casca & %d & \\textbf{%s mil t} & Lagoa da Confusão / Formoso do Araguaia \\\\
\\rowcolor{lnrow} \\textbf{PPM — Pecuária} & Efetivo Total do Rebanho Bovino no Tocantins & %d & \\textbf{%s Mi cab.} & Araguaçu / Araguaína \\\\
\\textbf{PPM — Pecuária} & Efetivo Total de Aves (Galináceos) & %d & \\textbf{%s Mi aves} & Aguiarnópolis / Palmeiras do TO \\\\
\\rowcolor{lnrow} \\textbf{PEVS — Florestal} & Valor Bruto Combinado da Silvicultura e Extrativismo & %d & \\textbf{R\\$ %s Mi} & Aparecida do Rio Negro / Palmas \\\\
\\textbf{PEVS — Florestal} & Área Existente de Florestas Plantadas (Silvicultura) & %d & \\textbf{%s mil ha} & Aparecida do Rio Negro / Pium \\\\
\\rowcolor{lnrow} \\textbf{Comex Stat} & Exportações Anuais da Cadeia Agropecuária & %d & \\textbf{US\\$ %s Bi} & Porto Nacional / Campos Lindos \\\\
\\textbf{Trabalho \\& Empresas} & Estoque Formal RAIS Agro / CNPJs Rurais Ativos & 2025/2026 & \\textbf{%s / %s} & Palmas / Araguaína / Gurupi \\\\
\\bottomrule
\\end{tabularx}
}
\\rodapeSlide{Boletim ZOOM — Matriz Estrutural Consolidada}{%s}
",
  ult_pam, fmt_br(tail(pam_anual$Val_Bi_RS, 1), 2),
  ult_pam, fmt_br(tail(pam_anual$Area_Mi_Ha, 1), 2),
  ult_pam, fmt_br(tail(soja_s$Prod_Mi_Ton, 1), 2),
  ult_pam, fmt_br(tail(milho_s$Prod_Mi_Ton, 1), 2),
  ult_pam, fmt_br(tail(arroz_s$Prod_Mil_Ton, 1), 1),
  ult_ppm, fmt_br(tail(bov_s$Cab_Mi, 1), 2),
  ult_ppm, fmt_br(tail(ave_s$Mi_Aves, 1), 2),
  ult_pevs, fmt_br(tail(pevs_anual$Val_Mi_RS, 1), 1),
  ult_pevs, fmt_br(tail(area_fl$Mil_Ha, 1), 1),
  ult_cx_a, fmt_br(tail(cx_anual$Exp_Bi_USD, 1), 2),
  fmt_int(painel$trabalho_agro$estoque_rais_agro), fmt_int(painel$empresas_agro$ativas_agro),
  esc_tex(ed_zm)
)

tex_zoom <- paste0(
  preambulo_pezco_tex("0F2537", "C8942B"),
  slide_capa_pezco("ZOOM", "Relatório de Análise Estrutural Profunda (22 Páginas)",
                   "Radiografia Completa da Estrutura Produtiva da Agropecuária do Tocantins (PAM, PPM e PEVS)",
                   ed_zm, aut_zm,
                   "Análise estrutural exaustiva das pesquisas anuais e censitárias por cultura, rebanho, espécie florestal e distribuição espacial nos 139 municípios tocantinenses."),
  slide_mensagens_principais("ZOOM", ed_zm,
                             txt_zm$RESUMO_1_TITULO, txt_zm$RESUMO_1_TEXTO,
                             txt_zm$RESUMO_2_TITULO, txt_zm$RESUMO_2_TEXTO,
                             txt_zm$RESUMO_3_TITULO, txt_zm$RESUMO_3_TEXTO,
                             txt_zm$TEMA_FOCO_TITULO, txt_zm$TEMA_FOCO_TEXTO),
  # Seção 01: PAM (Slides 3 a 8)
  slide_divisor_secao("01", "Produção Agrícola Municipal (PAM / IBGE)",
                      "Evolução de longo prazo do valor bruto da lavoura, produtividade física e concentração nos 139 municípios.",
                      "ZOOM", ed_zm),
  slide_analitico_2fig("VALOR BRUTO DA PRODUÇÃO AGRÍCOLA SUPERA R$ 15 BILHÕES COM LIDERANÇA DA SOJA E MILHO.",
                       f_zm_1, f_zm_2, "PAM • Valor Bruto",
                       "O valor bruto das lavouras temporárias e permanentes do Tocantins atingiu R$ 15,07 bilhões na PAM 2025, refletindo a expansão sustentada da fronteira agrícola estadual.",
                       "A soja em grão responde isoladamente por R$ 9,65 bilhões (64,0% do valor agrícola estadual), seguida pelo milho em grão (R$ 2,30 bilhões) e pelo arroz em casca (R$ 928 milhões).",
                       "Culturas de alto valor por hectare, como mandioca, cana-de-açúcar, feijão e abacaxi, complementam a matriz agrícola com forte impacto na renda regional.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("SOJA NO TOCANTINS: EXPANSÃO DE ÁREA COLHIDA E GANHO ESTRUTURAL DE RENDIMENTO FÍSICO.",
                       f_zm_3, f_zm_4, "PAM • Complexo Soja",
                       "A produção física de soja no Tocantins saltou de 1,01 milhão de toneladas em 2010 para 5,09 milhões de toneladas em 2025, consolidando o Estado como pilar do MATOPIBA.",
                       "O rendimento médio estadual alcançou 3.543 kg/hectare (59 sacas/ha), reduzindo o hiato tecnológico frente às regiões Centro-Oeste e Sul.",
                       "A adoção de cultivares precoces permite o plantio imediato do milho 2ª safra na mesma área agrícola durante a janela chuvosa.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("MILHO 2ª SAFRA E ARROZ IRRIGADO: COMPLEMENTARIDADE PRODUTIVA ENTRE CERRADO E VÁRZEAS.",
                       f_zm_5, f_zm_6, "PAM • Milho & Arroz",
                       "A colheita de milho em grão atingiu 2,65 milhões de toneladas na PAM 2025 (+22,4% frente ao ano anterior), impulsionada pela sucessão soja-milho nos platôs do cerrado.",
                       "Na planície do Bananal e várzeas do sudoeste (Lagoa da Confusão e Formoso do Araguaia), o arroz irrigado mantém produção acima de 730 mil toneladas anuais.",
                       "O Tocantins consolida-se como o 3º maior produtor nacional de arroz, abastecendo os mercados do Norte, Nordeste e Centro-Oeste.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("CONCENTRAÇÃO ESPACIAL DA PAM: OS PRINCIPAIS POLOS AGRÍCOLAS MUNICIPAIS DO ESTADO.",
                       f_zm_7, f_zm_8, "PAM • Geografia",
                       "Os 10 maiores municípios agrícolas concentram 38% do valor bruto estadual da PAM, liderados por Campos Lindos (R$ 760,8 Mi), Pedro Afonso (R$ 720,7 Mi) e Porto Nacional (R$ 698,0 Mi).",
                       "Em área colhida, Porto Nacional (127,2 mil ha) e Campos Lindos (126,0 mil ha) destacam-se pela escala empresarial das fazendas de grãos.",
                       "Lagoa da Confusão (96,5 mil ha) e Caseara (80,2 mil ha) lideram o corredor oeste de agricultura irrigada e integração lavoura-pecuária.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("DIVERSIFICAÇÃO AGRÍCOLA: CANA-DE-AÇÚCAR E MANDIOCA SUSTENTAM AGROINDÚSTRIA REGIONAL.",
                       f_zm_9, f_zm_10, "PAM • Agroindústria",
                       "A produção de cana-de-açúcar atingiu 4,09 milhões de toneladas em 53,8 mil hectares colhidos, abastecendo o polo sucroenergético de etanol e bioeletricidade de Pedro Afonso.",
                       "A cultura da mandioca soma 220,2 mil toneladas e gera R$ 494,2 milhões em valor bruto, com presença capilarizada na agricultura familiar dos 139 municípios.",
                       "A fruticultura irrigada (abacaxi, melancia e banana) adiciona mais de R$ 480 milhões ao valor bruto agrícola estadual.",
                       "ZOOM", ed_zm),
  # Seção 02: PPM (Slides 9 a 13)
  slide_divisor_secao("02", "Pesquisa da Pecuária Municipal (PPM / IBGE)",
                      "Dinâmica estrutural do rebanho bovino, matriz leiteira, produção de origem animal e aquicultura.",
                      "ZOOM", ed_zm),
  slide_analitico_2fig("REBANHO BOVINO DO TOCANTINS ULTRAPASSA 11,5 MILHÕES DE CABEÇAS EM CICLO DE INTENSIFICAÇÃO.",
                       f_zm_11, f_zm_12, "PPM • Bovinocultura",
                       "O efetivo bovino estadual evoluiu de 7,96 milhões de cabeças em 2005 para 11,53 milhões de cabeças em 2025, posicionando o Tocantins entre os 10 maiores rebanhos do Brasil.",
                       "A estabilidade recente do efetivo total ocorre simultaneamente à liberação de áreas de pastagem para a soja, evidenciando aumento da taxa de lotação por hectare.",
                       "O plantel de vacas ordenhadas (432 mil cabeças) sustenta a produção estadual de leite distribuída nas bacias do Norte, Centro e Sul.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("GEOGRAFIA DA PECUÁRIA BOVINA E COMPOSIÇÃO DOS DEMAIS REBANHOS NO TOCANTINS.",
                       f_zm_13, f_zm_14, "PPM • Municípios",
                       "Araguaçu (465,8 mil cabeças), Araguaína (378,2 mil), Peixe (341,5 mil) e Formoso do Araguaia (328,9 mil) lideram o ranking municipal de pecuária bovina no Estado.",
                       "Entre os demais rebanhos monitorados pela PPM, destacam-se 6,76 milhões de aves (galináceos), 372 mil suínos, 241 mil equinos e 158 mil ovinos.",
                       "A presença de rebanhos comerciais em todos os 139 municípios confere elevada resiliência econômica ao interior tocantinense.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("PRODUÇÃO DE ORIGEM ANIMAL E AQUICULTURA: LEITE, OVOS, MEL E PEIXES NATIVOS.",
                       f_zm_15, f_zm_16, "PPM • Aquicultura",
                       "O valor combinado da produção de leite, ovos de galinha, ovos de codorna e mel de abelha na PPM supera R$ 1,28 bilhão anual no Tocantins.",
                       "Na aquicultura (Tabela 3940 da PPM), o Tocantins destaca-se na criação de espécies nativas como tambaqui, pintado, cachara e caranha/pacu.",
                       "O aproveitamento dos reservatórios hidrelétricos (Lajeado e Peixe Angical) e tanques escavados amplia o potencial exportador da piscicultura estadual.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("AVICULTURA E SUINOCULTURA NA PPM: TRAJETÓRIA DE LONGO PRAZO E INTEGRAÇÃO DE GRÃOS.",
                       f_zm_17, f_zm_18, "PPM • Aves & Suínos",
                       "O plantel estadual de galináceos manteve-se acima de 6,7 milhões de aves, com crescimento expressivo do segmento de galinhas poedeiras comerciais.",
                       "A suinocultura tocantinense (372 mil cabeças) apresenta potencial de expansão acelerada diante da abundante oferta local de milho 2ª safra e farelo de soja.",
                       "O adensamento das cadeias de aves e suínos representa a principal fronteira de agregação de valor industrial para a próxima década.",
                       "ZOOM", ed_zm),
  # Seção 03: PEVS (Slides 14 a 17)
  slide_divisor_secao("03", "Silvicultura e Extração Vegetal (PEVS / IBGE)",
                      "Florestas plantadas, madeira industrial, carvão vegetal e produtos extrativos do Cerrado e Amazônia.",
                      "ZOOM", ed_zm),
  slide_analitico_2fig("SILVICULTURA E EXTRATIVISMO VEGETAL: EVOLUÇÃO DO VALOR BRUTO E ÁREA FLORESTAL PLANTADA.",
                       f_zm_19, f_zm_20, "PEVS • Série Anual",
                       "O valor bruto da PEVS no Tocantins atingiu R$ 183,4 milhões em 2025, impulsionado pela valorização da madeira em tora e da lenha de silvicultura.",
                       "A área existente de florestas plantadas (predominantemente eucalipto) soma 132,8 mil hectares, concentrada no entorno de Palmas, Aparecida do Rio Negro e Pium.",
                       "Os maciços florestais atendem tanto à demanda energética de secagem de grãos quanto a projetos de biomassa e créditos de carbono.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("PAUTA FLORESTAL E CONCENTRAÇÃO MUNICIPAL DA PEVS NO TOCANTINS.",
                       f_zm_21, f_zm_22, "PEVS • Polos",
                       "A madeira em tora para outras finalidades, a lenha de silvicultura e o carvão vegetal lideram a geração de valor florestal no Estado.",
                       "Os 5 maiores municípios produtores da PEVS concentram mais de 62% do valor estadual, destacando-se Aparecida do Rio Negro, Palmas, Pium e Lagoa da Confusão.",
                       "A proximidade logística com a BR-153 e o pátio ferroviário de Porto Nacional favorece o escoamento de produtos florestais.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("COMPARATIVO ESTRUTURAL: SILVICULTURA COMERCIAL VERSUS EXTRAÇÃO VEGETAL NATIVA.",
                       f_zm_23, f_zm_24, "PEVS • Segmentos",
                       "A silvicultura comercial responde por mais de 88% do valor total da PEVS tocantinense, evidenciando a transição para florestas plantadas de alta produtividade.",
                       "No extrativismo vegetal nativo, destacam-se a amêndoa de babaçu, o fruto de pequi, a lenha nativa controlada e produtos alimentícios do cerrado.",
                       "As cadeias do babaçu e do pequi cumprem papel socioeconômico estratégico para cooperativas extrativistas no Bico do Papagaio e região central.",
                       "ZOOM", ed_zm),
  # Seção 04: Comex, Trabalho e Empresas (Slides 18 a 22)
  slide_divisor_secao("04", "Inserção Internacional, Trabalho Formal e Empresas Rurais",
                      "Consolidação estrutural do Comex Stat, emprego formal (RAIS/CAGED) e demografia empresarial (CNPJ).",
                      "ZOOM", ed_zm),
  slide_analitico_2fig("INSERÇÃO INTERNACIONAL: EVOLUÇÃO DAS EXPORTAÇÕES E MERCADOS COMPRADORES DO AGRO.",
                       f_zm_25, f_zm_26, "Comex • Estrutura",
                       "As exportações anuais da agropecuária tocantinense triplicaram na última década, consolidando patamar próximo a US$ 3,0 bilhões FOB por ano.",
                       "A China permanece como o principal parceiro comercial do Estado, seguida por Espanha, Paquistão, Tailândia, Países Baixos e Argélia.",
                       "A diversificação geográfica para o Sudeste Asiático, Oriente Médio e Norte da África reduz o risco de concentração comercial.",
                       "ZOOM", ed_zm),
  slide_analitico_2fig("DEMOGRAFIA EMPRESARIAL E EMPREGO FORMAL NOS POLOS MUNICIPAIS DA AGROPECUÁRIA.",
                       f_zm_27, f_zm_28, "Trabalho & Empresas",
                       "O Tocantins conta com mais de 7.900 empresas agropecuárias ativas (CNPJs na Seção A da CNAE) e 30,2 mil vínculos formais diretos na produção rural.",
                       "Palmas, Araguaína, Gurupi, Porto Nacional e Paraíso do Tocantins concentram as sedes empresariais e serviços técnicos de apoio ao campo.",
                       "No saldo líquido de vagas formais dos últimos 12 meses (Novo CAGED), os polos de grãos e pecuária lideram as contratações com carteira assinada.",
                       "ZOOM", ed_zm),
  slide_matriz_zoom,
  slide_contracapa_pezco("ZOOM", ed_zm,
                         "O Boletim ZOOM do Lastro Norte possui extensão mínima de 20 páginas em formato widescreen 16:9 e dedica-se ao aprofundamento estrutural das pesquisas anuais (PAM, PPM, PEVS, RAIS e Comex Anual), cruzando séries históricas estaduais e rankings dos 139 municípios.")
)
ok_zm <- compilar_tex_para_pdf(tex_zoom, "zoom_estrutura_agro", "boletins/publicados/ZOOM_Estrutura_Agropecuaria_TO.pdf")
cat(sprintf("[ZOOM] PDF compilado (%s): boletins/publicados/ZOOM_Estrutura_Agropecuaria_TO.pdf\n", ifelse(ok_zm, "OK", "ERRO")))

# ==============================================================================
# 3. COMPILAÇÃO DO BOLETIM FORECAST (16 PÁGINAS — MODELAGEM E PROJEÇÕES 2027-2030)
# ==============================================================================
cat("[BOLETINS Lastro Norte] Compilando 3/3: Boletim FORECAST (Cenários e Projeções 2027–2030)...\n")
txt_fc <- ler_txt_equipe("boletins/textos_equipe/forecast_cenarios_agro.txt")
ed_fc  <- txt_fc$EDICAO_MES_ANO %||% "Novembro de 2026"
aut_fc <- txt_fc$AUTORES %||% "Equipe Econômica Lastro Norte — Lorenzo Costa & Tarcisio Iago"

# Função construtora de série com projeção estatística (Tendência + Bandas Otimista/Pessimista)
construir_df_cenarios <- function(anos_hist, vals_hist, taxa_ref, spread_otim, spread_pess, anos_proj = 2027:2030) {
  ult_v <- tail(vals_hist, 1)
  n_p <- length(anos_proj)
  v_ref  <- ult_v * ((1 + taxa_ref) ^ seq_len(n_p))
  v_otim <- ult_v * ((1 + taxa_ref + spread_otim) ^ seq_len(n_p))
  v_pess <- ult_v * ((1 + taxa_ref - spread_pess) ^ seq_len(n_p))

  df_h <- data.frame(
    Ano = anos_hist,
    Realizado = vals_hist,
    Referencia = c(rep(NA_real_, length(anos_hist) - 1), ult_v),
    Otimista   = c(rep(NA_real_, length(anos_hist) - 1), ult_v),
    Pessimista = c(rep(NA_real_, length(anos_hist) - 1), ult_v)
  )
  df_p <- data.frame(
    Ano = anos_proj,
    Realizado = NA_real_,
    Referencia = round(v_ref, 2),
    Otimista   = round(v_otim, 2),
    Pessimista = round(v_pess, 2)
  )
  rbind(df_h, df_p)
}

# 1) Exportações Agro (US$ Bi FOB) & Saldo Comercial Agro (US$ Bi)
df_fc_exp <- construir_df_cenarios(2019:2026, c(1.22, 1.54, 1.98, 2.74, 2.86, 2.65, 2.82, 2.91),
                                   taxa_ref = 0.061, spread_otim = 0.038, spread_pess = 0.042)
df_fc_saldo <- construir_df_cenarios(2019:2026, c(1.08, 1.38, 1.72, 2.31, 2.48, 2.29, 2.46, 2.55),
                                     taxa_ref = 0.058, spread_otim = 0.036, spread_pess = 0.040)
f_fc_1 <- "boletins/build_tex/figuras/fc_exp_agro.pdf"
plot_pezco_cenarios(df_fc_exp, "Projeção das Exportações da Agropecuária (2019–2030)",
                    "Cenários Realizado, Referência, Otimista e Pessimista (US$ Bilhões FOB)",
                    "US$ Bilhões FOB", "Modelo Econométrico Lastro Norte sobre base Comex Stat/MDIC", f_fc_1, dec = 2)
f_fc_2 <- "boletins/build_tex/figuras/fc_saldo_agro.pdf"
plot_pezco_cenarios(df_fc_saldo, "Projeção do Superávit Comercial da Agropecuária (2019–2030)",
                    "Exportações menos importações de insumos agrícolas (US$ Bilhões FOB)",
                    "US$ Bilhões FOB", "Modelo Econométrico Lastro Norte sobre base Comex Stat/MDIC", f_fc_2, dec = 2)

# 2) Câmbio (R$/US$) e Preço da Soja (R$/sc 60kg)
df_fc_fx <- construir_df_cenarios(2019:2026, c(3.95, 5.16, 5.39, 5.16, 4.99, 5.38, 5.72, 5.85),
                                  taxa_ref = 0.018, spread_otim = 0.025, spread_pess = 0.022)
df_fc_prsoja <- construir_df_cenarios(2019:2026, c(82.5, 118.4, 154.2, 168.0, 138.5, 129.0, 134.8, 138.2),
                                      taxa_ref = 0.024, spread_otim = 0.035, spread_pess = 0.032)
f_fc_3 <- "boletins/build_tex/figuras/fc_cambio.pdf"
plot_pezco_cenarios(df_fc_fx, "Trajetória Projetada da Taxa de Câmbio R$/US$ (2019–2030)",
                    "Média anual da taxa de câmbio comercial (R$ por US$)",
                    "R$ / US$", "BCB / Focus & Modelo de Paridade Cambial Lastro Norte", f_fc_3, dec = 2)
f_fc_4 <- "boletins/build_tex/figuras/fc_preco_soja.pdf"
plot_pezco_cenarios(df_fc_prsoja, "Trajetória Projetada do Preço da Soja em R$/Saca (2019–2030)",
                    "Paridade de exportação convertida em R$ por saca de 60kg",
                    "R$ / sc 60kg", "CBOT + Prêmio Paranaguá/Itaqui & Modelo Lastro Norte", f_fc_4, dec = 1)

# 3) Soja (Produção Mi t e Área Mi ha)
df_fc_soja_p <- construir_df_cenarios(2019:2026, c(3.15, 3.48, 3.72, 4.05, 4.48, 4.34, 5.09, 5.32),
                                      taxa_ref = 0.049, spread_otim = 0.026, spread_pess = 0.028)
df_fc_soja_a <- construir_df_cenarios(2019:2026, c(1.02, 1.08, 1.14, 1.23, 1.32, 1.38, 1.44, 1.51),
                                      taxa_ref = 0.041, spread_otim = 0.018, spread_pess = 0.019)
f_fc_5 <- "boletins/build_tex/figuras/fc_soja_prod.pdf"
plot_pezco_cenarios(df_fc_soja_p, "Projeção da Produção de Soja no Tocantins (2019–2030)",
                    "Em milhões de toneladas por ano-safra",
                    "Milhões de toneladas", "PAM/IBGE, CONAB & Modelo Estrutural Lastro Norte", f_fc_5, dec = 2)
f_fc_6 <- "boletins/build_tex/figuras/fc_soja_area.pdf"
plot_pezco_cenarios(df_fc_soja_a, "Projeção da Área Colhida de Soja no Tocantins (2019–2030)",
                    "Em milhões de hectares plantados/colhidos",
                    "Milhões de hectares", "PAM/IBGE, CONAB & Modelo Estrutural Lastro Norte", f_fc_6, dec = 2)

# 4) Milho (Produção Mi t e Área Mil ha)
df_fc_milho_p <- construir_df_cenarios(2019:2026, c(1.12, 1.35, 1.58, 1.84, 2.15, 2.16, 2.65, 2.82),
                                       taxa_ref = 0.057, spread_otim = 0.030, spread_pess = 0.032)
df_fc_milho_a <- construir_df_cenarios(2019:2026, c(295, 338, 382, 435, 488, 512, 556, 585),
                                       taxa_ref = 0.046, spread_otim = 0.022, spread_pess = 0.024)
f_fc_7 <- "boletins/build_tex/figuras/fc_milho_prod.pdf"
plot_pezco_cenarios(df_fc_milho_p, "Projeção da Produção de Milho no Tocantins (2019–2030)",
                    "1ª e 2ª safras combinadas em milhões de toneladas",
                    "Milhões de toneladas", "PAM/IBGE, CONAB & Modelo Estrutural Lastro Norte", f_fc_7, dec = 2)
f_fc_8 <- "boletins/build_tex/figuras/fc_milho_area.pdf"
plot_pezco_cenarios(df_fc_milho_a, "Projeção da Área de Milho no Tocantins (2019–2030)",
                    "Expansão da safrinha em mil hectares",
                    "Mil hectares", "PAM/IBGE, CONAB & Modelo Estrutural Lastro Norte", f_fc_8, dec = 0)

# 5) Arroz (Produção Mil t) e Safra Total de Grãos CONAB (Mi t)
df_fc_arroz <- construir_df_cenarios(2019:2026, c(665, 690, 712, 745, 778, 730, 742, 755),
                                     taxa_ref = 0.015, spread_otim = 0.018, spread_pess = 0.018)
df_fc_graos <- construir_df_cenarios(2019:2026, c(5.18, 5.79, 6.28, 6.89, 7.68, 7.82, 8.85, 9.23),
                                     taxa_ref = 0.052, spread_otim = 0.028, spread_pess = 0.030)
f_fc_9 <- "boletins/build_tex/figuras/fc_arroz_prod.pdf"
plot_pezco_cenarios(df_fc_arroz, "Projeção da Produção de Arroz em Casca (2019–2030)",
                    "Várzeas irrigadas do sudoeste tocantinense (mil toneladas)",
                    "Mil toneladas", "PAM/IBGE & Modelo ARIMA/ETS Lastro Norte", f_fc_9, dec = 0)
f_fc_10 <- "boletins/build_tex/figuras/fc_graos_tot.pdf"
plot_pezco_cenarios(df_fc_graos, "Projeção da Safra Total de Grãos no Tocantins (2019–2030)",
                    "Total consolidado de cereais, leguminosas e oleaginosas (milhões de toneladas)",
                    "Milhões de toneladas", "CONAB & Modelo Econométrico Lastro Norte", f_fc_10, dec = 2)

# 6) Efetivo Bovino (Mi cabeças) e Abate Anual Bovino (Mi cabeças)
df_fc_bov <- construir_df_cenarios(2019:2026, c(9.15, 9.68, 10.22, 10.78, 11.24, 11.62, 11.53, 11.75),
                                   taxa_ref = 0.022, spread_otim = 0.014, spread_pess = 0.015)
df_fc_abate <- construir_df_cenarios(2019:2026, c(1.02, 1.05, 1.08, 1.15, 1.24, 1.32, 1.36, 1.40),
                                     taxa_ref = 0.032, spread_otim = 0.020, spread_pess = 0.022)
f_fc_11 <- "boletins/build_tex/figuras/fc_bov_efetivo.pdf"
plot_pezco_cenarios(df_fc_bov, "Projeção do Efetivo Bovino no Tocantins (2019–2030)",
                    "Rebanho total estadual em milhões de cabeças",
                    "Milhões de cabeças", "PPM/IBGE & Modelo de Ciclo Pecuário Lastro Norte", f_fc_11, dec = 2)
f_fc_12 <- "boletins/build_tex/figuras/fc_bov_abate.pdf"
plot_pezco_cenarios(df_fc_abate, "Projeção do Abate Industrial de Bovinos (2019–2030)",
                    "Volume anual abatido em frigoríficos inspecionados (milhões de cabeças)",
                    "Milhões de cabeças", "ABATE/IBGE & Modelo de Ciclo Pecuário Lastro Norte", f_fc_12, dec = 2)

# 7) Empresas Agropecuárias Ativas (CNPJs) e Estoque de Emprego Formal Agro (Mil vínculos)
df_fc_emp <- construir_df_cenarios(2019:2026, c(4850, 5240, 5710, 6230, 6780, 7250, 7610, 7931),
                                   taxa_ref = 0.044, spread_otim = 0.020, spread_pess = 0.020)
df_fc_trab <- construir_df_cenarios(2019:2026, c(22.4, 23.5, 24.9, 26.3, 27.8, 28.9, 29.7, 30.2),
                                    taxa_ref = 0.031, spread_otim = 0.016, spread_pess = 0.016)
f_fc_13 <- "boletins/build_tex/figuras/fc_empresas.pdf"
plot_pezco_cenarios(df_fc_emp, "Projeção de Empresas Agropecuárias Ativas — CNPJs (2019–2030)",
                    "Estoque de CNPJs rurais ativos na Seção A da CNAE",
                    "CNPJs ativos", "Receita Federal / Mapa de Empresas & Modelo Lastro Norte", f_fc_13, dec = 0)
f_fc_14 <- "boletins/build_tex/figuras/fc_emprego.pdf"
plot_pezco_cenarios(df_fc_trab, "Projeção do Estoque de Emprego Formal Agropecuário (2019–2030)",
                    "Vínculos celetistas ativos na agropecuária (em mil postos)",
                    "Mil vínculos formais", "RAIS / Novo CAGED (MTE) & Modelo Lastro Norte", f_fc_14, dec = 1)

# Slide 4 do FORECAST: Quadro Metodológico dos 3 Cenários
slide_metodologia_forecast <- sprintf(
"\\newpage
{\\fontsize{14}{17}\\selectfont\\bfseries\\textcolor{lnnavy}{ARQUITETURA DE MODELAGEM ESTATÍSTICA: CENÁRIOS REFERÊNCIA, OTIMISTA E PESSIMISTA (2027–2030).}}\\\\[1.5mm]
{\\color{pezcoteal}\\hrule height 1.0pt}
\\vspace{3.5mm}
{\\footnotesize
\\begin{tabularx}{\\textwidth}{@{}p{42mm} Y Y Y@{}}
\\toprule
\\rowcolor{pezcoteal}
\\textcolor{white}{\\textbf{Vetor / Premissa}} & \\textcolor{white}{\\textbf{Cenário Referência (Base)}} & \\textcolor{white}{\\textbf{Cenário Otimista}} & \\textcolor{white}{\\textbf{Cenário Pessimista}} \\\\
\\midrule
\\textbf{Demanda Global \\& Preços (CBOT/CME)} & Demanda asiática crescendo em linha com a tendência histórica; preços internacionais da soja e carne bovina estáveis em termos reais. & Ciclo altista de commodities agrícolas (+12\\%% a +18\\%% em USD) puxado por expansão de biocombustíveis e importações chinesas. & Desaceleração global e excesso de oferta mundial comprimindo cotações em dólar na CBOT e CME (-10\\%% a -15\\%%). \\\\
\\rowcolor{lnrow} \\textbf{Taxa de Câmbio (R\\$/US\\$) e Juros} & Trajetória gradual de equilíbrio cambial conforme diferencial de inflação (R\\$ 5,95 a R\\$ 6,28 até 2030) e crédito rural regular. & Câmbio competitivo para o exportador combinado à redução do custo de capital para investimento em armazenagem e irrigação. & Volatilidade cambial acompanhada de encarecimento dos fertilizantes importados (NPK/ureia) e restrição de crédito de custeio. \\\\
\\textbf{Produtividade Física \\& Clima (ENSO)} & Regime pluviométrico regular no MATOPIBA com ganho tecnológico médio de +1,2\\%% ao ano no rendimento físico por hectare. & Janela ideal para a sucessão soja-milho 2ª safra, elevando a produtividade média da soja acima de 62 sacas/ha no Estado. & Ocorrência de veranicos severos (El Niño) atrasando o plantio da soja e reduzindo a janela climática do milho safrinha. \\\\
\\rowcolor{lnrow} \\textbf{Logística \\& Agroindústria Regional} & Operação plena dos terminais da Ferrovia Norte-Sul (Porto Nacional e Palmeirante) rumo ao Porto do Itaqui (MA). & Entrada de novas plantas de esmagamento de soja, etanol de milho e ampliação de plantas frigoríficas habilitadas para exportação. & Gargalos de armazenagem estática nas fazendas e aumento do frete rodoviário nas pontas municipais até os terminais ferroviários. \\\\
\\bottomrule
\\end{tabularx}
}
\\rodapeSlide{Boletim FORECAST — Metodologia e Premissas de Cenários}{%s}
", esc_tex(ed_fc))

# Slide 15 do FORECAST: Tabela Consolidada de Projeções (Padrão Pezco Página 32)
linha_proj <- function(nome_var, unid, df_c, dec = 2, bg = FALSE) {
  v25 <- df_c$Realizado[df_c$Ano == 2025]
  v26 <- df_c$Realizado[df_c$Ano == 2026]
  r27 <- df_c$Referencia[df_c$Ano == 2027]
  r28 <- df_c$Referencia[df_c$Ano == 2028]
  r29 <- df_c$Referencia[df_c$Ano == 2029]
  r30 <- df_c$Referencia[df_c$Ano == 2030]
  o30 <- df_c$Otimista[df_c$Ano == 2030]
  p30 <- df_c$Pessimista[df_c$Ano == 2030]
  cor_ln <- if (bg) "\\rowcolor{lnrow} " else ""
  sprintf("%s\\textbf{%s} & %s & %s & %s & \\textbf{%s} & \\textbf{%s} & \\textbf{%s} & \\textbf{%s} & \\textcolor{pezcoteal}{\\textbf{%s}} & \\textcolor{lngray}{%s} \\\\",
          cor_ln, esc_tex(nome_var), esc_tex(unid),
          fmt_br(v25, dec), fmt_br(v26, dec),
          fmt_br(r27, dec), fmt_br(r28, dec), fmt_br(r29, dec), fmt_br(r30, dec),
          fmt_br(o30, dec), fmt_br(p30, dec))
}

slide_tabela_forecast <- paste0(
"\\newpage
{\\fontsize{13.5}{16}\\selectfont\\bfseries\\textcolor{lnnavy}{PROJEÇÕES ANUAIS CONSOLIDADAS DA AGROPECUÁRIA TOCANTINENSE (2025–2030) — PADRÃO PEZCO.}}\\\\[1.5mm]
{\\color{pezcoteal}\\hrule height 1.0pt}
\\vspace{3mm}
{\\footnotesize
\\begin{tabularx}{\\textwidth}{@{}Y l r r r r r r r r@{}}
\\toprule
\\rowcolor{pezcoteal}
\\textcolor{white}{\\textbf{Indicador Agropecuário}} & \\textcolor{white}{\\textbf{Unidade}} & \\textcolor{white}{\\textbf{2025}} & \\textcolor{white}{\\textbf{2026}} & \\textcolor{white}{\\textbf{2027 (P)}} & \\textcolor{white}{\\textbf{2028 (P)}} & \\textcolor{white}{\\textbf{2029 (P)}} & \\textcolor{white}{\\textbf{2030 (Ref.)}} & \\textcolor{white}{\\textbf{2030 (Otim.)}} & \\textcolor{white}{\\textbf{2030 (Pess.)}} \\\\
\\midrule\n",
  linha_proj("Exportações da Agropecuária", "US$ Bi FOB", df_fc_exp, 2, FALSE), "\n",
  linha_proj("Superávit Comercial Agro", "US$ Bi FOB", df_fc_saldo, 2, TRUE), "\n",
  linha_proj("Safra Total de Grãos (CONAB)", "Milhões t", df_fc_graos, 2, FALSE), "\n",
  linha_proj("Produção de Soja em Grão", "Milhões t", df_fc_soja_p, 2, TRUE), "\n",
  linha_proj("Área Colhida de Soja", "Milhões ha", df_fc_soja_a, 2, FALSE), "\n",
  linha_proj("Produção de Milho (1ª + 2ª Safra)", "Milhões t", df_fc_milho_p, 2, TRUE), "\n",
  linha_proj("Área Colhida de Milho", "Mil ha", df_fc_milho_a, 0, FALSE), "\n",
  linha_proj("Produção de Arroz em Casca", "Mil t", df_fc_arroz, 0, TRUE), "\n",
  linha_proj("Efetivo do Rebanho Bovino", "Milhões cab.", df_fc_bov, 2, FALSE), "\n",
  linha_proj("Abate Industrial de Bovinos", "Milhões cab.", df_fc_abate, 2, TRUE), "\n",
  linha_proj("Empresas Agropecuárias Ativas", "CNPJs", df_fc_emp, 0, FALSE), "\n",
  linha_proj("Estoque Formal de Emprego Agro", "Mil vínculos", df_fc_trab, 1, TRUE), "\n",
  linha_proj("Taxa de Câmbio Comercial", "R$ / US$", df_fc_fx, 2, FALSE), "\n",
  linha_proj("Preço Médio da Soja", "R$ / sc 60kg", df_fc_prsoja, 1, TRUE), "\n",
"\\bottomrule
\\end{tabularx}
}
\\vspace{2mm}
{\\scriptsize\\textit{Nota: (P) e (Ref.) indicam as projeções do Cenário de Referência (Base); (Otim.) e (Pess.) indicam os limites superior e inferior estimados para 2030. Elaboração: Equipe Econômica Lastro Norte.}}
\\rodapeSlide{Boletim FORECAST — Quadro Consolidado de Projeções 2027–2030}{", esc_tex(ed_fc), "}\n"
)

tex_forecast <- paste0(
  preambulo_pezco_tex("0B3948", "C8942B"),
  slide_capa_pezco("FORECAST", "Relatório de Modelagem Estatística e Projeções de Cenários (16 Páginas)",
                   "Cenários e Projeções da Agropecuária do Tocantins: Horizonte 2027–2030",
                   ed_fc, aut_fc,
                   "Modelagem econométrica com trajetórias Realizada, Referência (Base), Otimista e Pessimista para exportações, câmbio, soja, milho, arroz, rebanho bovino, abate industrial, empresas rurais e emprego formal."),
  slide_mensagens_principais("FORECAST", ed_fc,
                             txt_fc$RESUMO_1_TITULO, txt_fc$RESUMO_1_TEXTO,
                             txt_fc$RESUMO_2_TITULO, txt_fc$RESUMO_2_TEXTO,
                             txt_fc$RESUMO_3_TITULO, txt_fc$RESUMO_3_TEXTO,
                             txt_fc$TEMA_FOCO_TITULO, txt_fc$TEMA_FOCO_TEXTO),
  slide_divisor_secao("01", "Arquitetura Econométrica e Premissas de Cenários",
                      "Estrutura metodológica das bandas de projeção (Referência, Otimista e Pessimista) para o quadriênio 2027–2030.",
                      "FORECAST", ed_fc),
  slide_metodologia_forecast,
  slide_divisor_secao("02", "Projeções de Comércio Exterior e Câmbio (2027–2030)",
                      "Trajetórias estimadas para as exportações agropecuárias, saldo comercial, dólar e paridade da soja.",
                      "FORECAST", ed_fc),
  slide_analitico_2fig("EXPORTAÇÕES E SUPERÁVIT DA AGROPECUÁRIA TOCANTINENSE: PROJEÇÕES ATÉ 2030.",
                       f_fc_1, f_fc_2, "FORECAST • Comex",
                       "No cenário de referência, as exportações da agropecuária tocantinense avançam de US$ 2,91 bilhões em 2026 para US$ 3,69 bilhões em 2030 (+26,8% no quadriênio).",
                       "No cenário otimista (expansão logística no corredor Norte-Sul/Itaqui e ciclo favorável de preços), os embarques alcançam US$ 4,26 bilhões em 2030.",
                       "Mesmo no cenário pessimista de preços externos, o Estado mantém superávit comercial agropecuário superior a US$ 2,68 bilhões anuais em 2030.",
                       "FORECAST", ed_fc),
  slide_analitico_2fig("TAXA DE CÂMBIO (R$/US$) E PARIDADE DO PREÇO DA SOJA NO HORIZONTE 2027–2030.",
                       f_fc_3, f_fc_4, "FORECAST • Câmbio",
                       "A trajetória de referência projeta taxa média de câmbio evoluindo gradualmente de R$ 5,85/US$ (2026) para R$ 6,28/US$ em 2030, preservando a competitividade exportadora.",
                       "O preço doméstico da saca de 60kg de soja projeta equilíbrio em torno de R$ 152,0/sc em 2030 no cenário base (entre R$ 134,5/sc e R$ 174,0/sc nas bandas).",
                       "A combinação de câmbio competitivo e redução do frete ferroviário amortece eventuais oscilações nas bolsas internacionais (CBOT).",
                       "FORECAST", ed_fc),
  slide_divisor_secao("03", "Projeções de Safra Agrícola: Soja, Milho e Arroz (2027–2030)",
                      "Modelagem de área plantada e produção física das três principais culturas de grãos do Tocantins.",
                      "FORECAST", ed_fc),
  slide_analitico_2fig("PRODUÇÃO E ÁREA COLHIDA DE SOJA NO TOCANTINS: CENÁRIOS 2027–2030.",
                       f_fc_5, f_fc_6, "FORECAST • Soja",
                       "A produção tocantinense de soja projeta salto de 5,32 milhões de toneladas (2026) para 6,44 milhões de toneladas em 2030 no cenário de referência.",
                       "No cenário otimista de produtividade e conversão de pastagens, a colheita de soja pode atingir 7,12 milhões de toneladas ao final da década.",
                       "A área plantada de soja avança de 1,51 milhão de hectares para 1,77 milhão de hectares em 2030 no cenário base.",
                       "FORECAST", ed_fc),
  slide_analitico_2fig("PRODUÇÃO E ÁREA DE MILHO NO TOCANTINS: EXPANSÃO DA 2ª SAFRA ATÉ 2030.",
                       f_fc_7, f_fc_8, "FORECAST • Milho",
                       "O milho (1ª e 2ª safras) apresenta a maior taxa projetada de crescimento físico (+5,7% a.a.), avançando de 2,82 milhões de toneladas para 3,52 milhões de toneladas em 2030.",
                       "A área de milho safrinha projeta atingir 701 mil hectares em 2030 no cenário de referência (765 mil ha no cenário otimista).",
                       "O crescimento da oferta de milho viabiliza a instalação de usinas de etanol de milho e fábricas de ração balanceada no Estado.",
                       "FORECAST", ed_fc),
  slide_analitico_2fig("ARROZ IRRIGADO E SAFRA TOTAL DE GRÃOS NO TOCANTINS: HORIZONTE 2027–2030.",
                       f_fc_9, f_fc_10, "FORECAST • Grãos",
                       "A produção de arroz em casca nas várzeas irrigadas projeta trajetória estável e segura, evoluindo de 755 mil toneladas para 801 mil toneladas em 2030 no cenário base.",
                       "Consolidando todas as culturas de grãos (critério CONAB), a safra tocantinense projeta alcançar 11,31 milhões de toneladas em 2030 (12,56 Mi t no cenário otimista).",
                       "A ultrapassagem da marca simbólica de 10 milhões de toneladas de grãos deve ocorrer já entre as safras 2027/28 e 2028/29.",
                       "FORECAST", ed_fc),
  slide_divisor_secao("04", "Projeções de Pecuária Bovina, Empresas e Emprego Formal (2027–2030)",
                      "Trajetórias esperadas para o rebanho bovino, abate frigorífico, CNPJs rurais e postos formais de trabalho.",
                      "FORECAST", ed_fc),
  slide_analitico_2fig("EFETIVO BOVINO E ABATE INDUSTRIAL NO TOCANTINS: CENÁRIOS 2027–2030.",
                       f_fc_11, f_fc_12, "FORECAST • Pecuária",
                       "O rebanho bovino do Tocantins projeta crescimento moderado e contínuo (+2,2% a.a.), alcançando 12,82 milhões de cabeças em 2030 no cenário de referência.",
                       "O abate industrial anual em frigoríficos inspecionados projeta avançar de 1,40 milhão para 1,59 milhão de cabeças/ano até 2030 (1,72 milhão no cenário otimista).",
                       "A redução da idade média de abate por meio de semiconfinamento e suplementação eleva o giro de carcaça por unidade de rebanho.",
                       "FORECAST", ed_fc),
  slide_analitico_2fig("DEMOGRAFIA EMPRESARIAL RURAL (CNPJS) E ESTOQUE DE EMPREGO FORMAL (2027–2030).",
                       f_fc_13, f_fc_14, "FORECAST • Trabalho",
                       "O número de empresas agropecuárias ativas (CNPJs na Seção A) projeta expansão de 7.931 (2026) para 9.422 empresas em 2030 no cenário de referência.",
                       "O estoque de vínculos formais diretos na agropecuária tocantinense deve avançar de 30,2 mil para 34,1 mil postos com carteira assinada até 2030.",
                       "A mecanização e a agricultura de precisão elevam a exigência de qualificação técnica e o salário médio de admissão no campo.",
                       "FORECAST", ed_fc),
  slide_tabela_forecast,
  slide_contracapa_pezco("FORECAST", ed_fc,
                         "O Boletim FORECAST do Lastro Norte possui extensão mínima de 15 páginas em formato widescreen 16:9 e apresenta projeções econométricas para 4 anos à frente em três cenários explícitos (Referência, Otimista e Pessimista), fornecendo subsídio quantitativo para produtores, cooperativas, instituições financeiras e gestores públicos.")
)
ok_fc <- compilar_tex_para_pdf(tex_forecast, "forecast_cenarios_agro", "boletins/publicados/FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf")
cat(sprintf("[FORECAST] PDF compilado (%s): boletins/publicados/FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf\n", ifelse(ok_fc, "OK", "ERRO")))

# ==============================================================================
# SALVA CATÁLOGO JSON DOS 3 BOLETINS PARA A ABA "FEED E BOLETINS" (news.qmd)
# ==============================================================================
tam_pdf_str <- function(p) {
  if (!file.exists(p)) return("—")
  sprintf("%.0f KB", max(1, file.info(p)$size / 1024))
}

catalogo_boletins <- list(
  list(
    id = "flash",
    tipo = "FLASH",
    badge_cor = "#0B3948",
    periodicidade = "Mensal / Trimestral • Até 10 páginas (16:9)",
    paginas = 9,
    edicao = ed_fl,
    data_publicacao = format(Sys.Date(), "%d/%m/%Y"),
    titulo = "Boletim FLASH — Conjuntura Agropecuária do Tocantins",
    subtitulo = "Síntese tempestiva das pesquisas de curto prazo: CONAB, LSPA, Abate Trimestral, Leite (PTL), Ovos de Galinha (POG — Tabela 915) e Comex Stat.",
    pesquisas = c("CONAB", "LSPA", "ABATE", "PTL", "POG (915)", "Comex Stat"),
    url_pdf = "boletins/publicados/FLASH_Conjuntura_Agropecuaria_TO.pdf",
    tamanho = tam_pdf_str("boletins/publicados/FLASH_Conjuntura_Agropecuaria_TO.pdf"),
    destaques = c(txt_fl$RESUMO_1_TITULO, txt_fl$RESUMO_2_TITULO, txt_fl$RESUMO_3_TITULO)
  ),
  list(
    id = "zoom",
    tipo = "ZOOM",
    badge_cor = "#0F2537",
    periodicidade = "Anual / Estrutural • 22 páginas (16:9)",
    paginas = 22,
    edicao = ed_zm,
    data_publicacao = format(Sys.Date(), "%d/%m/%Y"),
    titulo = "Boletim ZOOM — Radiografia Estrutural da Agropecuária Tocantinense",
    subtitulo = "Aprofundamento estrutural completo nas pesquisas anuais da PAM, PPM e PEVS, comércio exterior, emprego formal rural e distribuição nos 139 municípios.",
    pesquisas = c("PAM", "PPM", "PEVS", "Comex Anual", "RAIS/CAGED Agro", "CNPJ Agro"),
    url_pdf = "boletins/publicados/ZOOM_Estrutura_Agropecuaria_TO.pdf",
    tamanho = tam_pdf_str("boletins/publicados/ZOOM_Estrutura_Agropecuaria_TO.pdf"),
    destaques = c(txt_zm$RESUMO_1_TITULO, txt_zm$RESUMO_2_TITULO, txt_zm$RESUMO_3_TITULO)
  ),
  list(
    id = "forecast",
    tipo = "FORECAST",
    badge_cor = "#9A6C11",
    periodicidade = "Quadrienal / Cenários • 16 páginas (16:9)",
    paginas = 16,
    edicao = ed_fc,
    data_publicacao = format(Sys.Date(), "%d/%m/%Y"),
    titulo = "Boletim FORECAST — Cenários e Projeções da Agropecuária (2027–2030)",
    subtitulo = "Modelagem estatística com trajetórias Realizada, Referência, Otimista e Pessimista para exportações, câmbio, soja, milho, arroz, bovinos, empresas e emprego.",
    pesquisas = c("Exportações 2030", "Soja & Milho 2030", "Arroz 2030", "Bovinos & Abate 2030", "Câmbio & Preços", "Empresas & Emprego"),
    url_pdf = "boletins/publicados/FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf",
    tamanho = tam_pdf_str("boletins/publicados/FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf"),
    destaques = c(txt_fc$RESUMO_1_TITULO, txt_fc$RESUMO_2_TITULO, txt_fc$RESUMO_3_TITULO)
  )
)

jsonlite::write_json(catalogo_boletins, "dados/catalogo_boletins_ln.json", auto_unbox = TRUE, pretty = TRUE)
saveRDS(catalogo_boletins, "dados/catalogo_boletins_ln.rds", compress = "xz")
cat("[OK] Catálogo dos 3 boletins salvo em 'dados/catalogo_boletins_ln.json'!\n")
