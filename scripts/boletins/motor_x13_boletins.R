# ==============================================================================
# LASTRO NORTE — MOTOR X-13ARIMA-SEATS AUTOMÁTICO PARA BOLETINS FLASH
# Padronizado para séries trimestrais (freq = 4) e mensais (freq = 12)
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(seasonal)
})

# Constrói grade temporal contínua e aplica X-13ARIMA-SEATS no modo automático padrão
calcular_variacoes_x13 <- function(df, col_ano, col_sub, col_val, freq = 4L, min_ano_recorte = NULL) {
  d <- as.data.table(df)[, .(
    Ano = as.integer(get(col_ano)),
    Sub = as.integer(get(col_sub)),
    Val = suppressWarnings(as.numeric(get(col_val)))
  )]
  d <- d[!is.na(Ano) & !is.na(Sub) & !is.na(Val)]
  if (nrow(d) == 0) {
    return(list(
      ok = FALSE, x13_ok = FALSE, ultimo_val = NA_real_, yoy_pct = NA_real_,
      seq_sa_pct = NA_real_, seq_raw_pct = NA_real_,
      nota_x13 = "Sem observações válidas para o indicador.", modelo_arima = NA_character_
    ))
  }

  # Agrega caso haja duplicatas e ordena cronologicamente
  d <- d[, .(Val = Val[1]), by = .(Ano, Sub)]
  d[, idx := Ano * freq + Sub]
  setorder(d, idx)

  full_idx <- seq(min(d$idx), max(d$idx))
  grid <- data.table(idx = full_idx)
  grid[, `:=`(
    Ano = (idx - 1L) %/% freq,
    Sub = ((idx - 1L) %% freq) + 1L
  )]
  grid <- merge(grid, d[, .(idx, Val)], by = "idx", all.x = TRUE)
  setorder(grid, idx)

  if (!is.null(min_ano_recorte) && any(grid$Ano >= min_ano_recorte)) {
    cand <- grid[Ano >= min_ano_recorte]
    if (sum(!is.na(cand$Val)) >= 3L * freq) grid <- cand
  }

  # Últimos pontos observados para YoY e Bruto (sem ajuste sazonal)
  n_g <- nrow(grid)
  ult_val <- grid$Val[n_g]
  ant_val <- if (n_g >= 2L) grid$Val[n_g - 1L] else NA_real_
  yoy_val <- if (n_g > freq) grid$Val[n_g - freq] else NA_real_

  calc_pct <- function(a, b) {
    if (is.na(a) || is.na(b) || !is.finite(a) || !is.finite(b) || b == 0) return(NA_real_)
    round((a / b - 1) * 100, 2)
  }

  yoy_pct     <- calc_pct(ult_val, yoy_val)
  seq_raw_pct <- calc_pct(ult_val, ant_val)

  # Para o X-13, seleciona a janela contínua final ou janela densa recente (>= 3 anos completos)
  # 1. Tenta o bloco final estritamente contínuo (sem NAs)
  na_pos <- which(is.na(grid$Val))
  grid_x13 <- if (length(na_pos) > 0) grid[(max(na_pos) + 1L):n_g] else grid

  # 2. Se o bloco contínuo final tiver menos de 3 anos, tenta janela recente permitindo raras lacunas via na.x13
  usar_nax13 <- FALSE
  if (nrow(grid_x13) < 3L * freq) {
    # Recorta a partir do ponto em que há pelo menos 3*freq observações válidas e <= 15% de lacunas
    for (start_i in seq_len(max(1L, n_g - 3L * freq + 1L))) {
      sub_w <- grid[start_i:n_g]
      n_ok  <- sum(!is.na(sub_w$Val))
      if (n_ok >= 3L * freq && (n_ok / nrow(sub_w)) >= 0.85 && !is.na(sub_w$Val[1])) {
        grid_x13 <- sub_w
        usar_nax13 <- any(is.na(sub_w$Val))
        break
      }
    }
  }

  x13_ok <- FALSE
  seq_sa_pct <- NA_real_
  modelo_arima <- NA_character_
  nota_x13 <- NULL

  if (sum(!is.na(grid_x13$Val)) >= 3L * freq && !any(grid_x13$Val <= 0, na.rm = TRUE)) {
    ts_x <- ts(grid_x13$Val, start = c(grid_x13$Ano[1], grid_x13$Sub[1]), frequency = freq)
    fit <- tryCatch({
      if (usar_nax13) {
        seasonal::seas(ts_x, transform.function = "auto", automdl = "", na.action = na.x13)
      } else {
        seasonal::seas(ts_x, transform.function = "auto", automdl = "")
      }
    }, error = function(e) NULL)

    if (!is.null(fit)) {
      sa_vec <- tryCatch(as.numeric(seasonal::final(fit)), error = function(e) NULL)
      if (!is.null(sa_vec) && length(sa_vec) >= 2L) {
        seq_sa_pct <- calc_pct(tail(sa_vec, 1L), tail(sa_vec, 2L)[1])
        x13_ok <- is.finite(seq_sa_pct)
        modelo_arima <- tryCatch(paste(fit$model$arima$model, collapse = ""), error = function(e) "Automático X-13")
        nota_x13 <- sprintf(
          "Variação frente ao período imediatamente anterior calculada sobre série dessazonalizada via X-13ARIMA-SEATS (Lastro Norte · %s).",
          ifelse(nzchar(modelo_arima), modelo_arima, "ajuste automático")
        )
      }
    }
  } else if (sum(!is.na(grid_x13$Val)) >= 3L * freq && any(grid_x13$Val == 0, na.rm = TRUE)) {
    # Série com zeros válidos (ex.: fluxo mensal raro): X-13 aditivo automático
    grid_x13_nz <- copy(grid_x13)
    ts_x <- ts(grid_x13_nz$Val, start = c(grid_x13_nz$Ano[1], grid_x13_nz$Sub[1]), frequency = freq)
    fit <- tryCatch(seasonal::seas(ts_x, transform.function = "none", automdl = "", na.action = na.x13), error = function(e) NULL)
    if (!is.null(fit)) {
      sa_vec <- tryCatch(as.numeric(seasonal::final(fit)), error = function(e) NULL)
      if (!is.null(sa_vec) && length(sa_vec) >= 2L) {
        seq_sa_pct <- calc_pct(tail(sa_vec, 1L), tail(sa_vec, 2L)[1])
        x13_ok <- is.finite(seq_sa_pct)
        nota_x13 <- "Variação calculada sobre série dessazonalizada via X-13ARIMA-SEATS aditivo (Lastro Norte)."
      }
    }
  }

  if (!x13_ok) {
    nota_x13 <- sprintf(
      "X-13ARIMA-SEATS indisponível nesta série (%d período(s) contínuo(s) recentes; método exige mínimo de %d). Exibindo variação bruta como referência secundária.",
      sum(!is.na(grid_x13$Val)), 3L * freq
    )
  }

  list(
    ok = TRUE,
    x13_ok = x13_ok,
    ultimo_val = ult_val,
    anterior_val = ant_val,
    ano_ant_val = yoy_val,
    yoy_pct = yoy_pct,
    seq_sa_pct = seq_sa_pct,
    seq_raw_pct = seq_raw_pct,
    modelo_arima = modelo_arima,
    nota_x13 = nota_x13
  )
}
