# ==============================================================================
# LASTRO NORTE — GERADOR DE ATIVOS DE BORRÃO SINTÉTICO (100% ANTI-EXTRAÇÃO)
# ==============================================================================
# Gera PNGs com texto e curvas FICTÍCIAS pesadamente desfocadas (Gaussian Blur).
# Nenhum dado real do Analista ou do ForecasTO jamais entra nesses arquivos.

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
library(magick)
library(ragg)

for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "index.qmd"))) {
    setwd(cand_dir)
    break
  }
}
out_dir <- file.path(getwd(), "boletins/design_system/blur_assets")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

render_blur_png <- function(w, h, bg_col, out_file, sigma_val, draw_fn) {
  tmp <- tempfile(fileext = ".png")
  ragg::agg_png(tmp, width = w, height = h, units = "px", res = 144, background = bg_col)
  par(mar = c(0, 0, 0, 0), bg = bg_col)
  draw_fn()
  dev.off()
  img <- image_read(tmp)
  img_b <- image_blur(img, radius = 0, sigma = sigma_val)
  image_write(img_b, out_file, format = "png")
  unlink(tmp)
}

dummy_lines <- c(
  "Lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod",
  "tempor incididunt ut labore et dolore magna aliqua enim ad minim veniam",
  "quis nostrud exercitation ullamco laboris nisi aliquip ex ea commodo"
)

# 1) Borrão sintético de parágrafo do Analista (fundo claro #ECEAE2)
render_blur_png(960, 195, "#eceae2", file.path(out_dir, "blur_analyst_light.png"), 7.5, function() {
  plot.new()
  plot.window(xlim = c(0, 960), ylim = c(0, 195), xaxs = "i", yaxs = "i")
  ys <- c(154, 102, 50)
  for (i in seq_along(dummy_lines)) {
    text(14, ys[i], dummy_lines[i], adj = c(0, 0.5), cex = 1.45, col = "#1e293b", family = "sans")
  }
})

# 2) Borrão sintético de parágrafo do Analista (fundo escuro #142b3f)
render_blur_png(960, 195, "#142b3f", file.path(out_dir, "blur_analyst_dark.png"), 7.5, function() {
  plot.new()
  plot.window(xlim = c(0, 960), ylim = c(0, 195), xaxs = "i", yaxs = "i")
  ys <- c(154, 102, 50)
  for (i in seq_along(dummy_lines)) {
    text(14, ys[i], dummy_lines[i], adj = c(0, 0.5), cex = 1.45, col = "#e2e8f0", family = "sans")
  }
})

# 3) Borrão sintético do cone ForecasTO (curva + faixas de confiança genéricas)
render_blur_png(540, 320, "#0f293c", file.path(out_dir, "blur_forecasto_cone.png"), 8.8, function() {
  plot.new()
  plot.window(xlim = c(0, 10), ylim = c(0, 100), xaxs = "i", yaxs = "i")
  for (yg in c(25, 50, 75)) abline(h = yg, col = "#254b66", lty = 3, lwd = 2)
  x <- seq(0.3, 9.5, length.out = 20)
  mid <- 44 + 2.6 * x + 5 * sin(x * 0.7)
  hi95 <- mid + 5 + 2.8 * x
  lo95 <- mid - 5 - 2.3 * x
  hi50 <- mid + 2.5 + 1.3 * x
  lo50 <- mid - 2.5 - 1.2 * x
  polygon(c(x, rev(x)), c(hi95, rev(lo95)), col = rgb(34/255, 211/255, 238/255, 0.28), border = NA)
  polygon(c(x, rev(x)), c(hi50, rev(lo50)), col = rgb(34/255, 211/255, 238/255, 0.48), border = NA)
  lines(x, mid, col = "#e5b34c", lwd = 6.5)
  lines(x, hi95 * 0.96, col = "#4ade80", lwd = 3.2, lty = 2)
  lines(x, lo95 * 1.03, col = "#f87171", lwd = 3.2, lty = 2)
  points(tail(x, 1), tail(mid, 1), pch = 19, cex = 2.0, col = "#e5b34c")
  text(8.0, tail(mid, 1) + 12, "XX,X%", col = "#e5b34c", cex = 1.65, font = 2)
  text(7.9, tail(hi95, 1) + 4, "+XX%", col = "#4ade80", cex = 1.35, font = 2)
})

# 3b) Borrão sintético de colunas futuras ForecasTO (para variação de layout)
render_blur_png(540, 320, "#0f293c", file.path(out_dir, "blur_forecasto_bars.png"), 8.8, function() {
  plot.new()
  plot.window(xlim = c(0, 10), ylim = c(0, 100), xaxs = "i", yaxs = "i")
  for (yg in c(25, 50, 75)) abline(h = yg, col = "#254b66", lty = 3, lwd = 2)
  bx <- c(1.8, 4.2, 6.6, 8.8)
  bh <- c(52, 61, 68, 76)
  cols <- c("#0e7490", "#0e7490", "#22d3ee", "#e5b34c")
  for (k in seq_along(bx)) {
    rect(bx[k] - 0.65, 8, bx[k] + 0.65, bh[k], col = cols[k], border = NA)
    text(bx[k], bh[k] + 8, "XX,X", col = "#ffffff", cex = 1.4, font = 2)
  }
})

# 4) Borrão sintético de linhas de tabela restrita (estilo ranking municipal)
render_blur_png(920, 220, "#faf8f5", file.path(out_dir, "blur_table_rows.png"), 7.5, function() {
  plot.new()
  plot.window(xlim = c(0, 920), ylim = c(0, 220), xaxs = "i", yaxs = "i")
  ry <- c(180, 118, 56)
  for (j in seq_along(ry)) {
    abline(h = ry[j] - 28, col = "#cbd5e1", lwd = 2)
    text(20, ry[j], paste("Municipio Exemplo", LETTERS[j], "— Indicador Setorial"), adj = c(0, 0.5), cex = 1.45, col = "#0f2537")
    text(730, ry[j], paste0("R$ ", 100 + j * 42, ",8 mi"), adj = c(0, 0.5), cex = 1.45, col = "#0f2537", font = 2)
  }
})

cat("Blur assets gerados com sucesso em:", out_dir, "\n")
