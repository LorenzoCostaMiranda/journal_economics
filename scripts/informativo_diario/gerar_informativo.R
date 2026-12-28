# ==============================================================================
# LASTRO NORTE — ORQUESTRADOR DO INFORMATIVO DIÁRIO
# Uso:
#   Rscript scripts/informativo_diario/gerar_informativo.R [--dry-run] [--forcar] [--turno=manha|tarde] [--enviar]
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "scripts/informativo_diario/config_ativos.R"))) {
    setwd(cand_dir)
    break
  }
}

suppressPackageStartupMessages({
  library(jsonlite)
  library(curl)
})

source("scripts/informativo_diario/config_ativos.R", encoding = "UTF-8")
source("scripts/informativo_diario/coleta_mercados.R", encoding = "UTF-8")
source("scripts/informativo_diario/enviar_canais.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
flag_dry_run <- "--dry-run" %in% args || tolower(Sys.getenv("LN_INF_DRY_RUN", "false")) == "true"
flag_forcar  <- "--forcar"  %in% args || tolower(Sys.getenv("LN_INF_FORCAR", "false")) == "true"
flag_enviar  <- "--enviar"  %in% args || tolower(Sys.getenv("LN_INF_ENVIAR", "false")) == "true"

turno_arg <- NULL
for (a in args) {
  if (grepl("^--turno=", a)) turno_arg <- sub("^--turno=", "", a)
}
if (is.null(turno_arg) && nzchar(Sys.getenv("LN_INF_TURNO", ""))) {
  turno_arg <- Sys.getenv("LN_INF_TURNO", "")
}

dir_out <- "dados/informativo_diario"
dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)
path_estado <- file.path(dir_out, "estado.json")
path_msg    <- file.path(dir_out, "ultima_mensagem.txt")
path_hist   <- file.path(dir_out, "historico_edicoes.json")

ts_agora <- as.POSIXlt(Sys.time(), tz = "America/Sao_Paulo")
turno    <- detectar_turno(ts_agora, turno_arg)
chave_ed <- chave_edicao_brt(ts_agora, turno)

# 1. Regra de fim de semana (pula Sábado e Domingo, mantendo feriados conforme acordado)
if (!eh_dia_util_semana(ts_agora) && !flag_forcar) {
  cat(sprintf("[INFORMATIVO LN] Fim de semana (%s). Nenhuma edi\u00e7\u00e3o gerada.\n", dia_semana_pt(ts_agora$wday)))
  quit(save = "no", status = 0L)
}

# 2. Lê estado anterior + trava anti-duplicação (permite cron-job.org + schedule backup juntos)
estado_ant <- if (file.exists(path_estado)) {
  tryCatch(jsonlite::read_json(path_estado, simplifyVector = FALSE), error = function(e) NULL)
} else NULL

if (is.null(estado_ant)) {
  estado_ant <- list(
    numero_edicao = 0L,
    ultima_chave_enviada = "",
    ultima_atualizacao_brt = "",
    ultimas_cotacoes = list()
  )
}

if (!flag_forcar && !flag_dry_run && identical(estado_ant$ultima_chave_enviada, chave_ed)) {
  cat(sprintf("[INFORMATIVO LN] Edi\u00e7\u00e3o '%s' j\u00e1 publicada anteriormente. Encerrando sem duplicar.\n", chave_ed))
  quit(save = "no", status = 0L)
}

prox_numero <- as.integer(if (is.null(estado_ant$numero_edicao)) 0L else estado_ant$numero_edicao) + 1L

# 3. Coleta ao vivo + formatação
cat(sprintf("[INFORMATIVO LN] Coletando mercados para Edi\u00e7\u00e3o N\u00ba %03d (%s)...\n", prox_numero, chave_ed))
dados_coletados <- coletar_mercados_completos(estado_ant)
msg_final <- formatar_mensagem_informativo(dados_coletados, estado_ant, prox_numero, ts_agora, turno)

cat("\n==================== PR\u00c9VIA DA MENSAGEM ====================\n")
cat(msg_final, "\n")
cat("==============================================================\n\n")

if (flag_dry_run) {
  cat("[DRY-RUN] Simula\u00e7\u00e3o conclu\u00edda sem alterar estado.json ou enviar mensagens.\n")
  quit(save = "no", status = 0L)
}

# 4. Despacho no WhatsApp (e backup opcional) quando solicitado ou em produção
res_envio <- NULL
if (flag_enviar) {
  res_envio <- despachar_canais(msg_final)
}

# 5. Persiste estado oficial, última mensagem e histórico compacto (30 últimas edições)
novo_estado <- list(
  numero_edicao = prox_numero,
  ultima_chave_enviada = chave_ed,
  ultimo_turno = turno,
  ultima_atualizacao_brt = format(ts_agora, "%d/%m/%Y %H:%M:%S"),
  macro_refs = dados_coletados$macro_refs,
  ultimas_cotacoes = dados_coletados$mapa_valores
)
jsonlite::write_json(novo_estado, path_estado, auto_unbox = TRUE, pretty = TRUE, digits = 6)

con <- file(path_msg, open = "wb")
writeBin(charToRaw(enc2utf8(msg_final)), con)
close(con)

hist_ant <- if (file.exists(path_hist)) {
  tryCatch(jsonlite::read_json(path_hist, simplifyVector = FALSE), error = function(e) list())
} else list()
if (!is.list(hist_ant)) hist_ant <- list()

reg_hist <- list(
  numero_edicao = prox_numero,
  chave = chave_ed,
  data_brt = format(ts_agora, "%d/%m/%Y %H:%M:%S"),
  turno = turno,
  telegram_status = if (!is.null(res_envio)) res_envio$telegram$status else "apenas_gerado",
  whatsapp_status = if (!is.null(res_envio)) res_envio$whatsapp$status else "nao_utilizado",
  cotacoes = dados_coletados$mapa_valores
)
hist_novo <- c(list(reg_hist), hist_ant)
if (length(hist_novo) > 30L) hist_novo <- hist_novo[seq_len(30L)]
jsonlite::write_json(hist_novo, path_hist, auto_unbox = TRUE, pretty = FALSE, digits = 6)

cat(sprintf("[OK] Edi\u00e7\u00e3o N\u00ba %03d gravada com sucesso em '%s'!\n", prox_numero, path_estado))
