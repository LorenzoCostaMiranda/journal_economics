# ==============================================================================
# TESTES AUTOMATIZADOS — INFORMATIVO DIÁRIO LASTRO NORTE
# ==============================================================================

.libPaths(unique(c(Sys.getenv("R_LIBS_USER"), "C:/Users/Lorenzo/AppData/Local/R/win-library/4.6", "C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths())))
for (cand_dir in c(getwd(), "F:/Program Files/journal_economics", "D:/Journal")) {
  if (file.exists(file.path(cand_dir, "scripts/informativo_diario/config_ativos.R"))) {
    setwd(cand_dir)
    break
  }
}

source("scripts/informativo_diario/config_ativos.R", encoding = "UTF-8")
source("scripts/informativo_diario/enviar_canais.R", encoding = "UTF-8")

assert_eq <- function(actual, expected, msg) {
  if (!isTRUE(all.equal(actual, expected, tolerance = 1e-6))) {
    stop(sprintf("FALHA [%s]: esperado=%s, obtido=%s", msg, paste(expected, collapse = ","), paste(actual, collapse = ",")))
  }
}

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(sprintf("FALHA [%s]", msg))
}

# 1. Regra de dias úteis: segunda a sexta = TRUE (mesmo em feriados), sábado/domingo = FALSE
seg <- as.POSIXct("2026-12-07 10:00:00", tz = "America/Sao_Paulo") # Segunda
feriado_natal <- as.POSIXct("2026-12-25 10:00:00", tz = "America/Sao_Paulo") # Sexta (Natal)
sab <- as.POSIXct("2026-12-05 10:00:00", tz = "America/Sao_Paulo") # Sabado
dom <- as.POSIXct("2026-12-06 17:00:00", tz = "America/Sao_Paulo") # Domingo

assert_true(eh_dia_util_semana(seg), "Segunda-feira deve rodar")
assert_true(eh_dia_util_semana(feriado_natal), "Feriado em dia de semana deve rodar (mercados internacionais abertos)")
assert_true(!eh_dia_util_semana(sab), "Sabado nao deve rodar")
assert_true(!eh_dia_util_semana(dom), "Domingo nao deve rodar")

# 2. Detecção de turno único diário (06h40) e overrides legados
assert_eq(detectar_turno(as.POSIXct("2026-12-07 06:40:00", tz = "America/Sao_Paulo")), "diario", "Turno diario padrao")
assert_eq(detectar_turno(as.POSIXct("2026-12-07 10:02:00", tz = "America/Sao_Paulo"), "manha"), "manha", "Override manha")
assert_eq(detectar_turno(as.POSIXct("2026-12-07 17:01:00", tz = "America/Sao_Paulo"), "tarde"), "tarde", "Override tarde")
assert_eq(chave_edicao_brt(seg, "diario"), "2026-12-07_06h40", "Chave edicao diaria 06h40")
assert_eq(chave_edicao_brt(seg, "manha"), "2026-12-07_10h", "Chave edicao manha")
assert_eq(chave_edicao_brt(seg, "tarde"), "2026-12-07_17h", "Chave edicao tarde")

# 3. Encadeamento composto 12 meses (INPC / IGP-M / IGP-DI)
serie_uniforme <- rep(1.0, 12) # 1% ao mes durante 12 meses => (1.01^12 - 1)*100 = 12.68%
assert_eq(calcular_acumulado_12m(serie_uniforme), 12.68, "Acumulado composto 12m a 1%/mes")
assert_true(is.na(calcular_acumulado_12m(c(1, 2, 3))), "Menos de 12 meses retorna NA")

# 4. Cálculo de variação entre edições (10h vs 17h anterior e 17h vs 10h do dia)
estado_17h <- list(ultimas_cotacoes = list(agro_soja = 160.00, fx_usd = 5.00, agro_arroz = 120.00))
assert_eq(calcular_variacao_edicao(168.00, "agro_soja", estado_17h, -0.5), 5.00, "Alta +5% vs 17h anterior")
assert_eq(calcular_variacao_edicao(4.90, "fx_usd", estado_17h, 0.2), -2.00, "Queda -2% vs 17h anterior")
assert_eq(calcular_variacao_edicao(100.00, "ativo_novo", estado_17h, 1.35), 1.35, "Fallback API quando ativo nao existia antes")

# 5. Formatação completa da mensagem (saudações, ordem Agro antes de Juros, Arroz incluído, zero URLs)
dados_mock <- list(
  ativos = list(
    agro_soja = list(valor = 164.00, fallback_pct = 0.0),
    agro_arroz = list(valor = 123.60, fallback_pct = 0.0),
    fx_usd = list(valor = 5.10, fallback_pct = 0.0),
    fx_ars = list(valor = 5.65, fallback_pct = -0.10),
    idx_ibov = list(valor = 170284, fallback_pct = 0.5),
    com_brent = list(valor = 91.63, fallback_pct = 1.1)
  ),
  top5_b3 = list(list(ticker = "PETR4", preco = 38.50, giro = 1e9, fallback_pct = 1.2)),
  macro = list(selic_meta = 14.25, cdi_anual = 13.65,
               ipca_mes = 0.14, ipca_12m = 4.63, ipca_ref = "out/26",
               inpc_mes = 0.22, inpc_12m = 4.48, inpc_ref = "out/26",
               igpdi_mes = 1.15, igpdi_12m = 6.10, igpdi_ref = "out/26",
               igpm_mes = 1.24, igpm_12m = 6.33, igpm_ref = "nov/26")
)

msg_diario <- formatar_mensagem_informativo(dados_mock, estado_17h, 1L, as.POSIXct("2026-12-16 06:40:00", tz = "America/Sao_Paulo"), "diario")
msg_manha  <- formatar_mensagem_informativo(dados_mock, estado_17h, 1L, seg, "manha")
msg_tarde  <- formatar_mensagem_informativo(dados_mock, estado_17h, 2L, as.POSIXct("2026-12-07 17:00:00", tz = "America/Sao_Paulo"), "tarde")

assert_true(grepl("Bom dia!", msg_diario, fixed = TRUE), "Mensagem diaria 06h40 tem Bom dia!")
assert_true(grepl("edição do dia anterior", msg_diario, fixed = TRUE), "Mensagem diaria compara vs dia anterior")
assert_true(grepl("Edição das 06h40", msg_diario, fixed = TRUE), "Rodape marca Edicao das 06h40")
assert_true(grepl("Bom dia!", msg_manha, fixed = TRUE), "Mensagem manha tem Bom dia!")
assert_true(grepl("Boa tarde!", msg_tarde, fixed = TRUE), "Mensagem tarde tem Boa tarde!")
assert_true(grepl("INFORMATIVO DIÁRIO LASTRO NORTE Nº 001", msg_manha, fixed = TRUE), "Numero do diario destacado 001")
assert_true(grepl("Lastro Norte_", msg_tarde, fixed = TRUE), "Rodape da mensagem assinado como Lastro Norte")
assert_true(grepl("Arroz Casca (sc 50kg): *R$ 123,60* (\U0001f7e2 +3,00%)", msg_manha, fixed = TRUE), "Arroz com variacao calculada vs edicao anterior")
assert_true(!grepl("http://|https://|\\.html", msg_manha), "Zero links do site na mensagem pre-lancamento")
assert_true(!grepl("AMÉRICA DO SUL", msg_diario, fixed = TRUE), "Subtitulo Cambio America do Sul removido da mensagem")

pos_agro  <- regexpr("AGRONEGÓCIO", msg_manha, fixed = TRUE)[1]
pos_juros <- regexpr("JUROS & INFLAÇÃO", msg_manha, fixed = TRUE)[1]
assert_true(pos_agro > 0 && pos_juros > pos_agro, "Agronegocio aparece ANTES de Juros e Inflacao")

# 6. Normalização de IDs Green-API (@g.us automatico se usuario copiar só números da tela Chats)
assert_eq(normalizar_chat_id_greenapi("120363431293349094"), "120363431293349094@g.us", "Grupo sem sufixo recebe @g.us")
assert_eq(normalizar_chat_id_greenapi("120363431293349094@g.us"), "120363431293349094@g.us", "Grupo com sufixo mantido")

# 7. Mês de referência BCB SGS nos índices de inflação (ex: out/26, nov/26)
assert_eq(fmt_mes_ref_bcb("01/10/2026"), "out/26", "Data BCB convertida para out/26")
assert_eq(fmt_mes_ref_bcb("01/11/2026"), "nov/26", "Data BCB convertida para nov/26")
assert_true(grepl("IPCA (out/26):", msg_manha, fixed = TRUE), "IPCA exibe mes de referencia (out/26)")
assert_true(grepl("IGP-M (nov/26):", msg_manha, fixed = TRUE), "IGP-M exibe mes de referencia (nov/26)")

cat("ALL_UNIT_TESTS_PASSED\n")
