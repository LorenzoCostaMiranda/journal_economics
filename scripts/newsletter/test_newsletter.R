# ==============================================================================
# TESTES UNITÁRIOS — MOTOR DE NEWSLETTER AUTOMÁTICA LASTRO NORTE (BREVO)
# ==============================================================================

Sys.setenv(LN_NL_TESTING = "true")
source("scripts/newsletter/disparar_newsletter.R", encoding = "UTF-8")

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(paste("FALHA NO TESTE:", msg), call. = FALSE)
}

cat("=== RODANDO TESTES UNITÁRIOS DE NEWSLETTER Lastro Norte ===\n")

# 1. Regra de negócio: NUNCA incluir FORECAST nos boletins gratuitos (apenas FLASH e ZOOM)
pdfs_teste <- c(
  "boletins/publicados/FLASH_Conjuntura_Agropecuaria_TO.pdf",
  "boletins/publicados/ZOOM_Estrutura_Agropecuaria_TO.pdf",
  "boletins/publicados/FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf",
  "boletins/publicados/OUTRO_Relatorio.pdf"
)
filtrados <- filtrar_boletins_gratuitos(pdfs_teste)
assert_true(length(filtrados) == 2L, "Deve selecionar exatamente FLASH e ZOOM (2 arquivos).")
assert_true(!any(grepl("FORECAST", filtrados, ignore.case = TRUE)), "FORECAST jamais pode entrar na fila gratuita.")
cat("[OK] Filtro de boletins gratuitos (FLASH + ZOOM sim, FORECAST bloqueado)\n")

# 2. Extração de resumo de publicacoes.json real + fixture longa
post_fixture <- list(
  subtitulo = "Subtítulo curto",
  blocos = list(list(tipo = "texto", dados = list(html = "<p><strong>Análise Regional</strong> Os dados indicam forte crescimento da produção no Tocantins ao longo do ano-safra.</p>")))
)
res_fix <- extrair_resumo_post(post_fixture)
assert_true(nchar(res_fix) >= 40L && !grepl("<p>", res_fix, fixed = TRUE), "Fixture deve extrair texto limpo sem tags HTML.")
post_curto <- list(titulo = "teste 2", subtitulo = "", blocos = list(list(tipo = "texto", dados = list(html = "<p>teste 2</p>"))))
assert_true(identical(extrair_resumo_post(post_curto), "teste 2"), "Post curto sem subtítulo deve retornar o texto curto.")
if (file.exists("feed/publicacoes.json")) {
  posts <- jsonlite::fromJSON("feed/publicacoes.json", simplifyVector = FALSE)
  assert_true(length(posts) >= 1L, "publicacoes.json deve conter ao menos 1 matéria.")
  for (p in posts) {
    res <- extrair_resumo_post(p)
    assert_true(nzchar(res) && !grepl("<p>", res, fixed = TRUE), "Resumo extraído de publicacoes.json deve ser texto não-vazio sem tags HTML.")
  }
  cat("[OK] Extração e sanitização de lead de publicacoes.json\n")
}

# 3. Construção de HTML de e-mail com escaping + link LGPD + imagem pública
html <- montar_html_email(
  kicker = "Feed Analítico Lastro Norte",
  titulo = "Safra <Recorde> & Exportações \"TO\"",
  subtitulo = "Subtítulo analítico",
  corpo_texto = "Corpo resumido da matéria.",
  cta_label = "Ler análise completa →",
  cta_url = "https://lorenzocostamiranda.github.io/journal_economics/news.html#artigo-1",
  pref_url = "https://lorenzocostamiranda.github.io/journal_economics/preferencias.html?token=abc-123",
  img_url = montar_url_imagem_publica("feed/imagens/soja_colheita_to.jpg", "https://lorenzocostamiranda.github.io/journal_economics"),
  meta_info = "30 de Novembro de 2026 · Por Equipe Lastro Norte",
  nome_leitor = "Maria <Teste>"
)
assert_true(grepl("Safra &lt;Recorde&gt; &amp; Exportações &quot;TO&quot;", html, fixed = TRUE), "Título deve escapar HTML corretamente.")
assert_true(grepl("preferencias.html?token=abc-123", html, fixed = TRUE), "Link individual de preferências/LGPD deve constar no rodapé.")
assert_true(grepl("https://lorenzocostamiranda.github.io/journal_economics/feed/imagens/soja_colheita_to.jpg", html, fixed = TRUE), "URL pública da imagem deve ser absoluta.")
assert_true(grepl("Olá, Maria &lt;Teste&gt;,", html, fixed = TRUE), "Nome do leitor deve ser escapado.")
cat("[OK] Geração e segurança do template HTML editorial\n")

# 4. Fallback de variáveis vazias (ex.: GitHub Actions push/schedule onde inputs.modo vem "")
modo_vazio <- tolower(trimws("")) %||% "auto"
sender_vazio <- trimws("") %||% "Lastro Norte"
assert_true(identical(modo_vazio, "auto"), "LN_NL_MODO vazio deve assumir 'auto'.")
assert_true(nzchar(sender_vazio), "BREVO_SENDER_NAME vazio deve assumir nome padrão.")
cat("[OK] Fallback de variáveis de ambiente vazias no GitHub Actions\n")

cat("=== TODOS OS TESTES DE NEWSLETTER PASSARAM COM SUCESSO ===\n")
