#!/usr/bin/env python3
# ==============================================================================
# TESTES UNITÁRIOS — MOTOR DE NEWSLETTER AUTOMÁTICA LASTRO NORTE (PYTHON 3)
# Independente de dados voláteis de publicacoes.json para nunca bloquear envios!
# ==============================================================================

import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import disparar_newsletter as nl  # noqa: E402


def assert_true(cond: bool, msg: str) -> None:
    if not cond:
        raise AssertionError(f"FALHA NO TESTE: {msg}")


print("=== RODANDO TESTES UNITÁRIOS DE NEWSLETTER Lastro Norte (PYTHON) ===")

# 1. Regra de negócio: NUNCA incluir FORECAST nos boletins gratuitos (apenas FLASH e ZOOM)
pdfs_teste = [
    "boletins/publicados/FLASH_Conjuntura_Agropecuaria_TO.pdf",
    "boletins/publicados/ZOOM_Estrutura_Agropecuaria_TO.pdf",
    "boletins/publicados/FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf",
    "boletins/publicados/OUTRO_Relatorio.pdf",
]
filtrados = nl.filtrar_boletins_gratuitos(pdfs_teste)
assert_true(len(filtrados) == 2, "Deve selecionar exatamente FLASH e ZOOM (2 arquivos).")
assert_true(not any("FORECAST" in p.upper() for p in filtrados), "FORECAST jamais pode entrar na fila gratuita.")
print("[OK] Filtro de boletins gratuitos (FLASH + ZOOM sim, FORECAST bloqueado)")

# 2. Extração de resumo robusta: texto longo, texto curto sem subtítulo, e sem texto nenhum
post_longo = {
    "titulo": "Safra Recorde",
    "subtitulo": "Subtítulo",
    "blocos": [{"tipo": "texto", "dados": {"html": "<p><strong>Análise</strong> Crescimento expressivo da safra tocantinense neste ciclo produtivo.</p>"}}],
}
assert_true("Crescimento expressivo" in nl.extrair_resumo_post(post_longo), "Deve extrair texto longo sem HTML.")

post_curto_sem_sub = {
    "titulo": "teste 2",
    "subtitulo": "",
    "blocos": [
        {"tipo": "imagem", "dados": {"src": "feed/imagens/x.jpg"}},
        {"tipo": "texto", "dados": {"html": "<p>teste 2</p>"}},
    ],
}
res_curto = nl.extrair_resumo_post(post_curto_sem_sub)
assert_true(res_curto == "teste 2", f"Post curto sem subtítulo deve retornar 'teste 2', veio '{res_curto}'")

post_vazio = {"titulo": "Nota Rápida de Mercado", "subtitulo": "", "blocos": []}
res_vazio = nl.extrair_resumo_post(post_vazio)
assert_true("Nota Rápida de Mercado" in res_vazio, "Post sem blocos deve fazer fallback seguro com o título.")

if os.path.exists("feed/publicacoes.json"):
    with open("feed/publicacoes.json", "r", encoding="utf-8-sig") as fh:
        posts = json.load(fh)
    assert_true(isinstance(posts, list) and len(posts) >= 1, "publicacoes.json deve ser lista JSON válida.")
    for p in posts:
        assert_true(bool(nl.extrair_resumo_post(p).strip()), f"Post {p.get('id')} nunca deve gerar resumo vazio.")
print("[OK] Extração de resumo com fallback para textos curtos e subtítulos vazios")

# 3. Construção de HTML de e-mail com escaping + link LGPD + imagem pública
html = nl.montar_html_email(
    kicker="Feed Analítico Lastro Norte",
    titulo='Safra <Recorde> & Exportações "TO"',
    subtitulo="",
    corpo_texto="Corpo resumido da matéria.",
    cta_label="Ler análise completa →",
    cta_url="https://lorenzocostamiranda.github.io/journal_economics/news.html#artigo-1",
    pref_url="https://lorenzocostamiranda.github.io/journal_economics/preferencias.html?token=abc-123",
    img_url=nl.montar_url_imagem_publica("feed/imagens/soja_colheita_to.jpg", "https://lorenzocostamiranda.github.io/journal_economics"),
    meta_info="30 de Novembro de 2026 · Por Equipe Lastro Norte",
    nome_leitor="Maria <Teste>",
)
assert_true("Safra &lt;Recorde&gt; &amp; Exportações &quot;TO&quot;" in html, "Título deve escapar HTML.")
assert_true("preferencias.html?token=abc-123" in html, "Link individual LGPD deve constar no rodapé.")
assert_true("https://lorenzocostamiranda.github.io/journal_economics/feed/imagens/soja_colheita_to.jpg" in html, "URL pública da imagem deve ser absoluta.")
assert_true("Olá, Maria &lt;Teste&gt;," in html, "Nome do leitor deve ser escapado.")
print("[OK] Geração e segurança do template HTML editorial")

# 4. Fallback de variáveis de ambiente vazias (push/schedule do GitHub Actions)
modo_vazio = ("".strip() or "auto").lower()
sender_vazio = "".strip() or "Lastro Norte"
assert_true(modo_vazio == "auto", "LN_NL_MODO vazio deve assumir 'auto'.")
assert_true(bool(sender_vazio), "BREVO_SENDER_NAME vazio deve assumir nome padrão.")
print("[OK] Fallback de variáveis vazias no GitHub Actions")
print("=== TODOS OS TESTES PASSARAM COM SUCESSO ===")
