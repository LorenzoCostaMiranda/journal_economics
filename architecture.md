# Arquitetura Completa do Ecossistema **Lastro Norte** (`architecture.md`)

> **Última atualização:** 14/12/2026 (Sincronização integral pré-formatação)
> **Repositório GitHub:** `https://github.com/LorenzoCostaMiranda/journal_economics.git` (branch `main`)
> **Portal Web (GitHub Pages):** `https://lorenzocostamiranda.github.io/journal_economics/`

---

## 1. Visão Sistêmica e Fluxo de Dados

O **Lastro Norte** combina coleta estatística automatizada (R), portal estático multi-painéis (Quarto + ECharts/Plotly + JS), CMS visual privado com Analytics (`Studio`), banco privado + telemetria (Supabase), mensageria dupla (Newsletter via Brevo + Informativo Diário no Telegram) e um motor editorial de boletins executivos (`FLASH`, `ZOOM`, `FORECAST / ForecasTO`).

```mermaid
flowchart TB
    subgraph SOURCES["Fontes Oficiais & Mercado"]
        API["IBGE SIDRA · CONAB · Comex Stat<br/>INPE Queimadas · Open-Meteo · BCB"]
        MKT["Yahoo Finance · AwesomeAPI"]
        MAN["SEPLAN PIB · SEFAZ · CAGED/RAIS · CNPJ"]
    end

    subgraph PIPELINE["Pipeline R + Quarto + GitHub Actions"]
        R_ETL["scripts/portal/atualizar_sistema_completo.R<br/>scripts/extracao/*.R"]
        R_BOT["scripts/informativo_diario/<br/>gerar_informativo.R · enviar_canais.R"]
        R_BOL_OLD["scripts/boletins/compilar_boletins_ln.R<br/>(Produção 16:9 LaTeX atual)"]
        R_BOL_NEW["scripts/boletins/compilar_boletim_design.R<br/>(Novo 9:16 Edge Headless + magick)"]
        QUARTO["Quarto Build + scripts/portal/otimizar_build_portal.R<br/>assets/shared_libs/ · HTML estático"]
    end

    subgraph PORTAL["GitHub Pages (Público)"]
        WEB["index.html · agro.html · news.html<br/>boletins.html · preferencias.html · assinantes.html"]
        FEED["feed/publicacoes.json · ln_feed_renderer.js<br/>(11 Layouts intercambiáveis)"]
        CAT30["boletins/catalogo_30_layouts.html<br/>boletins/prototipos/ (Free & Full)"]
    end

    subgraph PRIVATE["Plataforma Privada & Mensageria"]
        STUDIO["studio/ + analytics/<br/>(Token único Equipe + GitHub PAT)"]
        SUPA["Supabase PostgreSQL (RLS)<br/>subscribers · page_events · download_events · email_dispatches"]
        BREVO["Brevo REST API<br/>(scripts/newsletter/disparar_newsletter.py)"]
        TG["Canal/Bot Telegram<br/>(06h40 BRT · 1x/dia)"]
    end

    API & MKT & MAN --> R_ETL
    R_ETL --> QUARTO --> WEB
    R_ETL --> R_BOL_OLD --> WEB
    R_BOL_NEW --> CAT30
    R_BOT --> TG
    WEB <--> FEED
    WEB -->|"Telemetria + Opt-in E-mail"| SUPA
    STUDIO <-->|"GitHub REST API / Local R httpuv"| FEED
    STUDIO <-->|"RPC validada por SHA-256"| SUPA
    FEED & R_BOL_OLD -->|"Push Trigger (newsletter_dispatch.yml)"| BREVO
    SUPA -->|"Lista assinantes ativos"| BREVO
```

---

## 2. Inventário Completo de Diretórios e Arquivos (`F:\Program Files\journal_economics`)

### Raiz do Repositório
- **`.gitignore`** — Ignora temporários do R/LaTeX, `boletins/build_design_tmp/`, `informativo_diario.pdf`, `dados/tmp_microdados/` e `dados/ultimo_render.log`.
- **`GEMINI.md`** — Memória persistente e regras do projeto carregadas automaticamente pelo Antigravity.
- **`architecture.md`** — Este mapa técnico completo.
- **`transcript.jsonl`** — Registro sanitizado (sem tokens/segredos) das solicitações do usuário, checkpoints técnicos e respostas finais.
- **`README.md`** — Visão geral rápida do repositório.
- **`docs/`** — Manuais operacionais e documentação auxiliar (`MANUAL_ATUALIZACAO.md`, `RESTAURACAO_POS_FORMATACAO.md`, `Cronograma_Atualizacao_Lastro_Norte.pdf`).
- **`index.qmd` / `index.html`** — Capa do portal, **Painel Tocantins** (8 abas macroeconômicas estaduais + IPER-TO), resumo executivo e **Banco de Dados Agropecuários** (`#banco-de-dados`).
- **`agro.qmd` / `agro.html`** — **Painel Agropecuário** (9 abas temáticas: Lavouras, Pecuária, Silvicultura/Extração, Comex, Trabalho, Dinâmica Empresarial, Queimadas/Clima, Mercados ao Vivo, **Indicadores Próprios `IPAR-TO`**).
- **`news.qmd` / `news.html`** — **Feed Analítico** público (consome `feed/publicacoes.json` dinamicamente em 2 colunas, com paginação e leitura limpa).
- **`boletins.qmd` / `boletins.html`** — Estante pública atual dos boletins **FLASH**, **ZOOM** e **FORECAST** em `boletins/publicados/`.
- **`preferencias.html`** — Tela pública de gestão/descadastro de e-mail via `manage_token` UUID da Supabase (`?token=...`).
- **`assinantes.html`** — Tela visual demonstrativa (placeholder da fase criativa de design) vinculada aos cliques nas caixas borradas (`Comentário do Analista` e `ForecasTO`) nos novos boletins protótipo.
- **`Abrir_Lastro_Norte_Studio.bat`** — Inicializa o servidor local unificado `scripts/portal/iniciar_studio_local.R` na porta `4321` (`http://127.0.0.1:4321/studio/`, sem necessidade de token).
- **`Gerar_Informativo_Local.bat`** — Roda teste local (`--dry-run --forcar`) do informativo diário do Telegram para conferência.

### Subpastas Principais
1. **`.github/workflows/`** — Automação CI/CD (detalhada na Seção 6).
2. **`assets/`** — Recursos globais compartilhados do site:
   - `ln_platform_config.js` — `supabaseUrl` e `supabaseAnonKey` públicos + flag `enableTelemetryInLocalhost: false`.
   - `ln_platform.js` / `ln_platform.css` — Banner discreto de cadastro por e-mail, rastreador anônimo de página/tempo ativo/dispositivo/downloads via RPC da Supabase.
   - `ln_perf.js` — Otimizador de navegação fluida, prefetch/transição entre páginas e lazy-init de painéis.
   - `ln_mobile.css` / `ln_mobile.js` — Responsividade mobile dos painéis, tabelas e navegação.
   - `autores/` — Retratos oficiais (`lorenzo_costa.jpg`, `tarcisio_iago.jpg`, `gustavo_guimaraes.jpeg`).
   - `shared_libs/` — Bibliotecas Quarto/HTML deduplicadas por `scripts/portal/otimizar_build_portal.R` para reduzir tamanho do repo e acelerar carregamento.
3. **`feed/`** — Motor editorial dinâmico do Feed:
   - `publicacoes.json` e `rascunhos.json` — Fonte única da verdade para matérias.
   - `ln_feed_renderer.js` & `ln_feed_styles.css` — Grid de 12 colunas (`.ln-col-3`..`.ln-col-12`), **11 layouts (`01–10` revista + `11 Padrão Jornal`)**, 9 temas oficiais e 7 presets de autoria.
   - `imagens/` — Acervo fotográfico do agro tocantinense e imagens enviadas via Studio (`soja_colheita_to.jpg`, `pecuaria_bovinos_to.jpg`, etc.).
   - `layouts_exemplos/` — `CATALOGO_11_LAYOUTS.html` + `layout_01..11_exemplo.html`.
4. **`studio/` & `analytics/`** — Ambiente privado unificado da equipe:
   - `studio/index.html`, `studio/studio_app.js`, `studio/studio_storage.js`, `studio/studio.css`, `studio/GUIA_STUDIO_EQUIPE.md` — Editor estilo Word + arraste horizontal/vertical + Chart.js + mini tabelas + gerenciador de feeds + aba `3. Audiência & Analytics`.
   - `analytics/analytics_app.js`, `analytics/analytics.css` — Dashboard consumindo RPC `get_analytics_dashboard` validada por hash SHA-256 do token em `admin_settings`, com botão de **zerar/filtrar métricas**.
5. **`supabase/`** — `schema_ln_platform.sql`:
   - Tabelas (RLS ativo bloqueando leitura pública direta): `subscribers`, `page_events`, `download_events`, `email_dispatches`, `admin_settings`.
   - Validação admin via SHA-256 (`analytics_token_sha256` em `admin_settings`, permitindo usar o **mesmo token do GitHub PAT** da equipe).
6. **`boletins/`** — Dividido em produção atual e novo sistema editorial:
   - `publicados/` — PDFs `16:9` atualmente ligados em `boletins.html`.
   - `textos_equipe/` — Textos editáveis `.txt` (`flash_conjuntura_agro.txt`, `zoom_estrutura_agro.txt`, `forecast_cenarios_agro.txt`).
   - `design_system/` — **Novo Design System 9:16:**
     - `ln_boletim_tokens.css` (paleta Lastro Norte + acentos `FLASH`, `ZOOM`, `FORECAST/ForecasTO`, `@page { size: 5.625in 10in; margin: 0; }`).
     - `ln_boletim_components.css` (caixas claro/escuro, `Action Titles`, `Como ler`, **`COMENTÁRIO DO ANALISTA`**, **`PREVISÃO ESTATÍSTICA · ForecasTO`**).
     - `ln_boletim_layouts_30.css` (variações estruturais específicas).
     - `ln_boletim_engine.js` (catálogo `CATALOG_30`, gráficos SVG limpos, *fan charts* 50%/95% estilo Bank of England/Economist, renderizador de 4 lâminas por layout + edições protótipo completas).
     - `blur_assets/` — 5 PNGs sintéticos gerados por `magick` + `ragg` (`blur_analyst_light.png`, `blur_analyst_dark.png`, `blur_forecasto_cone.png`, `blur_forecasto_bars.png`, `blur_table_rows.png`) contendo **zero dados reais**.
   - `catalogo_30_layouts.html` — Vitrine interativa dos **30 layouts (`F01–F10`, `Z01–Z10`, `FC01–FC10`)** com alternância ao vivo entre **Visão Gratuita** e **Visão Assinante**.
   - `prototipos/` — Os **5 PDFs protótipo de alta fidelidade**:
     - `FLASH_Prototipo_01_GRATUITO.pdf` (9 págs, 2 caixas borradas no final, 3 links `/URI` ativos)
     - `FLASH_Prototipo_01_ASSINANTE.pdf` (9 págs, 100% aberta)
     - `ZOOM_Prototipo_01_GRATUITO.pdf` (18 págs, 3 momentos borrados inline [início/meio/fim] + ranking parcial, 6 links `/URI` ativos)
     - `ZOOM_Prototipo_01_ASSINANTE.pdf` (18 págs, 100% aberta)
     - `FORECAST_ForecasTO_Prototipo_01_ASSINANTE.pdf` (14 págs, zero borrões, todas as projeções `ForecasTO`)
7. **`scripts/`** — Automação R & Python organizada por função:
   - **`scripts/extracao/`** — ETL e indicadores: `atualizar_dados.R`, `atualizar_ipar_to.R`, `atualizar_mercados_json.R`, `dessazonalizacao_pib.R`, `extrair_agro_to.R`, `extrair_arrecadacao_to.R`, `extrair_banco_pesquisas_agro.R`, `extrair_cnpj_to.R`, `extrair_novo_caged.R`, `extrair_painel_agro_dados.R`, `extrair_rais.R`, `utils_debug_log.R`.
   - **`scripts/portal/`** — Build e serviços do portal: `atualizar_sistema_completo.R`, `gerar_painel_agro_qmd.R`, `gerar_publicacoes_banco_agro.R`, `otimizar_build_portal.R`, `iniciar_studio_local.R`, `render_site.ps1`.
   - **`scripts/boletins/`** — Motor e compilação de boletins: `compilar_boletins_ln.R` (produção LaTeX `16:9`), `compilar_boletim_design.R` (protótipo `9:16` Edge Headless), `gerar_blur_assets_seguros.R`, `gerar_payload_flash.R`, `motor_analises_flash.R`, `motor_x13_boletins.R`.
   - **`scripts/informativo_diario/`** — Pipeline do bot Telegram (`coleta_mercados.R`, `config_ativos.R`, `gerar_informativo.R`, `enviar_canais.R`, guias e testes).
   - **`scripts/newsletter/`** — `disparar_newsletter.py`, `test_newsletter.py` (Python stdlib, consulta Supabase REST + envia HTML editorial via Brevo API + `email_dispatches`) e `GUIA_CONFIGURACAO_SUPABASE_BREVO.md`.
   - **`scripts/_legado/`** — Arquivos e scripts legados preservados para referência (`compilar_feed_ln.R`, `migrar_feed_para_json.R`, `disparar_newsletter.R`, `test_newsletter.R` e `feed_postagens_txt/`).
8. **`dados/` & `banco_dados/` & `templates_dados/`** — Caches `.rds`, `.json`, `.geojson`, planilhas `.xlsx`, relatórios `.pdf` do Banco de Dados Agropecuários e controle `registro_atualizacoes.{rds,json}` (sinalizador `"!"` de 7 dias).

---

## 3. Detalhes Críticos de Segurança & Paywall `ForecasTO`

1. **Newsletter & Analytics (Produção):**
   - `assets/ln_platform_config.js` contém apenas `supabaseUrl` e `supabaseAnonKey` (públicos por design; RLS bloqueia leitura de `subscribers`, `page_events`, `download_events`, `admin_settings`).
   - Leituras no Analytics passam por RPC PostgreSQL comparando o SHA-256 do token informado pelo usuário com `admin_settings.analytics_token_sha256`.
2. **Boletins com Borrão (Anti-Extração):**
   - **Nunca** aplicar blur CSS sobre texto/dados reais em PDF único (copiável via `Ctrl+C`, `pdftotext`, PyMuPDF).
   - Em modo `GRATUITO`, `compilar_boletim_design.R` omite do DOM qualquer texto secreto após a frase-gancho e omite as séries futuras do `ForecasTO`, inserindo no lugar imagens PNG pré-borradas de texto/curva fictícios (`blur_assets/*.png`) envoltas em `<a href="https://lorenzocostamiranda.github.io/journal_economics/assinantes.html?...">`.
   - Toda compilação gratuita executa verificação automática com `pdftools::pdf_text()` exigindo **0 ocorrências** de dados restritos e ausência de `Lorem ipsum` na camada textual.
   - **Regra futura para entrega paga:** quando o sistema de assinaturas entrar no ar, arquivos `*_ASSINANTE.pdf` e `FORECAST_*.pdf` **não** devem ficar em pastas públicas do GitHub Pages (entregar via Supabase Storage privado com URLs assinadas).

---

## 4. Workflows GitHub Actions e Secrets Necessários

| Workflow (`.github/workflows/`) | Gatilho Principal | Responsabilidade |
| :--- | :--- | :--- |
| **`atualizar_cotacoes_rapido.yml`** | Seg–Sex `10h15, 13h, 16h30, 18h15 BRT` + manual | Atualiza cotações JSON em ~15s (`atualizar_mercados_json.R`, `extrair_painel_agro_dados.R --only-mercados`). |
| **`atualizar_portal.yml`** | Diário `10h, 14h, 18h BRT` + push em `.qmd`/scripts + manual | Roda pipeline R completo, renderiza Quarto (`index`, `agro`, `news`, `boletins`), otimiza `shared_libs/` e publica no GitHub Pages. |
| **`informativo_diario.yml`** | Seg–Sex `06h40 BRT` (`40 9 * * 1-5` UTC + `cron-job.org` / manual) | Gera e envia o informativo diário 1×/dia no Telegram com variações diárias e referências mensais nos índices macro (ex.: `out/26`). |
| **`newsletter_dispatch.yml`** | Push em `feed/publicacoes.json` ou `boletins/publicados/{FLASH,ZOOM}_*.pdf` + 3×/dia (`welcome`) | Envia e-mails via Brevo respeitando preferências e anti-duplicação (`email_dispatches`). Usa fila `concurrency` para não perder publicações simultâneas. |

**Secrets configurados no GitHub (`Settings → Secrets and variables → Actions`):**
- `SUPABASE_URL`
- `SUPABASE_SERVICE_ROLE_KEY`
- `BREVO_API_KEY`
- `BREVO_SENDER_EMAIL`
- `BREVO_SENDER_NAME` *(valor: `Lastro Norte`)*
- Secrets do bot Telegram (`TELEGRAM_BOT_TOKEN`, `TELEGRAM_CHAT_ID`, conforme `scripts/informativo_diario/GUIA_CONFIGURACAO_TELEGRAM.md`)

*(Estes Secrets já ficam salvos nos servidores do GitHub e **não** se perdem ao formatar o Windows.)*
