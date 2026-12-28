# GEMINI.md — Memória Persistente e Diretrizes do Projeto **Lastro Norte**

> **Leia-me primeiro (Agente Antigravity):** Este arquivo define o contexto completo, as decisões acumuladas, as preferências do proprietário (**Lorenzo Costa**) e o estágio exato do ecossistema **Lastro Norte** até **14/12/2026**. Para arquitetura técnica completa consulte [`architecture.md`](architecture.md); para histórico turn-a-turn sanitizado consulte [`transcript.jsonl`](transcript.jsonl); para ambiente recém-formatado consulte [`docs/RESTAURACAO_POS_FORMATACAO.md`](docs/RESTAURACAO_POS_FORMATACAO.md).

---

## 1. Identidade, Marca e Idioma

- **Nome oficial:** **Lastro Norte** *(Inteligência Agropecuária & Econômica — Tocantins)*.
- **Monograma / Sigla visual:** `LN`.
- **Produto preditivo exclusivo:** **`ForecasTO`** (projeções estatísticas com bandas de incerteza para analistas de financiamento, projetistas, cooperativas e investidores).
- **Regra absoluta de rebrand:** O nome provisório antigo **`JET` (`Jornal Econômico do Tocantins`) foi 100% aposentado em 13/12/2026**. **NUNCA** reintroduza `JET`, `jet_*`, logo do JET ou referências antigas em arquivos, textos, PDFs, e-mails ou código.
- **Repositório & Site Público:**
  - GitHub: `https://github.com/LorenzoCostaMiranda/journal_economics` (branch `main`, raiz local atual: `F:\Program Files\journal_economics`).
  - Portal publicado (GitHub Pages): `https://lorenzocostamiranda.github.io/journal_economics/`.
- **Idioma & Tom:** Sempre responder em **português brasileiro claro, direto e didático**. Lorenzo lidera a visão econômica, editorial e de produto — ao orientar passos manuais (GitHub, Brevo, Supabase, Windows), forneça caminhos exatos de menus/botões sem presumir familiaridade com infra.

---

## 2. Corpo Técnico e Presets de Autoria

Opções oficiais disponíveis no `Lastro Norte Studio` (`feed/ln_feed_renderer.js`):
1. `Lorenzo Costa` *(Graduado em Economia / Inteligência de dados, séries temporais, econometria)*
2. `Tarcisio Iago` *(Economista / Análise conjuntural regional, comex, trabalho e empresas)*
3. `Gustavo Guimarães` *(Graduado em Direito / Análise institucional)*
4. `Lorenzo Costa & Tarcisio Iago`
5. `Lorenzo Costa & Gustavo Guimarães`
6. `Gustavo Guimarães & Tarcisio Iago`
7. `Equipe Econômica Lastro Norte`

Fotos da equipe em `assets/autores/`.

---

## 3. O Que Lorenzo QUER vs. O Que NÃO QUER (Preferências Consolidadas)

### O que SEMPRE priorizar (SIM)
- **Baixa carga cognitiva e cara de "apresentação editorial / revista digital"** nos boletins (`FLASH`, `ZOOM`, `FORECAST`): fonte grande e confortável, muito respiro, fotos marcantes do agro tocantinense, títulos-tese (*Action Titles*), alternância claro (`#FAF8F5`) e escuro (`#0F2537`/`#0B3948`/`#091926`), tradução prática para leitores leigos junto ao rigor técnico (*"Como ler este número"*, *"Na prática"*).
- **Variedade visual rotativa:** **11 layouts** no Feed (`01–10` revista + `11 Padrão Jornal`) e **30 layouts** nos Boletins (`F01–F10` FLASH, `Z01–Z10` ZOOM, `FC01–FC10` FORECAST).
- **Conversão orgânica com caixas borradas inline (`Comentário do Analista` + `ForecasTO`):**
  - **FLASH (gratuito):** 2 caixas borradas no **final** (1 de `Comentário do Analista` + 1 de `Previsão Estatística — ForecasTO`).
  - **ZOOM (gratuito):** ao menos **3 momentos borrados** ao longo da edição (**início**, **meio** e **final**).
  - **FORECAST (`ForecasTO`):** produto **100% para assinantes** reunindo todas as projeções estatísticas completas (**zero borrões**).
  - **Regra de ouro das caixas borradas:** **NUNCA** isolar o borrão em uma página vazia (o leitor pula). O trecho visível inicial continua naturalmente o tema da página, corta no ponto de curiosidade, traz pílula **`🔒 Exclusivo para assinantes`** clicável até `assinantes.html`.
- **Segurança real nos PDFs gratuitos (Arquitetura Dupla):** Gerar **2 PDFs separados** (`*_GRATUITO.pdf` e `*_ASSINANTE.pdf`). O PDF gratuito **nunca** pode conter o texto ou os números secretos por baixo de camada de blur — a área censurada deve usar **PNG borrado sintético** (`magick` + texto/curva fictícia), auditado via `pdftotext`. No futuro, os `*_ASSINANTE.pdf` e `FORECAST` ficarão fora da pasta pública do GitHub (em storage privado com URL assinada).
- **Identidade visual oficial:** `Newsreader` (serif editorial) + `Plus Jakarta Sans` (dados/UI), Azul-Marinho (`#0F2537`), Azul-Petróleo (`#0B3948`), Papel Quente (`#FAF8F5`), Dourado (`#C8942B` / `#E5B34C`), Ciano estatístico (`#22D3EE` no `ForecasTO`).
- **Experiência fluida e sem atrito:**
  - Cadastro de e-mail para newsletter deve ser **opcional e discreto** (jamais pop-ups agressivos).
  - Studio de publicação e Painel Analytics **unificados em `/studio/`** atrás de **um único Token da Equipe** (sem múltiplos logins).
  - Telemetria e métricas **100% reais** (Supabase) — **zero dados simulados/fictícios** inflando números.
  - Navegação rápida entre abas (`assets/ln_perf.js`, `shared_libs/`).
  - No Informativo Telegram (**1×/dia às `06h40` BRT**, seg–sex, variações sempre diárias vs. edição anterior; contador reiniciado para Nº 001 em 16/12/2026), índices como IPCA, INPC, IGP-M devem exibir **mês de referência** (ex.: `out/26`), e atenção à defasagem de cotações D-1 do Yahoo Finance quando aplicável.
  - Documentos internos compartilhados com equipe sem logo provisório quando solicitado (como feito no fluxograma do bot).

### O que EVITAR terminantemente (NÃO)
- **NÃO** transformar Boletins ou Feed em "despejo de planilhas/tabelas extensas": dados brutos em `.xlsx`, `.pdf` e `.rds` já pertencem à aba **Banco de Dados**.
- **NÃO** usar o nome antigo `JET` nem recriar fluxos dependentes de `.txt` rígido para o Feed (o Feed é 100% JSON em `feed/publicacoes.json`).
- **NÃO** commitar senhas, tokens (GitHub PAT, chaves API da Brevo, `service_role`, tokens de Telegram) ou alterar workflows sem checar conflitos de concorrência.
- **NÃO** duplicar cards ou informações (como ocorreu no card de lavouras) e **NÃO** deixar o Painel Tocantins abrir "achatado" na primeira carga (já corrigido via `resize`/render ativo — preservar!).
- **NÃO** sobrescrever `boletins/publicados/` sem aprovação quando o trabalho estiver em fase de protótipo/design.

---

## 4. Mapa Rápido do Ecossistema

| Módulo | Caminhos-Chave | Observações Operacionais |
| :--- | :--- | :--- |
| **Portal Público (Quarto)** | `index.qmd`, `agro.qmd`, `news.qmd`, `boletins.qmd`, `preferencias.html`, `assinantes.html` | Render via Quarto + `scripts/portal/otimizar_build_portal.R` (`shared_libs/`). |
| **Plataforma & Mobile JS/CSS** | `assets/ln_platform_config.js`, `assets/ln_platform.js`, `assets/ln_platform.css`, `assets/ln_mobile.*`, `assets/ln_perf.js` | Telemetria real (visitas, tempo ativo, device mobile/desktop, downloads) + opt-in e-mail na Supabase. |
| **Feed + 11 Layouts** | `feed/publicacoes.json`, `feed/rascunhos.json`, `feed/ln_feed_renderer.js`, `feed/ln_feed_styles.css`, `feed/imagens/` | Motor WYSIWYG compartilhado entre `news.html` e `/studio/`. |
| **Studio & Analytics Unificados** | `studio/index.html`, `studio/studio_app.js`, `studio/studio_storage.js`, `analytics/analytics_app.js`, `Abrir_Lastro_Norte_Studio.bat` | Local (`127.0.0.1:4321`, sem token) ou Online (`/studio/`, usa PAT + hash SHA-256 em `admin_settings`). |
| **Newsletter Brevo + Supabase** | `supabase/schema_ln_platform.sql`, `scripts/newsletter/disparar_newsletter.py`, `.github/workflows/newsletter_dispatch.yml` | Dispara ao publicar feed ou boletins gratuitos FLASH/ZOOM (ignora FORECAST pago). Fila sequencial (`concurrency`) evita perda em envios simultâneos. |
| **Bot Telegram Diário** | `scripts/informativo_diario/` (`coleta_mercados.R`, `config_ativos.R`, `gerar_informativo.R`, `enviar_canais.R`), `.github/workflows/informativo_diario.yml` | Roda 1×/dia às `06h40` BRT (seg–sex). Possui `Gerar_Informativo_Local.bat` para teste dry-run local. |
| **Boletins Atuais (Prod `16:9`)** | `scripts/boletins/compilar_boletins_ln.R`, `boletins/publicados/`, `boletins/textos_equipe/` | Pipeline R + LaTeX atual em produção na aba `Boletins`. |
| **Novo Design Boletins (30 Layouts + ForecasTO)** | `boletins/design_system/`, `boletins/catalogo_30_layouts.html`, `boletins/prototipos/`, `scripts/boletins/compilar_boletim_design.R`, `scripts/boletins/gerar_blur_assets_seguros.R` | **Fase criativa recém-concluída:** HTML/CSS 9:16 + SVG + Edge Headless + PNGs borrados `magick` + 5 PDFs protótipo. |

---

## 5. Estágio Atual do Projeto (Checkpoint 14/12/2026 — Pré-Formatação)

1. **Concluído e em Produção:**
   - Rebrand completo para **Lastro Norte** em todo portal, scripts, SQL, Brevo e GitHub.
   - Portal analítico rápido (`index.html`, `agro.html`, `news.html`, `boletins.html`), **Painel Tocantins** + **Painel Agropecuário** (`IPAR-TO` / `IPER-TO` + sinalizador `"!"` de 7 dias em `dados/registro_atualizacoes.*`).
   - **Studio + Analytics unificados** + **Newsletter Brevo** + **Supabase** funcionando em produção.
   - **Bot Telegram Diário** operacional com períodos de referência (`out/26`).
2. **Recém-Construído (Pronto para Revisão de Design):**
   - Design System editorial vertical `9:16` dos **30 layouts** (`F01–F10`, `Z01–Z10`, `FC01–FC10`), catálogo interativo (`boletins/catalogo_30_layouts.html`), 5 PDFs protótipo (`boletins/prototipos/`) e tela demonstrativa `assinantes.html`.
3. **Próximos Passos Planejados (Retomar após formatação):**
   - **Etapa seguinte imediata:** Lorenzo revisar os 5 PDFs protótipo e os 30 layouts com a equipe → ajustar detalhes criativos → conectar os scripts de produção real (`dados/`, `banco_dados/`, `boletins/textos_equipe/`) ao novo motor `HTML/CSS + Edge Headless` para substituir `boletins/publicados/` na aba `Boletins`.
   - **Etapa posterior (Assinaturas & Paywall Real):** Implementar autenticação/assinatura em `assinantes.html` + Supabase Auth/planos (`plan_tier = 'paid'`) + hospedagem privada de `*_ASSINANTE.pdf` e `FORECAST` fora do GitHub Pages público (ex.: bucket privado Supabase Storage com signed URLs).
   - **Melhoria pendente já discutida anteriormente:** Avaliar substituição/complementação de fontes com defasagem D-1 do Yahoo Finance por fonte intradia mais fresca quando aplicável.

---

## 6. Instrução de Inicialização para Novo Agente Pós-Formatação

Ao iniciar qualquer conversa após a formatação do PC:
1. Confirme que você leu este `GEMINI.md` e está 100% contextualizado no projeto **Lastro Norte** e no estágio de **14/12/2026** (fase de design dos 30 layouts/ForecasTO concluída e sincronizada no GitHub).
2. Leia `architecture.md` sob demanda quando for alterar scripts R, workflows, Supabase, Studio ou o compilador de boletins.
3. Consulte `transcript.jsonl` se precisar verificar decisões ou pedidos históricos exatos do Lorenzo (há 211 entradas reais do usuário preservadas sem segredos).
4. Nunca altere `boletins/publicados/` nem `supabase/schema_ln_platform.sql` sem validar impacto em produção.

---

## 7. Checkpoint Concluído em 28/12/2026 (Pré-ZOOM & Studio Boletins)

1. **Concluído e sincronizado no GitHub:**
   - **7 Boletins FLASH permanentes finalizados (`14/14` Edge DOM QA + `0` vazamentos `pdftotext`):** `LSPA`, `ABATE`, `PTL`, `POG`, `CONAB`, `COMEX` (5 págs.) e `CNPJs / Novo CAGED` (`Mercado de Trabalho`, 7 págs.), todos com páginas alternadas a partir da capa branca (`P1 branca / P2 creme...`), títulos com temporalidade padronizada e `(ajuste sazonal)` unificado.
   - **Capas atualizadas:** imagem realística de confinamento da PPM (`boletins/prototipos/capa_ppm_confinamento_to.jpg` e `feed/imagens/ppm_confinamento_to.jpg`) com poeira à frente do trator e gado atrás da cerca, mais tomada aérea para `Mercado de Trabalho` (`feed/imagens/mercado_trabalho_agro_to.jpg`).
   - **Refatoração do Portal & Repositório:** UI unificada (navbar, Feed em 2 colunas, Boletins limpo, Banco de Dados 3 colunas, ícones discretos e ticker ajustado no Painel Agro) e reorganização dos scripts em `scripts/boletins/`, `scripts/extracao/`, `scripts/portal/` e `scripts/_legado/`.
2. **Próximas Frentes Planejadas:**
   - Iniciar os **Boletins ZOOM** (incluindo `PPM` com `capa_ppm_confinamento_to.jpg`).
   - Detalhar e construir a aba de **Boletins no Studio** + fechar metodologia definitiva de dessazonalização/modelos do **`ForecasTO`**.
   - Decidir futuramente se mantém `feed/imagens/pecuaria_bovinos_to.jpg` ou gera nova capa para o `FLASH ABATE`.
