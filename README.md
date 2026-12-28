# Lastro Norte — Arquitetura Completa do Portal, Painéis e Redação

Este repositório reúne **todo o ecossistema** do **Lastro Norte** em uma pasta única e organizada (`F:\Program Files\journal_economics`), combinando **pipeline estatístico em R**, **portal público estático (Quarto + HTML/CSS/JS)**, **indicadores próprios (IPAR-TO / IPER-TO)**, **boletins editoriais em LaTeX `16:9`** e um **CMS visual privado para a equipe (`Lastro Norte Studio`)**.

---

## 1. Visão Geral dos Módulos (Como Tudo Foi Construído)

O projeto foi desenhado em **cinco camadas desacopladas**, permitindo que pesquisadores e redatores atualizem dados, gráficos, boletins e reportagens sem precisar editar HTML ou código de layout manualmente:

| Camada | Público? | O que faz e como funciona | Principais Arquivos |
| :--- | :--- | :--- | :--- |
| **1. Pipeline Estatístico & Banco de Dados (R)** | Não (backend local/CI) | Coleta, limpa, transforma e dessazonaliza séries do IBGE, CONAB, Comex Stat, INPE/BDQueimadas, Novo CAGED e BCB/SGS; calcula o **IPAR-TO** (e índices regionais); salva `.rds` e `.csv` padronizados. | `scripts/extracao/atualizar_dados.R`, `scripts/extracao/extrair_*.R`, `scripts/extracao/atualizar_ipar_to.R`, `banco_dados/` |
| **2. Portal Público & Painéis Analíticos (Quarto + ECharts/Plotly)** | Sim | Páginas públicas compiladas em HTML estático: **Painel Tocantins** (`index.html`), **Painel Agropecuário** (`agro.html`), **Feed de Análise** (`news.html`) e **Estante de Boletins** (`boletins.html`). | `index.qmd`, `agro.qmd`, `news.qmd`, `boletins.qmd`, `_quarto.yml`, `styles.css` |
| **3. Motor Único de Feed JSON + 11 Layouts** | Compartilhado | Em vez de textos soltos em `.txt`, toda reportagem do Feed é um objeto estruturado em JSON com blocos flexíveis em grid de **12 colunas**. O mesmo motor JS/CSS renderiza o post fielmente no site público e dentro do Editor da equipe. | `feed/publicacoes.json`, `feed/rascunhos.json`, `feed/ln_feed_renderer.js`, `feed/ln_feed_styles.css`, `feed/imagens/` |
| **4. Lastro Norte Studio (CMS Visual Privado da Equipe)** | Restrito (`/studio/`) | Editor visual estilo Word + diagramador livre (**Layout 01** ao **Layout 11 — Padrão Jornal**, redimensionamento **horizontal 3–12 colunas** e **vertical** por arraste, upload de fotos, construtor de gráficos e mini tabelas sem código) + **Gerenciador de Feeds** com filtros avançados. **Sem links nos menus públicos.** | `studio/index.html`, `studio/studio_app.js`, `studio/studio_storage.js`, `studio/studio.css`, `scripts/portal/iniciar_studio_local.R`, `Abrir_Lastro_Norte_Studio.bat` |
| **5. Boletins Executivos `16:9` (R + LaTeX)** | Público (PDFs) | Lê dados atualizados + textos curtos da equipe (`boletins/textos_equipe/*.txt`), gera gráficos vetoriais e compila via `pdflatex` os PDFs widescreen **`FLASH`**, **`ZOOM`** e **`FORECAST`**. | `scripts/boletins/compilar_boletins_ln.R`, `boletins/publicados/`, `boletins/textos_equipe/` |

---

## 2. Como Cada Parte Funciona por Dentro

### 2.1. Pipeline de Dados, Painel Tocantins e Painel Agropecuário
- **Coleta e padronização (`scripts/extracao/atualizar_dados.R`, `scripts/extracao/extrair_*.R`):** scripts em R consultam APIs oficiais e salvam datasets intermediários em `dados/` e `banco_dados/rds/` + `banco_dados/csv/`.
- **IPAR-TO (*Indicador de Produção Agropecuária Regional do Tocantins*):** calculado em módulo próprio (`Indicadores Próprios`), ponderando **Lavouras**, **Pecuária** e **Silvicultura/Extração Vegetal** tanto na série **original** quanto na **dessazonalizada (`sa`)**, com desagregação regional, notas metodológicas (versão simplificada para leitura rápida e versão técnica detalhada) e planilhas auditadas para o trabalho.
- **Renderização Quarto (`index.qmd` e `agro.qmd`):**
  - `index.qmd` gera o **Painel Tocantins** (macroeconomia estadual, indicadores e gráficos interativos) com escopo visual isolado para impedir sobreposição de CSS com as abas do Painel Agropecuário.
  - `agro.qmd` gera o **Painel Agropecuário**, integrando produção agrícola, pecuária, comércio exterior, queimadas, mercado de trabalho rural e a aba **Indicadores Próprios (IPAR-TO)**.
- **Automação contínua (`.github/workflows/`):** o workflow `atualizar_journal.yml` executa a atualização de dados/renderização no GitHub Actions (e publica no GitHub Pages), enquanto atualizações manuais locais podem ser compiladas com Quarto e enviadas via `git push`.

### 2.2. Motor Modular do Feed JSON (`feed/`)
Anteriormente, o Feed dependia de arquivos `.txt` rígidos compilados em HTML estático (preservados em `scripts/_legado/`). Isso foi substituído por uma arquitetura orientada a dados em **`feed\`**:

1. **`feed/publicacoes.json`:** armazena todas as matérias publicadas (ordenadas por data e metadados).
2. **`feed/rascunhos.json`:** armazena matérias em elaboração salvas no Studio para retomada posterior.
3. **`feed/ln_feed_renderer.js` e `feed/ln_feed_styles.css`:** motor único de renderização usado em **dois lugares**:
   - Na página pública **`news.html`** (que busca `feed/publicacoes.json` dinamicamente, exibe o filtro pelos **9 temas obrigatórios** — *Lavouras*, *Pecuária*, *Silvicultura e Extração Vegetal*, *Comércio Exterior*, *Mercado de Trabalho*, *Dinâmica Empresarial*, *Clima e Queimadas*, *Indicadores Próprios* e *Macroeconomia Tocantins* — e renderiza cada card/artigo sem precisar recompilar o Quarto).
   - Dentro do **`Lastro Norte Studio`** (`studio/`), garantindo que o redator veja **exatamente** o mesmo visual que o leitor verá publicado (**WYSIWYG real**).
4. **Omissão automática de elementos vazios:** na leitura pública (`news.html`), qualquer bloco opcional deixado em branco pelo autor (por exemplo, uma imagem extra ou legenda vazia) é ocultado automaticamente; no Studio (`editable: true`), ele permanece visível para preenchimento.
5. **11 Layouts Editáveis:**
   - **Layouts 01 a 10:** combinações editoriais estilo revista e newsletter (hero superior, colunas assimétricas, caixas laterais, KPIs, gráficos + análise, mini tabelas comparativas).
   - **Layout 11 — Padrão Jornal:** layout clássico horizontal de jornal (foto ampla em destaque com crédito discreto `Foto: ...` abaixo, mini parágrafos fluidos, intertítulos em negrito e tags arredondadas em *Assuntos Relacionados*).

---

## 3. Como Funciona o Lastro Norte Studio (`studio/`)

O **Lastro Norte Studio** fica **centralizado dentro deste próprio projeto** em `studio\`, facilitando a organização e compartilhando diretamente `../feed/ln_feed_styles.css`, `../feed/ln_feed_renderer.js` e `../feed/imagens/`.

> **Privacidade na navegação:** Não existe nenhum botão ou link para `/studio/` na barra de navegação pública (`index.html`, `agro.html`, `news.html`, `boletins.html`). Além disso, ao abrir pela web, o Studio exibe uma tela de bloqueio pedindo autenticação de equipe antes de liberar edição ou publicação.

### 3.1. Campos Core Travados + Grid Livre de 12 Colunas (Horizontal & Vertical)
1. **Início em Branco (Layout 01):** todo novo feed começa vazio, sem textos ou imagens preenchidas.
2. **Cabeçalho Core Travado (obrigatório em todos os 11 layouts):** Tema oficial, Data, Autoria, Título, Linha Fina, Foto de Capa e Tags não somem nem quebram ao trocar de layout.
3. **Manipulação Livre de Elementos:**
   - **Reordenar:** alça `⋮⋮` (arrastar e soltar) ou botões `↑` / `↓`.
   - **Redimensionamento Horizontal (Largura):** cada bloco possui uma **alça lateral direita arrastável** (cursor horizontal `↔`, de **`3/12` até `12/12` colunas** no grid CSS `.ln-col-3` .. `.ln-col-12`), mostrando um indicador ao vivo (`Largura: X/12 (Y%)`), além dos botões rápidos (`1/3`, `1/2`, `2/3`, `Total`) e do Inspetor lateral. Isso permite colocar foto + texto, gráfico + tabela ou múltiplas caixas lado a lado na proporção exata desejada.
   - **Redimensionamento Vertical (Altura):** blocos de **Imagem**, **Gráfico**, **KPI** e **Caixa Destacada** possuem alça na **borda inferior** para esticar/encolher a altura diretamente com o mouse.
   - **Edição estilo Word + Ferramentas Visuais:** barra superior com negrito, itálico, sublinhado, alinhamento, listas, links, paleta institucional e desfazer/refazer; construtor de **Gráficos Chart.js** em mini planilha (com rótulos numéricos) e editor de **Mini Tabelas**.
4. **Ambiente 2 — Gerenciador de Feeds:** lista centralizada de publicações e rascunhos com filtros combinados (busca textual, tema, período *De/Até* ou atalhos *Hoje / 7 dias / 30 dias / Este ano*, status, autor e layout), permitindo editar qualquer matéria antiga, duplicar layouts inéditos ou excluir publicações.

### 3.2. Como Funciona a Conexão (Sem Token no Local vs. Token no Modo Online)

O arquivo `studio/studio_storage.js` suporta **dois modos de operação** de forma transparente:

| Modo | Como abrir | Precisa de Token? | Como salva e publica |
| :--- | :--- | :--- | :--- |
| **Modo Local (Computador da Redação)** | Duplo clique em **`Abrir_Lastro_Norte_Studio.bat`** na raiz (abre `http://127.0.0.1:4321/studio/`) | **Não.** Nenhuma chave é pedida ou necessária. | O script **`scripts/portal/iniciar_studio_local.R`** (`httpuv`) detecta `127.0.0.1`, lê/grava direto nos arquivos de `feed\` e, se marcado, executa `git add` + `git commit` + `git push origin main` automaticamente. |
| **Modo Web (Qualquer Computador)** | Acessar **`https://lorenzocostamiranda.github.io/journal_economics/studio/`** | **Sim** (GitHub *Fine-Grained PAT*). | Como páginas estáticas no GitHub Pages não têm servidor próprio, o navegador usa a **GitHub REST API** para ler e enviar commits em `feed/publicacoes.json`, `feed/rascunhos.json` e `feed/imagens/`. |

#### Sobre o Token da Equipe (Por que não existe um token "pronto" no código?)
Por boas práticas e regras de segurança do GitHub, **nunca armazenamos tokens ou senhas dentro dos arquivos do repositório** (o GitHub bloqueia pushes que contenham tokens expostos em código).
Para liberar o **Modo Web** para você e sua equipe:
1. Acesse sua conta do GitHub → **`Settings`** → **`Developer settings`** → **`Personal access tokens`** → **`Fine-grained tokens`** → **`Generate new token`**.
2. Em **Repository access**, selecione **`Only select repositories`** → **`journal_economics`**.
3. Em **Permissions → Repository permissions**, marque **`Contents: Read and write`**.
4. Gere o token (`github_pat_...`), guarde em local seguro e distribua apenas para os membros autorizados da equipe (ou gere um token individual por redator para poder revogar depois).
5. Cole na tela inicial do Studio online — ele ficará salvo somente no `localStorage` do navegador daquele computador.

---

## 4. Estrutura de Pastas de `F:\Program Files\journal_economics`

```text
F:\Program Files\journal_economics\
├── Abrir_Lastro_Norte_Studio.bat       # Atalho 1-clique para iniciar o Studio localmente (sem token)
├── Gerar_Informativo_Local.bat         # Teste local (--dry-run --forcar) do bot informativo Telegram
├── README.md                           # Este documento técnico e explicativo
├── architecture.md                     # Mapa técnico completo do ecossistema
├── GEMINI.md                           # Memória persistente e regras do projeto
├── docs\                               # Manuais operacionais (MANUAL_ATUALIZACAO, RESTAURACAO_POS_FORMATACAO, Cronograma PDF)
├── index.qmd / index.html              # Painel Tocantins + resumo executivo + Banco de Dados
├── agro.qmd / agro.html                # Painel Agropecuário completo + Indicadores Próprios (IPAR-TO)
├── news.qmd / news.html                # Feed de Análise público (consome feed/publicacoes.json)
├── boletins.qmd / boletins.html        # Estante dos boletins executivos 16:9
│
├── studio\                             # Lastro Norte Studio (ambiente privado da equipe; sem link no menu)
│   ├── index.html                      # Interface Editor + Gerenciador + Analytics
│   ├── studio.css                      # Estilos dos ambientes, barras Word e alças de resize
│   ├── studio_app.js                   # Motor do editor, layouts, gráficos, tabelas e resize H/V
│   ├── studio_storage.js               # Persistência híbrida (API local R vs GitHub REST API)
│   └── GUIA_STUDIO_EQUIPE.md           # Guia rápido passo a passo para redatores
│
├── feed\                               # Dados, motor compartilhado e imagens do Feed
│   ├── publicacoes.json                # Matérias publicadas (exibidas em news.html)
│   ├── rascunhos.json                  # Rascunhos em andamento do Studio
│   ├── ln_feed_renderer.js             # Motor compartilhado (Site + Studio) com 11 layouts
│   ├── ln_feed_styles.css              # Grid de 12 colunas (.ln-col-3..12) e estilos editoriais
│   └── imagens\                        # Acervo de imagens otimizadas do Feed
│
├── scripts\                            # Automações organizadas por domínio
│   ├── extracao\                       # Pipeline ETL, extração IBGE/CONAB/Comex/CAGED/RAIS/CNPJ e IPAR-TO
│   ├── portal\                         # Orquestrador, geradores HTML/QMD, otimizador shared_libs e Studio local
│   ├── boletins\                       # Compiladores 16:9 e protótipos 9:16 + payloads + X-13
│   ├── informativo_diario\             # Robô diário Telegram + testes
│   ├── newsletter\                     # Disparo Brevo + Supabase (Python)
│   └── _legado\                        # Scripts e .txt antigos arquivados
│
├── banco_dados\                        # Base consolidada (.rds, .xlsx e .pdf) usada nos painéis e boletins
├── dados\                              # Arquivos auxiliares/cache das consultas estatísticas
└── boletins\                           # Textos da equipe, design system, protótipos e PDFs compilados
```

---

## 5. Checklist Rápido de Operação Diária

- **Escrever / diagramar / publicar matéria no Feed:** execute **`Abrir_Lastro_Norte_Studio.bat`** (local, sem token) ou abra `/studio/` online (com token).
- **Atualizar painéis estatísticos e compilar Quarto localmente:** execute `.\scripts\portal\render_site.ps1` na raiz do repositório.
- **Atualizar e compilar Boletins PDF `16:9`:** edite os arquivos em `boletins\textos_equipe\` e execute `Rscript scripts/boletins/compilar_boletins_ln.R`.
