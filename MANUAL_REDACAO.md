# Manual da Redação Editorial, Feed Revista e Boletins (FLASH, ZOOM e FORECAST) — Jornal Econômico do Tocantins (JET)

> **Documento Oficial da Equipe de Economistas e Redação**
> **Diretório do Site Público:** `D:\Journal`
> **Ambiente Privado de Redação do Feed (`JET Feed Studio`):** `D:\JET_Feed_Studio`
> **Arquivos de Redação & Dados:**
> - **Aba `Feed` (`news.html`):** gerenciada visualmente pelo **JET Feed Studio** (grava em `D:\Journal\feed\publicacoes.json`, `D:\Journal\feed\rascunhos.json` e `D:\Journal\feed\imagens\`) — **fluxo de arquivos `.txt` para o Feed aposentado!**
> - **Aba `Boletins` (`boletins.html`):** arquivos `.txt` em `D:\Journal\boletins\textos_equipe\` (PDFs `16:9`)

---

## 1. Visão Geral dos Dois Canais Editoriais Separados

A comunicação analítica do **Jornal Econômico do Tocantins (JET)** funciona em **duas abas independentes** no menu superior do portal:

1. **Aba `Feed` (`news.html`)**: Caderno web em formato **revista/jornal de tela ampla**, alimentado diretamente pelo **JET Feed Studio** (ambiente privado separado da equipe, com Editor visual estilo Word, **11 layouts editáveis** — 10 de revista + **Layout 11 Padrão Jornal** — gráficos interativos, mini tabelas, upload de fotos direto do computador, rascunhos e gerenciador avançado).
2. **Aba `Boletins` (`boletins.html`)**: Estante oficial dedicada aos relatórios executivos em **PDF Widescreen `16:9` (Padrão Pezco Economics)**:
   - **`FLASH` (até 10 páginas)**: Conjuntura agropecuária de curto prazo (frequência mensal/trimestral), cobrindo **CONAB**, **LSPA**, **ABATE**, **PTL (Leite)**, **POG (Ovos de Galinha — Tabela 915)** e **Comex Stat (12 meses)**.
   - **`ZOOM` (20+ páginas)**: Radiografia estrutural profunda (frequência anual/estrutural), cobrindo **PAM**, **PPM**, **PEVS**, **Comex Anual**, **RAIS/CAGED Agro** e **CNPJ Rural** nos **139 municípios tocantinenses**.
   - **`FORECAST` (15+ páginas)**: Modelagem estatística e projeções econométricas para 4 anos à frente (**2027–2030**), apresentando gráficos de leque (*fan charts*) e tabelas consolidadas com quatro trajetórias explícitas: **`Realizado`**, **`Referência (Base)`**, **`Otimista`** e **`Pessimista`**.

---

## 2. Como Escrever e Gerenciar no `Feed` pelo JET Feed Studio (Fluxo Visual Sem `.txt`)

A redação do **`Feed`** agora é **100% visual (estilo Word + diagramador modular)** e acontece dentro do **ambiente privado da equipe (`JET Feed Studio`)**, separado do site público.

### 2.1. Como Abrir o JET Feed Studio
- **Localmente no computador da redação (sem token):** dê um duplo clique em **`D:\Journal\Abrir_JET_Feed_Studio.bat`**. O navegador abrirá em `http://127.0.0.1:4321/studio/` conectado diretamente a `D:\Journal`.
- **Online de qualquer computador (com token):** abra o endereço privado **`https://lorenzocostamiranda.github.io/journal_economics/studio/`** (oculto dos menus públicos do site) e informe o Token de Acesso da equipe (Fine-Grained PAT do GitHub com permissão de leitura e escrita em `journal_economics`). Consulte `D:\Journal\studio\GUIA_STUDIO_EQUIPE.md` para instruções de geração única do token.

### 2.2. Ambiente 1 — Studio Editor Visual (Passo a Passo)
1. **Início em Branco (Layout 01):** ao abrir, o editor inicia vazio (sem texto e sem imagem pré-preenchida) no **Layout 01**.
2. **Cabeçalho Core Travado (Obrigatório em Todos os Layouts):**
   - **Tema *(obrigatório)*:** escolha um dos 9 temas padronizados (`Lavouras`, `Pecuária`, `Silvicultura e Extração Vegetal`, `Comércio Exterior`, `Mercado de Trabalho`, `Dinâmica Empresarial`, `Clima e Queimadas`, `Indicadores Próprios (IPAR / ICEX)`, `Macroeconomia Tocantins`).
   - **Data de Publicação**, **Autoria & Cargo**, **Título Principal**, **Linha Fina / Subtítulo**, **Foto de Capa** (upload direto do computador ou escolha do acervo `feed/imagens/`) e **Assuntos Relacionados (tags)**.
3. **Escolha entre os 11 Layouts Editáveis (à direita):**
   - **Layouts `01` a `10`:** modelos em estilo revista/newsletter (catálogo visual disponível em `D:\Journal\feed\layouts_exemplos\CATALOGO_11_LAYOUTS.html`).
   - **Layout `11` — Padrão Jornal:** layout horizontal clássico com foto ampla, legenda/fonte discreta abaixo (`Foto: ...`), mini parágrafos corridos, intertítulos serifados em negrito e tags arredondadas no rodapé.
   - Trocar o layout **preserva todo o conteúdo que você já inseriu** e apenas reorganiza os blocos.
4. **Diagramação Livre & Ferramentas Profissionais (Estilo Word):**
   - **Barra superior estilo Word:** negrito, itálico, sublinhado, listas (`•` / `1.`), alinhamento, cores oficiais JET, inserção de links e desfazer/refazer.
   - **Movimentação & Redimensionamento Horizontal/Vertical:** arraste blocos pela alça `⋮⋮` (ou `↑` / `↓`), **arraste a borda direita** de qualquer bloco para ajustar a largura horizontal de `3/12` a `12/12` colunas (ou use os botões rápidos / Inspetor) colocando elementos lado a lado, e **arraste a borda inferior** para ajustar a altura de fotos, gráficos, KPIs e caixas destacadas.
   - **Paleta `+ Adicionar Elemento`:** adicione a qualquer momento blocos de **Texto**, **Intertítulo**, **Imagem do Computador**, **Caixa Destacada**, **Citação**, **KPI**, **Gráfico Interativo** (sem código, estilo planilhinha), **Mini Tabela**, **Botão CTA** e **Divisor**.
5. **Salvar Rascunho, Pré-visualizar ou Publicar:**
   - **`Salvar Rascunho`**: guarda em `feed/rascunhos.json` para retomar depois.
   - **`Pré-visualizar`**: simula a matéria exatamente como o leitor verá no Desktop e no Celular.
   - **`Publicar no Site Oficial`**: atualiza imediatamente `feed/publicacoes.json` (e fotos em `feed/imagens/`), refletindo direto em `news.html`.

### 2.3. Ambiente 2 — Gerenciador de Feeds
Na aba **`2. Gerenciador de Feeds`** no topo do Studio:
- Filtre por **busca textual**, **Tema**, **Período (De/Até + Hoje, 7 dias, 30 dias, Este ano)**, **Status (Publicado / Rascunho)**, **Autor** e **Layout**.
- Clique em **`Editar no Studio`** para editar matérias antigas publicadas em qualquer data, **`Duplicar`** para copiar como novo rascunho ou **`Excluir`** para remover do site oficial.

---

## 3. Como Escrever e Compilar os 3 Boletins `16:9` (`FLASH`, `ZOOM` e `FORECAST`)

Para evitar que a equipe de redação precise editar código LaTeX complexo, o sistema separa **os textos analíticos da equipe** (em arquivos `.txt` simples na pasta `D:\Journal\boletins\textos_equipe\`) do **motor gráfico e tipográfico** (`D:\Journal\scripts\compilar_boletins_jet.R`).

Quando você roda `Rscript scripts/compilar_boletins_jet.R` seguido de `Rscript scripts/compilar_feed_jet.R`:
- O R lê automaticamente os dados mais recentes de todas as pesquisas em `banco_dados/rds/` e `dados/painel_agro_dados.rds`;
- Gera todos os gráficos vetoriais no padrão **Pezco Economics** (com rótulo numérico direto na ponta final das linhas nos PDFs);
- Lê os textos escritos pela equipe em `boletins/textos_equipe/`;
- Compila os 3 PDFs widescreen `16:9` via `pdflatex` e salva em `D:\Journal\boletins\publicados\`, atualizando automaticamente a estante da aba **`Boletins`** (`boletins.html`).

---

### 3.1. Boletim 1: `FLASH` (Conjuntura de Curto Prazo — Até 10 Páginas)

* **Objetivo editorial:** Leitura rápida e executiva logo após a divulgação de pesquisas mensais ou trimestrais (**CONAB**, **LSPA**, **ABATE**, **PTL**, **POG — Tabela 915** e **Comex Stat 12 meses**).
* **Arquivo onde a equipe escreve:**
  `D:\Journal\boletins\textos_equipe\flash_conjuntura_agro.txt`
* **Estrutura de chaves do arquivo `.txt`:**
  - `EDICAO_MES_ANO:` Mês e ano exibidos na capa e no rodapé de todos os slides (ex.: `Novembro de 2026`).
  - `AUTORES:` Assinatura técnica na capa.
  - `RESUMO_1_TITULO` / `RESUMO_1_TEXTO`, `RESUMO_2_...`, `RESUMO_3_...`: Os 3 blocos numerados do slide `"MENSAGENS PRINCIPAIS."` (Slide 2).
  - `TEMA_FOCO_TITULO` / `TEMA_FOCO_TEXTO`: A coluna vertical azul-petróleo `"TEMA EM FOCO"` à direita do Slide 2.
  - `SLIDE_SAFRA_MANCHETE` e `SLIDE_SAFRA_B1`, `B2`, `B3`: A manchete em caixa alta no topo do slide de Safra (CONAB/LSPA) e os **3 bullets** da caixa inferior `"Análise JET"`.
  - `SLIDE_PECUARIA_MANCHETE` e `SLIDE_PECUARIA_B1`, `B2`, `B3`: Manchete e 3 bullets do slide de Abate Bovino e Leite (PTL).
  - `SLIDE_OVOS_COMEX_MANCHETE` e `SLIDE_OVOS_COMEX_B1`, `B2`, `B3`: Manchete e 3 bullets do slide de Ovos de Galinha (POG) e Comércio Exterior.
* **PDF gerado:** `D:\Journal\boletins\publicados\FLASH_Conjuntura_Agropecuaria_TO.pdf` (9 páginas `16:9`).

---

### 3.2. Boletim 2: `ZOOM` (Radiografia Estrutural Profunda — 20+ Páginas)

* **Objetivo editorial:** Documento de referência anual sobre a estrutura produtiva e municipal do Tocantins (**PAM**, **PPM**, **PEVS**, **Comex Anual**, **RAIS/CAGED Agro** e **CNPJ Rural**).
* **Arquivo onde a equipe escreve a síntese executiva:**
  `D:\Journal\boletins\textos_equipe\zoom_estrutura_agro.txt`
* **Onde personalizar bullets específicos dos 22 slides estruturais (opcional):**
  Na seção `# 2. COMPILAÇÃO DO BOLETIM ZOOM` do script `D:\Journal\scripts\compilar_boletins_jet.R`, cada slide é uma chamada limpa à função `slide_analitico_2fig(manchete, fig_esq, fig_dir, rotulo_box, bullet_1, bullet_2, bullet_3, "ZOOM", ed_zm)`.
* **PDF gerado:** `D:\Journal\boletins\publicados\ZOOM_Estrutura_Agropecuaria_TO.pdf` (22 páginas `16:9`).

---

### 3.3. Boletim 3: `FORECAST` (Modelagem Estatística e Projeções 2027–2030 — 15+ Páginas)

* **Objetivo editorial:** Apresentar projeções econométricas para os próximos 4 anos (**2027 a 2030**) com bandas explícitas de cenários (**`Realizado`**, **`Referência (Base)`**, **`Otimista`** e **`Pessimista`**), seguindo o padrão visual das páginas 24 a 32 do relatório *Cenário Econômico* da Pezco Economics.
* **Arquivo onde a equipe escreve a síntese executiva:**
  `D:\Journal\boletins\textos_equipe\forecast_cenarios_agro.txt`
* **Como ajustar as taxas projetadas dos cenários (`Referência`, `Otimista` e `Pessimista`):**
  Abra `D:\Journal\scripts\compilar_boletins_jet.R` na seção `# 3. COMPILAÇÃO DO BOLETIM FORECAST`, onde cada uma das 14 variáveis projetadas usa `construir_df_cenarios(...)`.
* **PDF gerado:** `D:\Journal\boletins\publicados\FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf` (16 páginas `16:9`).

---

## 4. Padrão Visual de Gráficos (Painéis Web vs. Boletins 16:9)

1. **Painel Agropecuário (`agro.html`)**: todos os gráficos interativos exibem rótulos numéricos diretos com algoritmo anticolisão (alternância acima/abaixo em séries de linhas e empilhamento sem sobreposição em séries múltiplas), unidades por extenso nos eixos (`toneladas`, `hectares`, `litros`) e tooltips completos.
2. **Boletins PDF 16:9 (`FLASH`, `ZOOM`, `FORECAST`)**: seguem o padrão estático **Direct Endpoint Labeling** (rótulo numérico direto nas pontas das curvas para leitura limpa em slides panorâmicos).

---

## 5. Checklist Rápido de Publicação Editorial

1. **Para publicar ou gerenciar notícias do `Feed` (`news.html`):** use exclusivamente o **JET Feed Studio** (`D:\JET_Feed_Studio\Abrir_JET_Feed_Studio.bat` ou a URL privada online da equipe) — sem arquivos `.txt` nem renderização manual!
2. **Se editar algum texto de Boletim PDF em `boletins/textos_equipe/*.txt`:**
   ```powershell
   & "C:\Program Files\R\R-4.4.1\bin\Rscript.exe" scripts/compilar_boletins_jet.R
   & "C:\Program Files\R\R-4.4.1\bin\Rscript.exe" scripts/compilar_feed_jet.R
   & "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render boletins.qmd
   ```
