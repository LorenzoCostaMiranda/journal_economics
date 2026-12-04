# Manual da Redação Editorial, Feed Revista e Boletins (FLASH, ZOOM e FORECAST) — Jornal Econômico do Tocantins (JET)

> **Documento Oficial da Equipe de Economistas e Redação**
> **Diretório Raiz do Projeto:** `D:\Journal`
> **Arquivos de Redação:**
> - **Aba `Feed` (`news.html`):** arquivos `.txt` em `D:\Journal\feed\postagens\` + fotos em `D:\Journal\feed\imagens\`
> - **Aba `Boletins` (`boletins.html`):** arquivos `.txt` em `D:\Journal\boletins\textos_equipe\` (PDFs `16:9`)

---

## 1. Visão Geral dos Dois Canais Editoriais Separados

A comunicação analítica do **Jornal Econômico do Tocantins (JET)** funciona em **duas abas independentes** no menu superior do portal:

1. **Aba `Feed` (`news.qmd` $\rightarrow$ `news.html`)**: Caderno web em formato **revista/newsletter de tela ampla**, com **menu lateral esquerdo clicável** para navegar entre todas as notícias e **10 layouts modulares intercambiáveis** que combinam fotografias com títulos sobrepostos, caixas coloridas, citações e múltiplas colunas.
2. **Aba `Boletins` (`boletins.qmd` $\rightarrow$ `boletins.html`)**: Estante oficial dedicada aos relatórios executivos em **PDF Widescreen `16:9` (Padrão Pezco Economics)**:
   - **`FLASH` (até 10 páginas)**: Conjuntura agropecuária de curto prazo (frequência mensal/trimestral), cobrindo **CONAB**, **LSPA**, **ABATE**, **PTL (Leite)**, **POG (Ovos de Galinha — Tabela 915)** e **Comex Stat (12 meses)**.
   - **`ZOOM` (20+ páginas)**: Radiografia estrutural profunda (frequência anual/estrutural), cobrindo **PAM**, **PPM**, **PEVS**, **Comex Anual**, **RAIS/CAGED Agro** e **CNPJ Rural** nos **139 municípios tocantinenses**.
   - **`FORECAST` (15+ páginas)**: Modelagem estatística e projeções econométricas para 4 anos à frente (**2027–2030**), apresentando gráficos de leque (*fan charts*) e tabelas consolidadas com quatro trajetórias explícitas: **`Realizado`**, **`Referência (Base)`**, **`Otimista`** e **`Pessimista`**.

---

## 2. Como Escrever no `Feed` (10 Layouts de Revista + Imagens)

A redação do **`Feed`** foi construída para ser **100% flexível e livre de HTML/CSS**. O trabalho do redator resume-se a:
1. Escolher as fotos e salvar na pasta `D:\Journal\feed\imagens\`;
2. Consultar (se quiser) os **10 modelos visuais** na pasta `D:\Journal\feed\layouts_exemplos\`;
3. Escrever o texto em um arquivo `.txt` simples dentro de `D:\Journal\feed\postagens\`.

Qualquer arquivo `.txt` é **totalmente compatível com todos os 10 layouts** — se você mudar `LAYOUT: 01` para `LAYOUT: 03` ou `LAYOUT: 09`, todo o texto e as fotos se adaptam automaticamente sem precisar reescrever nada.

---

### 2.1. Como Visualizar os 10 Layouts Antes de Publicar

Sempre que quiser escolher o visual de uma notícia para não deixar o Feed repetitivo, abra no navegador a pasta:
`D:\Journal\feed\layouts_exemplos\`

- **Catálogo interativo completo (recomendado):** dê um duplo clique em **`CATALOGO_10_LAYOUTS.html`**. Você pode alternar pelos 10 botões na esquerda e ver cada layout preenchido na tela em tempo real.
- **Exemplos avulsos:** a mesma pasta contém `layout_01_exemplo.html` até `layout_10_exemplo.html`.

| Código no `.txt` | Nome do Layout | O que esperar visualmente |
| :--- | :--- | :--- |
| `LAYOUT: 01` | **Newsletter Clássica & Caixa Dourada** | Faixa dourada no topo; foto principal grande à esquerda com manchete sobreposta + texto à direita; 3 colunas na base com foto vertical ao centro e caixa dourada de KPI. |
| `LAYOUT: 02` | **Manchete Empilhada & Destaques Numerados** | Faixa colorida superior; foto emoldurada à esquerda e título serifado grande à direita; 3 colunas na base com filetes e destaques numerados. |
| `LAYOUT: 03` | **Banner Panorâmico & Coluna Azul-Marinho** | Foto panorâmica 100% no topo com título branco sobreposto e cartão de KPI no canto inferior direito; embaixo, coluna clara à esquerda e bloco inteiro Azul-Marinho com foto embutida à direita. |
| `LAYOUT: 04` | **Capa de Revista & Painel de Indicadores** | Manchete centralizada com filete duplo de capa; 3 colunas com citação destacada à esquerda, duas fotos empilhadas ao centro e painel escuro de KPI à direita. |
| `LAYOUT: 05` | **Mosaico Cruzado em Z** | Linha superior com texto à esquerda e foto com manchete sobreposta à direita; linha inferior invertida com foto secundária à esquerda e análise em 2 colunas à direita. |
| `LAYOUT: 06` | **Dossiê com Sidebar Azul-Petróleo** | Faixa vertical contínua Azul-Petróleo à esquerda (KPI dourado, foto secundária e destaques) ao lado da manchete ampla, foto principal e texto em 2 colunas à direita. |
| `LAYOUT: 07` | **Faixa Fotográfica & Capitular** | Faixa superior horizontal com 2 fotos + cartão dourado de KPI; corpo inferior em 3 colunas de revista abrindo com letra capitular grande. |
| `LAYOUT: 08` | **Ilha Fotográfica Central** | Manchete no topo e 3 colunas onde a coluna central exibe foto alta com caixa dourada colada abaixo, cercada pelo texto nas pontas esquerda e direita. |
| `LAYOUT: 09` | **Coluna Fotográfica Vertical & Dupla Caixa** | Prosa em 2 subcolunas e duas caixas comparativas lado a lado (Azul-Marinho + Dourada) à esquerda, com foto vertical de ponta a ponta à direita. |
| `LAYOUT: 10` | **Caderno Executivo Modular (Grid 2×2)** | Coluna editorial fixa à esquerda (título, citação e KPI) combinada com grade modular 2×2 de fotos legendadas e análises à direita. |
| `LAYOUT: aleatorio` | **Seleção Automática Variada** | O sistema escolhe automaticamente um layout entre `01` e `10`, garantindo que nunca seja igual ao da matéria imediatamente anterior. |

---

### 2.2. Como Escolher e Inserir Imagens no Feed

1. **Onde salvar as fotos:** copie as imagens escolhidas para a pasta:
   `D:\Journal\feed\imagens\`
   *(Formatos aceitos: `.jpg`, `.jpeg`, `.png`, `.webp`. Prefira fotos horizontais com largura acima de `900 px` para fotos principais).*
2. **Fotos temáticas de referência já disponíveis na pasta:**
   - Safra e Armazenagem: `feed/imagens/soja_colheita_to.jpg`, `feed/imagens/logistica_graos_to.jpg`
   - Pecuária, Leite e Avicultura: `feed/imagens/pecuaria_bovinos_to.jpg`, `feed/imagens/leite_ovos_proteina_to.jpg`
   - Comércio Exterior e Portos: `feed/imagens/exportacao_porto_graos.jpg`, `feed/imagens/containers_comex_agro.jpg`
   - Florestal e Cerrado (PEVS): `feed/imagens/silvicultura_eucalipto_to.jpg`, `feed/imagens/cerrado_extrativismo_to.jpg`
   - Trabalho e Gestão Rural: `feed/imagens/emprego_agro_tecnologia.jpg`, `feed/imagens/empresas_agro_gestao.jpg`
3. **Como apontar no texto:** basta informar o caminho relativo nas chaves:
   - `IMAGEM_PRINCIPAL: feed/imagens/nome_da_foto_1.jpg`
   - `TITULO_IMAGEM_PRINCIPAL: Título curto exibido sobre a foto (usado nos layouts com overlay)`
   - `LEGENDA_IMAGEM_PRINCIPAL: Descrição breve do contexto da imagem.`
   - `IMAGEM_SECUNDARIA: feed/imagens/nome_da_foto_2.jpg`
   - `LEGENDA_IMAGEM_SECUNDARIA: Legenda da segunda fotografia da matéria.`
   *(Também é possível colar uma URL direta `https://...`, mas salvar o arquivo em `feed/imagens/` garante que a foto fique incorporada offline no HTML final).*

---

### 2.3. Passo a Passo para Publicar uma Nova Matéria no Feed

1. Crie um novo arquivo de texto dentro de **`D:\Journal\feed\postagens\`**, usando o padrão de nome `AAAA-MM-DD_tema.txt` (ex.: `2026-12-05_abate_bovinos_t3.txt`). A lista da barra lateral esquerda do Feed ordena automaticamente pela chave `DATA_ISO` (mais recente no topo).
2. Cole o modelo universal abaixo e preencha apenas os textos, fotos e o número do layout desejado (`01` a `10` ou `aleatorio`):

```text
LAYOUT: 03
DATA: 05 de Dezembro de 2026
DATA_ISO: 2026-12-05
EDITORIA: PECUÁRIA & FRIGORÍFICOS • ABATE / IBGE
PESQUISA: Pecuária & Proteína
AUTOR: Tarcisio Iago & Lorenzo Costa
CARGO_AUTOR: Economistas JET
TITULO: Título Jornalístico e Analítico da Matéria (Ex: Abate Bovino Atinge Novo Patamar...)
SUBTITULO: Linha fina explicando o achado principal da pesquisa e sua relevância econômica para o Tocantins.
IMAGEM_PRINCIPAL: feed/imagens/pecuaria_bovinos_to.jpg
TITULO_IMAGEM_PRINCIPAL: Intensificação Bovina no Tocantins
LEGENDA_IMAGEM_PRINCIPAL: Legenda da foto principal com referência regional.
IMAGEM_SECUNDARIA: feed/imagens/leite_ovos_proteina_to.jpg
LEGENDA_IMAGEM_SECUNDARIA: Legenda da segunda foto exibida nas colunas inferiores ou laterais.
INDICADOR_DESTAQUE_VALOR: 362,5 mil
INDICADOR_DESTAQUE_ROTULO: Bovinos Abatidos sob Inspeção no Trimestre (ABATE/IBGE)
CITACAO_DESTAQUE: Frase curta de síntese econômica destacada como citação editorial na matéria.
SUBTITULO_1: Primeiro Subtítulo Analítico (Contexto da Pesquisa)
PARAGRAFO_1: Primeiro parágrafo apresentando os dados centrais. Você pode usar **negrito** e *itálico* livremente no texto.
PARAGRAFO_2: Segundo parágrafo detalhando fatores econômicos, preços ou comparações interanuais.
SUBTITULO_2: Segundo Subtítulo Analítico (Impacto nos Municípios e Cadeia)
PARAGRAFO_3: Terceiro parágrafo explorando os polos regionais e desdobramentos estaduais.
PARAGRAFO_4: Quarto parágrafo com perspectivas para os próximos trimestres ou recomendações analíticas.
CAIXA_DESTAQUE_TITULO: Pontos-Chave da Edição
CAIXA_DESTAQUE_ITENS:
- Primeiro destaque objetivo em formato de tópico.
- Segundo destaque com número relevante da pesquisa.
- Terceiro destaque ligando o tema ao mercado agropecuário do Estado.
LINK_TEXTO: Explorar Dados no Painel Agropecuário →
LINK_URL: agro.html#pecuaria-e-abate
```

> **Sinalizador Automático de Novidade (7 dias):** Sempre que `DATA_ISO` estiver dentro dos últimos 7 dias em relação à data da compilação, a matéria recebe automaticamente o selo **`!`** no menu lateral esquerdo do Feed.

3. **Compile e renderize o Feed:**
```powershell
Set-Location D:\Journal
& "C:\Program Files\R\R-4.4.1\bin\Rscript.exe" scripts/compilar_feed_jet.R
& "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render news.qmd
```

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

Sempre que terminar de publicar uma notícia em `feed/postagens/*.txt` ou editar um texto de boletim em `boletins/textos_equipe/*.txt`:

1. **Recompilar Boletins (se editou algum `.txt` em `boletins/textos_equipe/`):**
   ```powershell
   & "C:\Program Files\R\R-4.4.1\bin\Rscript.exe" scripts/compilar_boletins_jet.R
   ```
2. **Compilar Feed e Estante de Boletins:**
   ```powershell
   & "C:\Program Files\R\R-4.4.1\bin\Rscript.exe" scripts/compilar_feed_jet.R
   ```
3. **Renderizar as páginas no Quarto (`news.qmd` e `boletins.qmd`):**
   ```powershell
   & "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render news.qmd
   & "C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe" render boletins.qmd
   ```
   *(Ou simplesmente execute `.\scripts\render_site.ps1` para atualizar e renderizar todo o portal de uma só vez).*
