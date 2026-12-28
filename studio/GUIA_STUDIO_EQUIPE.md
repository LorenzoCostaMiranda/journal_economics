# Guia Rápido da Equipe — Lastro Norte Studio (Ambiente Privado)

O **Lastro Norte Studio** é o ambiente exclusivo da equipe do Lastro Norte para criar, diagramar, salvar rascunhos, editar, excluir e publicar matérias no Feed oficial (`news.html`) — **100% visual e sem escrever código ou arquivos `.txt`**.

Tudo fica centralizado na pasta única do repositório (`F:\Program Files\journal_economics\`, com o Studio em `studio\`, oculto dos menus públicos do site).

---

## 1. Como Abrir o Lastro Norte Studio

### Forma A — No Computador da Redação (1 Clique — Sem Token)
1. Abra a pasta raiz do projeto (`F:\Program Files\journal_economics\`) e dê um duplo clique em **`Abrir_Lastro_Norte_Studio.bat`**.
2. O navegador abrirá automaticamente em `http://127.0.0.1:4321/studio/` já conectado diretamente às bases oficiais em `feed\`.
3. **Não precisa de token** no modo local: ao clicar em **Publicar no Site Oficial**, ele grava `publicacoes.json`, salva as imagens em `feed/imagens/` e realiza o envio automático (`git push`) para atualizar o site público.

### Forma B — De Qualquer Computador pela Web (Com Token da Equipe)
1. Acesse a URL privada da redação (sem link nos menus públicos do site):
   **`https://lorenzocostamiranda.github.io/journal_economics/studio/`**
2. Na tela de acesso, informe:
   - **Usuário / Repositório / Branch:** `LorenzoCostaMiranda` / `journal_economics` / `main`
   - **Chave de Acesso da Equipe (GitHub Fine-Grained Token):** o token **não existe pronto nos arquivos por segurança**; você gera na sua conta do GitHub em *GitHub → Settings → Developer settings → Personal access tokens → Fine-grained tokens* com acesso **Only select repositories (`journal_economics`) → Repository permissions → Contents: Read and write**, e pode compartilhar esse token com os redatores autorizados (ou gerar um token por redator).
3. A chave fica salva apenas no navegador (`localStorage`) daquele computador. Da próxima vez que abrir o link, o Studio já entra conectado.

---

## 2. Como Criar e Diagramar uma Matéria no Studio Editor

1. **Início em Branco (Layout 01):** ao abrir, o editor inicia vazio no **Layout 01**, pronto para redação do zero.
2. **Preencha o Cabeçalho Core Travado (Obrigatório em Todos os Layouts):**
   - **Tema:** escolha um dos 9 temas oficiais (*Lavouras*, *Pecuária*, *Silvicultura e Extração Vegetal*, *Comércio Exterior*, *Mercado de Trabalho*, *Dinâmica Empresarial*, *Clima e Queimadas*, *Indicadores Próprios* ou *Macroeconomia Tocantins*).
   - **Data**, **Autoria**, **Título Principal**, **Foto de Capa** (envie direto do computador ou escolha do acervo) e **Assuntos Relacionados**.
3. **Escolha um dos 11 Layouts à Direita:**
   - **Layouts 01 a 10:** modelos estilo revista/newsletter com fotos, caixas coloridas e colunas.
   - **Layout 11 — Padrão Jornal:** layout horizontal clássico com foto ampla, legenda/fonte abaixo, mini parágrafos corridos, intertítulos em negrito e tags arredondadas no rodapé.
   - Você pode alternar entre os 11 layouts a qualquer momento **sem perder os textos e imagens já inseridos**.
4. **Molde e Crie Layouts Inéditos Livremente (Horizontal & Vertical):**
   - **Mover:** arraste blocos pela alça `⋮⋮` (ou use `↑` e `↓`).
   - **Redimensionar Horizontalmente (Largura):** passe o mouse na **borda direita** de qualquer bloco e arraste para a esquerda/direita (`3/12` até `12/12` colunas, colocando fotos, boxes, textos e gráficos lado a lado), ou use os botões rápidos `1/3`, `1/2`, `2/3`, `Total` e o Inspetor à direita.
   - **Redimensionar Verticalmente (Altura):** arraste a **borda inferior** de imagens, gráficos, KPIs e caixas destacadas.
   - **Adicionar elementos** pela barra esquerda (`+ Adicionar Elemento`): Textos ricos (barra estilo Word no topo), Intertítulos, Fotos do Computador, Caixas Douradas/Azul-Marinho/Papel, Citações, Cartões KPI, **Gráficos Interativos** (planilhinha sem código) e **Mini Tabelas**.
5. **Salvar Rascunho ou Publicar:**
   - **`Salvar Rascunho`**: guarda o trabalho incompleto para retomar depois (ou em outro PC no Modo Online).
   - **`Pré-visualizar`**: confere exatamente como o leitor verá no Desktop e no Celular.
   - **`Publicar no Site Oficial`**: publica na hora em `news.html`.

---

## 3. Como Editar, Filtrar ou Excluir Feeds no Gerenciador

Clique em **`2. Gerenciador de Feeds`** no topo do Studio para acessar todas as matérias já publicadas em qualquer data e os rascunhos salvos:
- Filtre por **busca livre**, **Tema**, **Período (De / Até ou Hoje / 7 dias / 30 dias / Este ano)**, **Status**, **Autor** e **Layout**.
- Clique em **`Editar no Studio`** para corrigir textos, trocar fotos ou mudar o layout de qualquer postagem antiga; **`Duplicar`** para reaproveitar um layout inédito; ou **`Excluir`** para removê-la do site.

---

## 4. Audiência & Analytics Integrados + Trabalho Simultâneo em Equipe

- **Aba `3. Audiência & Analytics`:** no mesmo topo do Studio, acompanhe tráfego diário/mensal/semestral/anual, tempo médio no site e por matéria, ranking de downloads (Boletins PDF + Banco de Dados) e crescimento/exportação da base de e-mails. Se você cadastrar o mesmo Token do Studio na Supabase (`scripts/newsletter/GUIA_CONFIGURACAO_SUPABASE_BREVO.md`), um **único token** libera criação de matérias e métricas.
- **Publicação em equipe sem conflitos:** vários redatores podem escrever matérias diferentes **ao mesmo tempo** no Modo Online. Ao clicar em **Publicar no Site Oficial** (ou **Salvar Rascunho**), o Studio baixa a versão mais recente da base no GitHub naquele instante e mescla apenas a sua matéria, sem apagar o que outro colega acabou de publicar.
