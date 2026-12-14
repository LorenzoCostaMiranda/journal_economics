# Guia Rápido (5 Minutos) — Conectar o Robô ao Grupo de WhatsApp da Equipe

## Como funciona "colocar o robô no grupo"? Precisa de permissão especial?

Não precisa aprovar nada com a Meta/Facebook! Funciona **exatamente como conectar um WhatsApp Web**:

1. O serviço gratuito **Green-API** (plano **Developer**, R\$ 0,00, até 3 conversas/grupos) gera um **QR Code**.
2. Você (ou um chip secundário da equipe que já esteja dentro do grupo interno de vocês no WhatsApp) lê esse QR Code uma única vez no celular (`WhatsApp > Aparelhos conectados`).
3. A partir daí, às **10h00** e **17h00** (Seg–Sex), o GitHub Actions envia o texto pronto pela conta conectada diretamente para o grupo interno da equipe — sem precisar manter o seu PC ligado.

> **Dica de segurança:** O plano grátis envia **2 mensagens por dia para 1 único grupo interno**, comportamento idêntico ao humano e seguro. Depois que cair no grupo de vocês, qualquer integrante encaminha manualmente para os grupos externos do agro.

---

## Passo 1 — Criar instância grátis na Green-API (~2 min)

1. Acesse [green-api.com](https://green-api.com/) e crie uma conta gratuita.
2. No painel, clique em **Create instance** e escolha o plano **Developer (Free)**.
3. Clique em **Scan QR** e conecte com o WhatsApp que **já é membro** do grupo da equipe Lastro Norte.
4. Na tela da instância, copie:
   - **`apiUrl`** *(se for diferente de `https://api.green-api.com`, ex.: `https://7105.api.greenapi.com`, salve também como Secret `GREEN_API_URL`)*
   - **`idInstance`** (ex.: `7103xxxxxx`)
   - **`apiTokenInstance`** (string longa de letras e números)
5. Para descobrir o **ID do grupo da equipe (`WHATSAPP_GROUP_ID`)**:
   - Na tela **Chats** da Green-API, abra o grupo (ex.: *Projeto de Dados*) e copie o campo **`id:`** (ex.: `120363431293349094`).
   - O formato completo de grupo termina em **`@g.us`** (`120363431293349094@g.us`), mas nosso robô já completa `@g.us` automaticamente mesmo se você colar só os números!

---

## Passo 2 — Cadastrar os Secrets no GitHub (~1 min)

No seu repositório do GitHub:
1. Vá em **Settings → Secrets and variables → Actions → New repository secret**.
2. Crie estes secrets:
   - `GREEN_API_ID` → cole seu `idInstance`
   - `GREEN_API_TOKEN` → cole seu `apiTokenInstance`
   - `WHATSAPP_GROUP_ID` → cole `120363431293349094@g.us` (ou só os números)
   - `GREEN_API_URL` *(opcional, só se sua instância mostrar um endereço próprio diferente de `https://api.green-api.com`)*

*(Opcional: se quiser backup paralelo no Telegram, crie um bot no `@BotFather` e adicione `TELEGRAM_BOT_TOKEN` e `TELEGRAM_CHAT_ID`.)*

---

## Passo 3 — Testar envio imediato com 1 clique

> **Nota:** É normal aparecer `"This workflow has no runs yet"` antes da primeira execução!

1. No GitHub, abra a aba **Actions → Informativo Diario Lastro Norte (10h e 17h BRT - WhatsApp)**.
2. No canto superior direito, clique no botão verde **`Run workflow`** (ao lado dos três pontinhos `...`).
3. Na janelinha que abrir:
   - Marque **`forcar_envio`** (caixinha marcada ✅ se estiver testando no fim de semana ou fora de hora)
   - Deixe **`dry_run`** desmarcado ⬜ para enviar de verdade
   - Clique no botão verde **`Run workflow`** abaixo
4. Em ~25 segundos o **Informativo Diário Nº 001** aparece pronto no grupo do WhatsApp!

---

## Passo 4 — Garantir horários cravados às 10h00 e 17h00 (cron-job.org, Grátis)

O GitHub Actions já possui um agendamento nativo (`10h` e `17h` Seg–Sex), mas o relógio interno do GitHub costuma atrasar 10–30 minutos em horários cheios. Para chegar **pontualmente às 10h00 e 17h00**:

1. No GitHub (**Profile → Settings → Developer settings → Personal access tokens → Fine-grained tokens**):
   - Gere um token com permissão **Actions: Read & Write** apenas neste repositório.
2. Crie uma conta grátis em [cron-job.org](https://cron-job.org/).
3. Crie **2 Cronjobs** (fuso horário **`America/Sao_Paulo`**):
   - **Edição Manhã:** Segunda a Sexta às **`10:00`**
   - **Edição Tarde:** Segunda a Sexta às **`17:00`**
4. Em ambos, configure:
   - **URL:** `https://api.github.com/repos/LorenzoCostaMiranda/journal_economics/actions/workflows/informativo_diario.yml/dispatches`
   - **Method:** `POST`
   - **Headers:**
     - `Authorization: Bearer SEU_TOKEN_AQUI`
     - `Accept: application/vnd.github+json`
     - `User-Agent: cron-job-ln`
   - **Request Body:** `{"ref":"main"}`

> Mesmo que o `cron-job.org` e o agendamento nativo do GitHub disparem próximos, a **trava anti-duplicação** garante que cada turno (`YYYY-MM-DD_10h` / `YYYY-MM-DD_17h`) seja enviado **apenas uma vez**.
