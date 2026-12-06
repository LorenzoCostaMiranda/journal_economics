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
3. Clique em **Scan QR** e conecte com o WhatsApp que **já é membro** do grupo da equipe JET.
4. Na tela da instância, copie dois valores:
   - **`idInstance`** (ex.: `7103xxxxxx`)
   - **`apiTokenInstance`** (string longa de letras e números)
5. Para descobrir o **ID do grupo da equipe (`WHATSAPP_GROUP_ID`)**:
   - Envie uma mensagem qualquer no grupo da equipe (ex.: `"teste"`).
   - No painel da Green-API, abra **API → Receiving → lastIncomingMessages** (ou **Journals / GetChats**) e copie o campo **`chatId`** do grupo (sempre termina em **`@g.us`**, ex.: `120363198765432100@g.us`).

---

## Passo 2 — Cadastrar os 3 Secrets no GitHub (~1 min)

No seu repositório do GitHub:
1. Vá em **Settings → Secrets and variables → Actions → New repository secret**.
2. Crie exatamente estes 3 secrets:
   - `GREEN_API_ID` → cole seu `idInstance`
   - `GREEN_API_TOKEN` → cole seu `apiTokenInstance`
   - `WHATSAPP_GROUP_ID` → cole o `chatId` terminado em `@g.us`

*(Opcional: se quiser backup paralelo no Telegram, crie um bot no `@BotFather` e adicione `TELEGRAM_BOT_TOKEN` e `TELEGRAM_CHAT_ID`.)*

---

## Passo 3 — Testar envio imediato com 1 clique

1. No GitHub, abra a aba **Actions → Informativo Diario JET (10h e 17h BRT - WhatsApp)**.
2. Clique em **Run workflow**:
   - Marque `forcar_envio = true` (se estiver testando no fim de semana ou fora de hora)
   - Deixe `dry_run = false` para realmente disparar no grupo
3. Em ~20 segundos o **Informativo Diário Nº 001** aparece pronto no grupo do WhatsApp da equipe!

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
     - `User-Agent: cron-job-jet`
   - **Request Body:** `{"ref":"main"}`

> Mesmo que o `cron-job.org` e o agendamento nativo do GitHub disparem próximos, a **trava anti-duplicação** garante que cada turno (`YYYY-MM-DD_10h` / `YYYY-MM-DD_17h`) seja enviado **apenas uma vez**.
