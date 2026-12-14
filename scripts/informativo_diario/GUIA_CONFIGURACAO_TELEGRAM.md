# Guia Rápido (3 Minutos) — Conectar o Robô ao Grupo do Telegram (100% Oficial & Seguro)

## Por que o Telegram é 100% seguro?
- É uma **API oficial do próprio Telegram** (grátis e sem intermediários).
- Não lê seu WhatsApp, não escaneia QR Code do seu celular e nunca expira.
- No grupo da equipe, vocês copiam a mensagem pronta (já com `*negrito*` e `_itálico_`) e colam direto nos grupos do WhatsApp e Instagram com a formatação funcionando na hora!

---

## Passo 1 — Criar o Bot no `@BotFather` (~1 min)

1. No Telegram, procure o usuário oficial **`@BotFather`** (com selo azul verificado) e toque em **Começar** (`/start`).
2. Envie o comando: `/newbot`
3. Escolha um nome de exibição (ex.: `Informativo Lastro Norte`) e depois um usuário terminado em `bot` (ex.: `lastro_norte_bot`).
4. O `@BotFather` vai responder com um **Token** parecido com:
   `7891234567:AAHxxxxxxxxxxxxxxxxxxxxxxxxxxxxx`
   → **Copie esse token** (esse será seu Secret `TELEGRAM_BOT_TOKEN`).

---

## Passo 2 — Adicionar o Bot ao Grupo da Equipe e Pegar o `CHAT_ID` (~1 min)

1. Abra ou crie o grupo da equipe no Telegram (ex.: *Equipe Lastro Norte — Informativo*).
2. Toque no nome do grupo → **Adicionar membros** → procure o `@` do seu bot (`@lastro_norte_bot`) e adicione ele ao grupo.
   *(Se o grupo for restrito apenas para admins enviarem mensagens, dê permissão de Administrador para o bot).*
3. **Envie uma mensagem qualquer no grupo** (ex.: `"oi robo"`).
4. Abra no navegador do celular ou PC o link abaixo substituindo `SEU_TOKEN` pelo token do Passo 1:
   `https://api.telegram.org/botSEU_TOKEN/getUpdates`
5. Procure no texto retornado a parte `"chat":{"id":-100...}` (sempre começa com sinal de menos **`-`**, por exemplo `-1002345678901` ou `-4567891234`).
   → **Copie esse número com o sinal de menos** (esse será seu Secret `TELEGRAM_CHAT_ID`).

---

## Passo 3 — Cadastrar os 2 Secrets no GitHub (~1 min)

No repositório `journal_economics` no GitHub:
1. Vá em **Settings → Secrets and variables → Actions**.
2. *(Limpeza recomendada: você pode apagar os secrets antigos `GREEN_API_*` e `WHATSAPP_GROUP_ID`.)*
3. Clique em **New repository secret** e crie apenas estes **2 secrets**:
   - `TELEGRAM_BOT_TOKEN` → cole o token do `@BotFather`
   - `TELEGRAM_CHAT_ID` → cole o ID negativo do grupo (ex.: `-1002345678901`)

---

## Passo 4 — Testar agora com 1 clique

1. Vá em **Actions → Informativo Diario Lastro Norte (10h e 17h BRT - Telegram)**.
2. No canto direito superior, clique no botão verde **`Run workflow`**.
3. **Se estiver testando num sábado, domingo ou fora de hora, MARQUE a caixinha `forcar_envio`** ✅ (deixe `dry_run` desmarcado ⬜) e clique em **`Run workflow`**.
4. Em ~20 segundos o **Informativo Diário Nº 001** cai no grupo do Telegram!

---

## Passo 5 — Horários Cravados às 10h00 e 17h00 (cron-job.org, Grátis)

Para garantir disparo pontual às 10h00 e 17h00 BRT (Seg–Sex):
1. Crie uma conta grátis em [cron-job.org](https://cron-job.org/).
2. Configure **2 cronjobs** (`America/Sao_Paulo`, Seg–Sex às `10:00` e `17:00`) fazendo `POST` para:
   `https://api.github.com/repos/LorenzoCostaMiranda/journal_economics/actions/workflows/informativo_diario.yml/dispatches`
   com Header `Authorization: Bearer SEU_TOKEN_GITHUB` (`Actions: Read & Write`) e Body `{"ref":"main"}`.
