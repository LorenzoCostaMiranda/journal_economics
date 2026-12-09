# Guia Rápido — Ativação da Plataforma de E-mails (Supabase + Brevo) e Painel Analytics

Todo o código do portal já está pronto. Para ativar o banco privado de assinantes/telemetria (**Supabase Free Tier**) e os envios automáticos gratuitos (**Brevo Free Tier — até 300 e-mails/dia**), siga estas 4 etapas (~10 minutos):

---

## Etapa 1 — Criar Projeto Gratuito na Supabase (Banco Privado + Telemetria)

1. Acesse [supabase.com](https://supabase.com), crie uma conta gratuita e clique em **New Project** (ex.: nome `jet-platform`, região `South America (São Paulo)` se disponível ou `US East`).
2. No menu lateral esquerdo, abra **SQL Editor → New query**, cole **todo o conteúdo** de `supabase/schema_jet_platform.sql` e clique em **Run**.
3. Ainda no **SQL Editor**, defina o **Token Privado da Equipe** que liberará a aba **`3. Audiência & Analytics`** dentro do Studio.
   - **Dica — 1 Token Único para Tudo:** você pode colar exatamente o **mesmo Token do GitHub (`github_pat_...`)** usado pela redação no Studio! Assim, cada membro da equipe informa apenas **um único token** ao entrar no Studio e já acessa tanto a publicação de matérias quanto as métricas de audiência/e-mails:

   ```sql
   INSERT INTO public.admin_settings (key, value_text)
   VALUES (
     'analytics_token_sha256',
     encode(extensions.digest(convert_to('COLE_SEU_TOKEN_AQUI', 'UTF8'), 'sha256'), 'hex')
   )
   ON CONFLICT (key) DO UPDATE SET value_text = EXCLUDED.value_text, updated_at = now();
   ```

4. Em **Project Settings → API**, anote três valores:
   - **Project URL** (`https://xxxxx.supabase.co`)
   - **anon / public key** (chave pública — vai no frontend, protegida por RLS)
   - **service_role key** (chave privada — vai **somente** nos Secrets do GitHub)

---

## Etapa 2 — Conectar o Portal Público (`assets/jet_platform_config.js`)

Abra o arquivo `D:\Journal\assets\jet_platform_config.js` e preencha apenas os campos públicos:

```js
window.JET_PLATFORM_CONFIG = {
  supabaseUrl: "https://SEU_PROJETO.supabase.co",
  supabaseAnonKey: "SUA_CHAVE_ANON_PUBLICA",
  siteBaseUrl: "https://lorenzocostamiranda.github.io/journal_economics",
  portalTitle: "Jornal Econômico do Tocantins",
  enableTelemetryInLocalhost: false
};
```

> **Segurança:** Mesmo que `supabaseAnonKey` fique visível no navegador dos leitores, todas as tabelas estão bloqueadas com `ROW LEVEL SECURITY` (`SELECT` negado ao público). Sem o Token Privado da Equipe (Etapa 1.3), ninguém consegue ler assinantes nem métricas.

Depois faça commit e push (ou rode `.\scripts\render_site.ps1`).

---

## Etapa 3 — Criar Conta Gratuita na Brevo (Envio de E-mails)

1. Acesse [brevo.com](https://www.brevo.com/) e crie uma conta gratuita (300 e-mails/dia sem custo).
2. Confirme o e-mail remetente da equipe (ex.: `contato@...` ou o Gmail/domínio institucional) em **Senders, Domains & Dedicated IPs → Senders**.
3. Em **SMTP & API → API Keys → Generate a new API key**, copie a chave gerada (`xkeysib-...`).

---

## Etapa 4 — Adicionar as Chaves nos GitHub Secrets

No repositório no GitHub (`Settings → Secrets and variables → Actions → New repository secret`), cadastre:

| Secret | Valor |
| :--- | :--- |
| `SUPABASE_URL` | `https://SEU_PROJETO.supabase.co` |
| `SUPABASE_SERVICE_ROLE_KEY` | Chave `service_role` copiada na Etapa 1 |
| `BREVO_API_KEY` | Chave `xkeysib-...` copiada na Etapa 3 |
| `BREVO_SENDER_EMAIL` | E-mail verificado na Brevo |
| `BREVO_SENDER_NAME` | `Jornal Econômico do Tocantins (JET)` *(opcional)* |

---

## Primeiro Teste Recomendado

1. Cadastre seu próprio e-mail pelo botão **Receber por e-mail** no site oficial.
2. No GitHub, abra **Actions → Newsletter Automatica JET → Run workflow**:
   - Na primeira vez, rode uma vez com `modo = baseline` para marcar as matérias e PDFs antigos como histórico (evitando enviar edições passadas).
   - Em seguida, rode com `modo = feed` e `email_teste = seu@email.com` para validar o visual editorial do e-mail e o link `preferencias.html?token=...`.
3. Acesse **`https://lorenzocostamiranda.github.io/journal_economics/studio/`**, clique na aba **`3. Audiência & Analytics`** (ou acesse `studio/#analytics`) e acompanhe tráfego, tempo médio, base de e-mails e downloads em tempo real.
