# Guia de Restauração Pós-Formatação — **Lastro Norte** (`docs/RESTAURACAO_POS_FORMATACAO.md`)

Este guia garante que, após formatar o computador, você restaure **100% do projeto, das ferramentas e da memória do Antigravity** apenas baixando o repositório do GitHub — sem precisar de pendrive para o código.

---

## ⚠️ 1. O Que NÃO Fica no GitHub (Anote Antes de Formatar!)

Por regra de segurança, **senhas e chaves privadas nunca são salvas no GitHub público**. Antes de formatar o Windows, garanta acesso (em um gerenciador de senhas, cofre ou anotação segura fora do PC) a:

1. **Login da conta GitHub** (`LorenzoCostaMiranda`, e-mail/senha/2FA).
2. **Fine-Grained PAT do GitHub** (ou gere um novo em *Settings → Developer settings → Personal access tokens* depois de formatar — usado para entrar no **Studio Online**).
3. **Token da Equipe (Studio / Analytics / Supabase):** o token cujo hash SHA-256 está salvo em `admin_settings` na Supabase (se você usou o mesmo PAT do GitHub e precisar gerar um novo PAT amanhã, basta rodar novamente o SQL de atualização do hash em `scripts/newsletter/GUIA_CONFIGURACAO_SUPABASE_BREVO.md`).
4. **Logins externos (para gerenciar contas se precisar):**
   - **Supabase** (`supabase.com`) — projeto `vbmuwgoidpyweifalnoo`
   - **Brevo** (`brevo.com`)
   - **cron-job.org** (se utilizado para disparar o horário exato do bot Telegram)
   - Conta **Telegram** administradora do bot

> **Boa notícia:** Todos os **GitHub Repository Secrets** (`BREVO_API_KEY`, `SUPABASE_SERVICE_ROLE_KEY`, `SUPABASE_URL`, `BREVO_SENDER_EMAIL`, `BREVO_SENDER_NAME`, tokens do Telegram) **já estão salvos nos servidores do GitHub** — os robôs em nuvem continuam funcionando mesmo durante a formatação do PC!

---

## 🛠️ 2. Softwares para Instalar Após Formatar o Windows

1. **Git for Windows** (`git-scm.com`)
2. **R 4.6.x** (`cran.r-project.org` — ex.: `C:\Program Files\R\R-4.6.2\`; os arquivos `.bat` e `.ps1` detectam automaticamente a versão instalada em `C:\Program Files\R\R-*`)
3. **RStudio + Quarto** (`posit.co` — Quarto incluído em `F:\Rstudio\resources\app\bin\quarto\bin\quarto.exe` ou `C:\Program Files\RStudio\resources\app\bin\quarto\bin\quarto.exe`)
4. **Microsoft Edge** (já vem no Windows; usado automaticamente pelo `chromote` no novo compilador de boletins `9:16` em `scripts/boletins/compilar_boletim_design.R`)
5. **MiKTeX** (`miktex.org`, opcional — apenas se for compilar os boletins legados LaTeX `scripts/boletins/compilar_boletins_ln.R` ou `pdftotext` local)
6. **Antigravity IDE**

---

## 📥 3. Baixar o Projeto do GitHub (1 Comando)

Abra o PowerShell ou Git Bash após instalar o Git e execute:

```powershell
git config --global user.name "Lorenzo Costa"
git config --global user.email "SEU_EMAIL_DO_GITHUB"
git clone https://github.com/LorenzoCostaMiranda/journal_economics.git "F:\Program Files\journal_economics"
```

> **Dica:** Os atalhos `.bat` da raiz detectam a pasta do repositório automaticamente via `%~dp0` (se quiser atalho no Desktop para abrir o Studio, basta criar um atalho comum do Windows apontando para `F:\Program Files\journal_economics\Abrir_Lastro_Norte_Studio.bat`).

---

## 📦 4. Reinstalar os Pacotes do R (1 Comando)

Abra o **R** ou **RStudio** (ou PowerShell usando `Rscript.exe`) e rode:

```r
install.packages(c(
  "data.table", "ggplot2", "jsonlite", "httpuv",
  "chromote", "magick", "pdftools", "ragg", "png", "jpeg",
  "svglite", "htmltools", "base64enc", "curl", "httr2",
  "openxlsx", "readxl", "rmarkdown", "knitr", "plotly", "DT", "lubridate"
))
```

*(Observação: o novo sistema de boletins `9:16` utiliza `chromote` + `magick` + `pdftools` + `ragg` + Microsoft Edge nativo do Windows, sem depender de `pagedown` ou `python`.)*

---

## 🧠 5. Como Retomar a Conversa no Antigravity Sem Perder Nada

1. Abra a pasta **`F:\Program Files\journal_economics`** dentro do **Antigravity**.
2. O Antigravity lerá automaticamente **`GEMINI.md`** (na raiz do repositório) logo na primeira mensagem, recuperando:
   - toda a identidade visual e de marca do **Lastro Norte** e do **ForecasTO**;
   - todas as suas preferências editoriais (baixa carga cognitiva, layouts rotativos, rejeição ao nome antigo JET, regras dos borrões inline e segurança de PDF duplo);
   - o ponto exato onde paramos em **14/12/2026**.
3. Se quiser acelerar ainda mais na primeira conversa após formatar, cole esta mensagem inicial para o agente:
   > *"Acabei de formatar o PC e clonei o projeto do GitHub em F:\Program Files\journal_economics. Leia o GEMINI.md, o architecture.md e os últimos checkpoints do transcript.jsonl para retomarmos exatamente de onde paramos nos boletins Lastro Norte (FLASH, ZOOM e FORECAST / ForecasTO)."*
