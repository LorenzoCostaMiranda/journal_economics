# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — MOTOR DE NEWSLETTER AUTOMÁTICA (BREVO)
# Envia e-mails editoriais automáticos para assinantes ativos na Supabase:
#   1. Novas matérias publicadas no Feed (feed/publicacoes.json)
#   2. Novos Boletins gratuitos FLASH_*.pdf e ZOOM_*.pdf (NUNCA envia FORECAST)
#   3. Boas-vindas automáticas a novos cadastrados
#   4. Modo --modo=baseline para registrar histórico sem disparo retroativo
# ==============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
  library(curl)
})

nl_esc_html <- function(txt) {
  s <- as.character(if (is.null(txt) || length(txt) == 0 || is.na(txt[1])) "" else txt[1])
  s <- gsub("&", "&amp;", s, fixed = TRUE)
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  s <- gsub(">", "&gt;", s, fixed = TRUE)
  s <- gsub('"', "&quot;", s, fixed = TRUE)
  s
}

nl_strip_html <- function(txt) {
  s <- as.character(if (is.null(txt) || length(txt) == 0 || is.na(txt[1])) "" else txt[1])
  s <- gsub("<[^>]+>", " ", s)
  s <- gsub("\\s+", " ", s)
  trimws(s)
}

filtrar_boletins_gratuitos <- function(paths) {
  if (length(paths) == 0) return(character(0))
  bn <- basename(paths)
  # Regra explícita: enviar apenas FLASH_*.pdf e ZOOM_*.pdf; FORECAST é exclusivo/futuro pago
  keep <- grepl("^(FLASH|ZOOM)_.*\\.pdf$", bn, ignore.case = TRUE) &
          !grepl("^FORECAST", bn, ignore.case = TRUE)
  sort(paths[keep])
}

extrair_resumo_post <- function(post, max_chars = 340L) {
  blocos <- post$blocos
  txt <- ""
  pegar_html_bloco <- function(dados) {
    if (is.null(dados)) return("")
    if (is.list(dados) && !is.null(dados$html)) return(dados$html)
    ""
  }
  if (is.data.frame(blocos) && nrow(blocos) > 0 && "tipo" %in% names(blocos)) {
    for (i in seq_len(nrow(blocos))) {
      if (identical(blocos$tipo[i], "texto") && "dados" %in% names(blocos)) {
        html_i <- if (is.data.frame(blocos$dados)) blocos$dados$html[i] else blocos$dados[[i]]$html
        cand <- nl_strip_html(html_i)
        if (nzchar(cand) && nchar(cand) > 35L) { txt <- cand; break }
      }
    }
    if (!nzchar(txt)) {
      for (i in seq_len(nrow(blocos))) {
        if (identical(blocos$tipo[i], "texto") && "dados" %in% names(blocos)) {
          html_i <- if (is.data.frame(blocos$dados)) blocos$dados$html[i] else blocos$dados[[i]]$html
          cand <- nl_strip_html(html_i)
          if (nzchar(cand)) { txt <- cand; break }
        }
      }
    }
  } else if (is.list(blocos) && length(blocos) > 0) {
    for (b in blocos) {
      if (identical(b$tipo, "texto")) {
        cand <- nl_strip_html(pegar_html_bloco(b$dados))
        if (nzchar(cand) && nchar(cand) > 35L) { txt <- cand; break }
      }
    }
    if (!nzchar(txt)) {
      for (b in blocos) {
        if (identical(b$tipo, "texto")) {
          cand <- nl_strip_html(pegar_html_bloco(b$dados))
          if (nzchar(cand)) { txt <- cand; break }
        }
      }
    }
  }
  if (!nzchar(txt)) txt <- nl_strip_html(post$subtitulo)
  if (!nzchar(txt)) {
    tit <- nl_strip_html(post$titulo)
    txt <- if (nzchar(tit)) paste0("Confira na íntegra a nova publicação no Jornal Econômico do Tocantins: ", tit, ".") else "Confira a nova publicação no Feed Analítico do JET."
  }
  if (nchar(txt) > max_chars) {
    corte <- substr(txt, 1L, max_chars)
    esp <- regexpr("\\s+[^\\s]*$", corte)
    if (esp > 120L) corte <- substr(corte, 1L, esp - 1L)
    txt <- paste0(trimws(corte), "...")
  }
  txt
}

montar_url_imagem_publica <- function(capa_url, site_url) {
  u <- trimws(as.character(if (is.null(capa_url)) "" else capa_url))
  if (!nzchar(u)) return("")
  if (grepl("^https?://", u, ignore.case = TRUE)) return(u)
  u <- sub("^\\./", "", gsub("\\\\", "/", u))
  paste0(sub("/+$", "", site_url), "/", u)
}

montar_html_email <- function(kicker, titulo, subtitulo, corpo_texto, cta_label, cta_url,
                              pref_url, img_url = "", meta_info = "", nome_leitor = "") {
  saudacao <- if (nzchar(trimws(nome_leitor))) {
    sprintf("Olá, %s,", nl_esc_html(trimws(nome_leitor)))
  } else {
    "Olá,"
  }

  bloco_img <- if (nzchar(trimws(img_url))) {
    sprintf(
      '<tr><td style="padding:0 28px 18px 28px;"><img src="%s" alt="%s" style="width:100%%;max-height:290px;object-fit:cover;border-radius:8px;display:block;border:1px solid #e2e8f0;" /></td></tr>',
      nl_esc_html(img_url), nl_esc_html(titulo)
    )
  } else ""

  bloco_meta <- if (nzchar(trimws(meta_info))) {
    sprintf('<p style="margin:0 0 12px 0;font-size:12px;color:#64748b;font-weight:600;">%s</p>', nl_esc_html(meta_info))
  } else ""

  paste0(
    '<!DOCTYPE html><html lang="pt-BR"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"></head>',
    '<body style="margin:0;padding:0;background-color:#f4f6f9;font-family:Arial,Helvetica,sans-serif;color:#1e293b;">',
    '<table role="presentation" width="100%" cellspacing="0" cellpadding="0" style="background-color:#f4f6f9;padding:26px 12px;">',
    '<tr><td align="center">',
    '<table role="presentation" width="100%" cellspacing="0" cellpadding="0" style="max-width:610px;background-color:#ffffff;border-radius:10px;border:1px solid #cbd5e1;overflow:hidden;">',
    '<tr><td style="background-color:#0f2537;padding:18px 28px;border-bottom:3px solid #c89b3c;">',
    '<span style="display:inline-block;padding:3px 8px;border:1px solid #c89b3c;border-radius:4px;color:#c89b3c;font-family:Georgia,serif;font-weight:700;font-size:12px;letter-spacing:0.6px;margin-right:8px;">JET</span>',
    '<span style="color:#ffffff;font-family:Georgia,serif;font-size:16px;font-weight:700;vertical-align:middle;">Jornal Econômico do Tocantins</span>',
    '</td></tr>',
    '<tr><td style="padding:24px 28px 12px 28px;">',
    sprintf('<p style="margin:0 0 8px 0;font-size:11px;font-weight:700;letter-spacing:1.2px;text-transform:uppercase;color:#9a6c11;">%s</p>', nl_esc_html(kicker)),
    sprintf('<h1 style="margin:0 0 10px 0;font-family:Georgia,serif;font-size:24px;line-height:1.25;color:#0f2537;">%s</h1>', nl_esc_html(titulo)),
    bloco_meta,
    sprintf('<p style="margin:0 0 14px 0;font-size:15px;line-height:1.55;color:#334155;font-weight:600;">%s</p>', nl_esc_html(subtitulo)),
    '</td></tr>',
    bloco_img,
    '<tr><td style="padding:0 28px 24px 28px;">',
    sprintf('<p style="margin:0 0 10px 0;font-size:14px;line-height:1.65;color:#334155;">%s</p>', saudacao),
    sprintf('<p style="margin:0 0 20px 0;font-size:14px;line-height:1.65;color:#334155;">%s</p>', nl_esc_html(corpo_texto)),
    sprintf(
      '<a href="%s" target="_blank" style="display:inline-block;background-color:#0f2537;color:#ffffff;text-decoration:none;padding:12px 22px;border-radius:7px;font-size:14px;font-weight:700;border-bottom:2px solid #c89b3c;">%s</a>',
      nl_esc_html(cta_url), nl_esc_html(cta_label)
    ),
    '</td></tr>',
    '<tr><td style="background-color:#f8fafc;padding:16px 28px;border-top:1px solid #e2e8f0;font-size:12px;line-height:1.55;color:#64748b;">',
    'Você recebeu este e-mail porque optou por acompanhar as publicações do <strong>Jornal Econômico do Tocantins (JET)</strong>.<br>',
    sprintf('<a href="%s" style="color:#0f2537;font-weight:700;text-decoration:underline;">Gerenciar preferências ou cancelar inscrição com 1 clique</a>', nl_esc_html(pref_url)),
    '</td></tr>',
    '</table></td></tr></table></body></html>'
  )
}

supa_request <- function(method, path, body = NULL, supa_url = NULL, service_key = NULL) {
  base <- sub("/+$", "", if (is.null(supa_url)) Sys.getenv("SUPABASE_URL", "") else supa_url)
  key  <- trimws(if (is.null(service_key)) Sys.getenv("SUPABASE_SERVICE_ROLE_KEY", "") else service_key)
  if (!nzchar(base) || !nzchar(key)) {
    stop("Secrets SUPABASE_URL / SUPABASE_SERVICE_ROLE_KEY ausentes.")
  }
  url <- paste0(base, "/rest/v1/", sub("^/+", "", path))
  hdrs <- c(
    paste0("apikey: ", key),
    paste0("Authorization: Bearer ", key),
    "Content-Type: application/json; charset=utf-8",
    "Prefer: return=representation"
  )
  h <- curl::new_handle(customrequest = method, timeout = 25, httpheader = hdrs)
  if (!is.null(body)) {
    json_str <- enc2utf8(jsonlite::toJSON(body, auto_unbox = TRUE))
    curl::handle_setopt(h, postfields = json_str)
  }
  res <- curl::curl_fetch_memory(url, handle = h)
  txt <- rawToChar(res$content)
  Encoding(txt) <- "UTF-8"
  ok <- res$status_code >= 200L && res$status_code < 300L
  parsed <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  list(ok = ok, status = res$status_code, raw = txt, data = parsed)
}

brevo_send_email <- function(to_email, to_name, subject, html_content, sender_email, sender_name, api_key) {
  payload <- list(
    sender = list(email = sender_email, name = sender_name),
    to = list(list(email = to_email, name = if (nzchar(trimws(to_name))) trimws(to_name) else to_email)),
    subject = enc2utf8(subject),
    htmlContent = enc2utf8(html_content)
  )
  json_str <- enc2utf8(jsonlite::toJSON(payload, auto_unbox = TRUE))
  h <- curl::new_handle(
    customrequest = "POST",
    postfields = json_str,
    timeout = 20,
    httpheader = c(
      "accept: application/json",
      "content-type: application/json; charset=utf-8",
      paste0("api-key: ", trimws(api_key))
    )
  )
  tryCatch({
    res <- curl::curl_fetch_memory("https://api.brevo.com/v3/smtp/email", handle = h)
    ok <- res$status_code >= 200L && res$status_code < 300L
    txt <- rawToChar(res$content)
    Encoding(txt) <- "UTF-8"
    list(ok = ok, status = res$status_code, body = txt)
  }, error = function(e) {
    list(ok = FALSE, status = 0L, body = e$message)
  })
}

registrar_dispatch <- function(content_type, content_key, subject, total, ok_n, fail_n, details = list()) {
  supa_request("POST", "email_dispatches", body = list(
    content_type = content_type,
    content_key = content_key,
    subject = subject,
    recipients_count = as.integer(total),
    sent_ok = as.integer(ok_n),
    sent_fail = as.integer(fail_n),
    details_json = details
  ))
}

buscar_assinantes <- function(filtro_coluna = NULL, email_teste = "") {
  et <- tolower(trimws(email_teste))
  if (nzchar(et)) {
    return(list(list(
      email = et,
      name = "Teste JET",
      manage_token = "00000000-0000-0000-0000-000000000000"
    )))
  }
  q <- "subscribers?status=eq.active&select=id,email,name,manage_token,pref_feed,pref_boletins_free,welcome_sent_at&limit=1000"
  if (!is.null(filtro_coluna) && nzchar(filtro_coluna)) {
    q <- paste0(q, "&", filtro_coluna, "=eq.true")
  }
  r <- supa_request("GET", q)
  if (!r$ok || is.null(r$data)) return(list())
  r$data
}

disparar_para_lista <- function(destinatarios, builder_fn, dry_run, sender_email, sender_name, api_key, limite_envios = 280L) {
  if (length(destinatarios) == 0) return(list(total = 0L, ok = 0L, fail = 0L))
  ok_n <- 0L
  fail_n <- 0L
  n_cap <- min(length(destinatarios), as.integer(limite_envios))
  for (i in seq_len(n_cap)) {
    rec <- destinatarios[[i]]
    msg <- builder_fn(rec)
    if (dry_run) {
      cat(sprintf("[DRY-RUN] Enviaria para %s | Assunto: %s\n", rec$email, msg$subject))
      ok_n <- ok_n + 1L
    } else {
      resp <- brevo_send_email(rec$email, rec$name, msg$subject, msg$html, sender_email, sender_name, api_key)
      if (resp$ok) {
        ok_n <- ok_n + 1L
      } else {
        fail_n <- fail_n + 1L
        cat(sprintf("[ERRO BREVO] %s -> HTTP %s: %s\n", rec$email, resp$status, substr(resp$body, 1L, 180L)))
      }
      Sys.sleep(0.15)
    }
  }
  list(total = n_cap, ok = ok_n, fail = fail_n)
}

processar_boas_vindas <- function(site_url, dry_run, sender_email, sender_name, api_key) {
  r <- supa_request("GET", "subscribers?status=eq.active&welcome_sent_at=is.null&select=id,email,name,manage_token,pref_feed,pref_boletins_free&limit=100")
  if (!r$ok || length(r$data) == 0) {
    cat("[WELCOME] Nenhum novo assinante pendente de boas-vindas.\n")
    return(invisible(NULL))
  }
  for (rec in r$data) {
    pref_url <- sprintf("%s/preferencias.html?token=%s", site_url, rec$manage_token)
    prefs_txt <- paste(
      c(
        if (isTRUE(rec$pref_feed)) "Matérias do Feed Analítico" else NULL,
        if (isTRUE(rec$pref_boletins_free)) "Boletins Executivos FLASH e ZOOM" else NULL
      ),
      collapse = " e "
    )
    html <- montar_html_email(
      kicker = "Assinatura Confirmada",
      titulo = "Bem-vindo(a) às edições por e-mail do JET",
      subtitulo = paste0("Você receberá automaticamente: ", if (nzchar(prefs_txt)) prefs_txt else "Atualizações JET", "."),
      corpo_texto = "Seu endereço foi cadastrado com sucesso. Sempre que uma nova análise for publicada no Feed ou sair um novo boletim FLASH/ZOOM em PDF, enviaremos um resumo direto para sua caixa de entrada — sem necessidade de senha ou checagem diária.",
      cta_label = "Explorar o Feed Analítico →",
      cta_url = paste0(site_url, "/news.html?utm_source=welcome"),
      pref_url = pref_url,
      nome_leitor = rec$name
    )
    if (dry_run) {
      cat(sprintf("[DRY-RUN WELCOME] Enviaria boas-vindas para %s\n", rec$email))
    } else {
      resp <- brevo_send_email(rec$email, rec$name, "Bem-vindo(a) ao Jornal Econômico do Tocantins (JET)", html, sender_email, sender_name, api_key)
      if (resp$ok) {
        supa_request("PATCH", paste0("subscribers?id=eq.", rec$id), body = list(welcome_sent_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
      }
      Sys.sleep(0.15)
    }
  }
}

processar_feed <- function(site_url, dry_run, email_teste, baseline_only, sender_email, sender_name, api_key) {
  if (!file.exists("feed/publicacoes.json")) return(invisible(NULL))
  posts <- jsonlite::fromJSON("feed/publicacoes.json", simplifyVector = FALSE)
  if (!is.list(posts) || length(posts) == 0) return(invisible(NULL))

  pubs <- Filter(function(p) is.null(p$status) || identical(p$status, "published"), posts)
  if (length(pubs) == 0) return(invisible(NULL))
  ord <- order(vapply(pubs, function(p) as.character(p$data_iso %||% ""), character(1)), decreasing = TRUE)
  pubs <- pubs[ord]

  r_disp <- supa_request("GET", "email_dispatches?content_type=eq.feed&select=content_key")
  enviados <- if (r_disp$ok && length(r_disp$data) > 0) {
    vapply(r_disp$data, function(x) as.character(x$content_key), character(1))
  } else character(0)

  # Primeira execução histórica: registra antigas como baseline para nunca floodar leitores
  if (length(enviados) == 0 && !nzchar(trimws(email_teste))) {
    idx_baseline <- if (baseline_only) seq_along(pubs) else seq_along(pubs)[-1]
    for (idx in idx_baseline) {
      p <- pubs[[idx]]
      ckey <- paste0("feed:", p$id)
      if (!dry_run) {
        registrar_dispatch("feed", ckey, p$titulo, 0L, 0L, 0L, list(baseline = TRUE))
      }
      enviados <- c(enviados, ckey)
    }
    if (baseline_only) {
      cat(sprintf("[BASELINE FEED] %d matérias antigas registradas sem envio.\n", length(idx_baseline)))
      return(invisible(NULL))
    }
  }

  novos <- Filter(function(p) !(paste0("feed:", p$id) %in% enviados), pubs)
  if (length(novos) == 0) {
    cat("[FEED] Nenhuma matéria nova pendente de disparo.\n")
    return(invisible(NULL))
  }

  destinatarios <- buscar_assinantes("pref_feed", email_teste)
  if (length(destinatarios) == 0) {
    cat("[FEED] Nenhum assinante ativo para Feed no momento.\n")
    return(invisible(NULL))
  }

  # Dispara apenas a matéria mais recente por execução se houver múltiplas pendentes fora do modo teste
  alvo_list <- if (nzchar(trimws(email_teste))) list(novos[[1]]) else novos
  for (p in alvo_list) {
    resumo <- extrair_resumo_post(p)
    img_url <- montar_url_imagem_publica(p$capa_url, site_url)
    cta_url <- sprintf("%s/news.html?utm_source=newsletter#artigo-%s", site_url, p$id)
    meta_txt <- paste(c(p$data_extenso %||% p$data_iso, if (!is.null(p$autor) && nzchar(p$autor)) paste("Por", p$autor) else NULL), collapse = " · ")
    assunto <- sprintf("JET Feed · %s", p$titulo)

    res <- disparar_para_lista(destinatarios, function(rec) {
      pref_url <- sprintf("%s/preferencias.html?token=%s", site_url, rec$manage_token)
      list(
        subject = assunto,
        html = montar_html_email(
          kicker = paste0("Feed Analítico JET · ", p$tema %||% "Economia Regional"),
          titulo = p$titulo,
          subtitulo = p$subtitulo %||% "",
          corpo_texto = resumo,
          cta_label = "Ler análise completa →",
          cta_url = cta_url,
          pref_url = pref_url,
          img_url = img_url,
          meta_info = meta_txt,
          nome_leitor = rec$name
        )
      )
    }, dry_run, sender_email, sender_name, api_key)

    if (!dry_run && !nzchar(trimws(email_teste))) {
      registrar_dispatch("feed", paste0("feed:", p$id), assunto, res$total, res$ok, res$fail, list(post_id = p$id, tema = p$tema))
    }
    cat(sprintf("[FEED] Disparo '%s': %d ok / %d falhas (total=%d)\n", p$id, res$ok, res$fail, res$total))
  }
}

processar_boletins <- function(site_url, dry_run, email_teste, baseline_only, sender_email, sender_name, api_key) {
  pdfs <- list.files("boletins/publicados", pattern = "\\.pdf$", full.names = TRUE)
  gratuitos <- filtrar_boletins_gratuitos(pdfs)
  if (length(gratuitos) == 0) {
    cat("[BOLETINS] Nenhum PDF FLASH ou ZOOM encontrado.\n")
    return(invisible(NULL))
  }

  r_disp <- supa_request("GET", "email_dispatches?content_type=in.(boletim_flash,boletim_zoom)&select=content_key")
  enviados <- if (r_disp$ok && length(r_disp$data) > 0) {
    vapply(r_disp$data, function(x) as.character(x$content_key), character(1))
  } else character(0)

  destinatarios <- buscar_assinantes("pref_boletins_free", email_teste)

  for (fpath in gratuitos) {
    bn <- basename(fpath)
    eh_flash <- grepl("^FLASH_", bn, ignore.case = TRUE)
    ctype <- if (eh_flash) "boletim_flash" else "boletim_zoom"
    serie <- if (eh_flash) "Boletim FLASH" else "Boletim ZOOM"
    md5 <- unname(tools::md5sum(fpath))
    ckey <- paste0(ctype, ":", bn, ":", substr(md5, 1L, 10L))

    if (ckey %in% enviados) next

    if (baseline_only && !nzchar(trimws(email_teste))) {
      if (!dry_run) registrar_dispatch(ctype, ckey, paste0("Baseline ", serie), 0L, 0L, 0L, list(baseline = TRUE, file = bn))
      cat(sprintf("[BASELINE BOLETIM] %s registrado como histórico.\n", bn))
      next
    }

    if (length(destinatarios) == 0) {
      cat(sprintf("[BOLETINS] %s atualizado, mas sem assinantes ativos para boletins.\n", bn))
      next
    }

    titulo <- if (eh_flash) {
      "Nova edição do Boletim FLASH disponível (Conjuntura Agropecuária do Tocantins)"
    } else {
      "Nova edição do Boletim ZOOM disponível (Radiografia Estrutural dos 139 Municípios)"
    }
    subtitulo <- if (eh_flash) {
      "Síntese executiva em PDF Widescreen 16:9 com dados atualizados de CONAB, LSPA, PTL, ABATE, POG e Comex Stat."
    } else {
      "Relatório estrutural completo em PDF Widescreen 16:9 integrando PAM, PPM, PEVS, Comex Anual, RAIS/CAGED e CNPJ Rural."
    }
    assunto <- sprintf("JET · %s Atualizado (%s)", serie, format(Sys.Date(), "%d/%m/%Y"))
    cta_url <- sprintf("%s/boletins.html?utm_source=newsletter", site_url)

    res <- disparar_para_lista(destinatarios, function(rec) {
      pref_url <- sprintf("%s/preferencias.html?token=%s", site_url, rec$manage_token)
      list(
        subject = assunto,
        html = montar_html_email(
          kicker = paste0("Estante Oficial JET · ", serie),
          titulo = titulo,
          subtitulo = subtitulo,
          corpo_texto = "A nova edição já está disponível na estante de Boletins Executivos do Jornal Econômico do Tocantins para leitura no navegador ou download direto em PDF.",
          cta_label = "Ler ou Baixar Boletim (PDF) →",
          cta_url = cta_url,
          pref_url = pref_url,
          nome_leitor = rec$name
        )
      )
    }, dry_run, sender_email, sender_name, api_key)

    if (!dry_run && !nzchar(trimws(email_teste))) {
      registrar_dispatch(ctype, ckey, assunto, res$total, res$ok, res$fail, list(file = bn, md5 = md5))
    }
    cat(sprintf("[BOLETINS] Disparo %s (%s): %d ok / %d falhas\n", serie, bn, res$ok, res$fail))
  }
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (is.character(a) && !nzchar(a[1]))) b else a

main_newsletter <- function() {
  supa_url    <- trimws(Sys.getenv("SUPABASE_URL", ""))
  supa_key    <- trimws(Sys.getenv("SUPABASE_SERVICE_ROLE_KEY", ""))
  brevo_key   <- trimws(Sys.getenv("BREVO_API_KEY", ""))
  sender_mail <- trimws(Sys.getenv("BREVO_SENDER_EMAIL", ""))
  sender_name <- trimws(Sys.getenv("BREVO_SENDER_NAME", "")) %||% "Jornal Econômico do Tocantins (JET)"
  site_url    <- sub("/+$", "", trimws(Sys.getenv("JET_SITE_URL", "")) %||% "https://lorenzocostamiranda.github.io/journal_economics")
  modo        <- tolower(trimws(Sys.getenv("JET_NL_MODO", "")) %||% "auto")
  dry_run     <- identical(tolower(trimws(Sys.getenv("JET_NL_DRY_RUN", "")) %||% "false"), "true")
  email_teste <- trimws(Sys.getenv("JET_NL_EMAIL_TESTE", ""))
  evt_name    <- tolower(trimws(Sys.getenv("JET_NL_EVENT_NAME", "")))

  cat(sprintf("[NL] Iniciando motor: modo='%s', evento='%s', dry_run=%s\n", modo, evt_name, dry_run))

  if (!nzchar(supa_url) || !nzchar(supa_key)) {
    cat("[AVISO] Secrets SUPABASE_URL / SUPABASE_SERVICE_ROLE_KEY ainda não configuradas. Encerrando sem erros.\n")
    return(invisible(NULL))
  }
  if (!dry_run && (!nzchar(brevo_key) || !nzchar(sender_mail)) && modo != "baseline") {
    cat("[AVISO] Secrets BREVO_API_KEY / BREVO_SENDER_EMAIL ainda não configuradas. Executando apenas keep-alive Supabase.\n")
    tryCatch(supa_request("GET", "subscribers?select=id&limit=1"), error = function(e) NULL)
    return(invisible(NULL))
  }

  baseline_only <- identical(modo, "baseline")

  if (modo %in% c("auto", "welcome", "all")) {
    processar_boas_vindas(site_url, dry_run, sender_mail, sender_name, brevo_key)
  }
  if (modo %in% c("auto", "feed", "all", "baseline") && evt_name != "schedule") {
    processar_feed(site_url, dry_run, email_teste, baseline_only, sender_mail, sender_name, brevo_key)
  }
  if (modo %in% c("auto", "boletins", "all", "baseline") && evt_name != "schedule") {
    processar_boletins(site_url, dry_run, email_teste, baseline_only, sender_mail, sender_name, brevo_key)
  }
}

if (!identical(Sys.getenv("JET_NL_TESTING"), "true")) {
  main_newsletter()
}
