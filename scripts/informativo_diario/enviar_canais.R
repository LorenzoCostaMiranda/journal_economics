# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — MÓDULO DE ENVIO (TELEGRAM OFICIAL)
# Canal principal 100% oficial e gratuito: Bot API do Telegram.
# Suporte secundario opcional: WhatsApp via Green-API.
# Lê exclusivamente variáveis de ambiente (GitHub Secrets) — zero segredos no código.
# ==============================================================================

enviar_post_json <- function(url, payload_list, timeout_sec = 20) {
  body_json <- enc2utf8(jsonlite::toJSON(payload_list, auto_unbox = TRUE))
  h <- curl::new_handle(
    customrequest = "POST",
    postfields = body_json,
    timeout = timeout_sec,
    ssl_verifypeer = FALSE,
    httpheader = c("Content-Type: application/json; charset=utf-8")
  )
  tryCatch({
    res <- curl::curl_fetch_memory(url, handle = h)
    txt <- rawToChar(res$content)
    Encoding(txt) <- "UTF-8"
    list(ok = (res$status_code >= 200L && res$status_code < 300L), status = res$status_code, body = txt)
  }, error = function(e) {
    list(ok = FALSE, status = 0L, body = e$message)
  })
}

enviar_telegram <- function(mensagem) {
  bot_tok <- trimws(Sys.getenv("TELEGRAM_BOT_TOKEN", ""))
  chat_id <- trimws(Sys.getenv("TELEGRAM_CHAT_ID", ""))
  if (!nzchar(bot_tok) || !nzchar(chat_id)) {
    return(list(status = "nao_configurado", ok = FALSE, detalhe = "Secrets TELEGRAM_BOT_TOKEN / TELEGRAM_CHAT_ID ausentes."))
  }
  # Envia texto UTF-8 mantendo *negrito* e _italico_ para que ao copiar do Telegram para o WhatsApp a formatacao funcione direto
  url <- sprintf("https://api.telegram.org/bot%s/sendMessage", bot_tok)
  resp <- enviar_post_json(url, list(
    chat_id = chat_id,
    text = enc2utf8(mensagem),
    disable_web_page_preview = TRUE
  ))
  if (resp$ok) {
    list(status = "enviado", ok = TRUE, detalhe = resp$body)
  } else {
    list(status = "erro", ok = FALSE, detalhe = sprintf("HTTP %d: %s", resp$status, resp$body))
  }
}

normalizar_chat_id_greenapi <- function(raw_id) {
  cid <- trimws(as.character(raw_id))
  if (!nzchar(cid)) return("")
  if (grepl("@", cid, fixed = TRUE)) return(cid)
  if (grepl("^120363", cid) || nchar(cid) >= 15L) {
    return(paste0(cid, "@g.us"))
  }
  paste0(cid, "@c.us")
}

enviar_whatsapp_greenapi <- function(mensagem) {
  id_inst  <- trimws(Sys.getenv("GREEN_API_ID", ""))
  tok_inst <- trimws(Sys.getenv("GREEN_API_TOKEN", ""))
  chat_id  <- normalizar_chat_id_greenapi(Sys.getenv("WHATSAPP_GROUP_ID", ""))
  api_base <- trimws(Sys.getenv("GREEN_API_URL", "https://api.green-api.com"))
  if (!nzchar(api_base)) api_base <- "https://api.green-api.com"
  api_base <- sub("/+$", "", api_base)

  if (!nzchar(id_inst) || !nzchar(tok_inst) || !nzchar(chat_id)) {
    return(list(status = "nao_configurado", ok = FALSE, detalhe = "Opcional Green-API nao configurado."))
  }

  url <- sprintf("%s/waInstance%s/sendMessage/%s", api_base, id_inst, tok_inst)
  resp <- enviar_post_json(url, list(chatId = chat_id, message = enc2utf8(mensagem)))
  if (resp$ok) {
    list(status = "enviado", ok = TRUE, detalhe = resp$body)
  } else {
    list(status = "erro", ok = FALSE, detalhe = sprintf("HTTP %d (%s): %s", resp$status, url, resp$body))
  }
}

despachar_canais <- function(mensagem) {
  r_tg <- enviar_telegram(mensagem)
  r_wa <- enviar_whatsapp_greenapi(mensagem)

  cat(sprintf("[TELEGRAM Oficial]   status=%s | detalhe=%s\n", r_tg$status, r_tg$detalhe))
  if (r_wa$status != "nao_configurado") {
    cat(sprintf("[WHATSAPP Green-API] status=%s | detalhe=%s\n", r_wa$status, r_wa$detalhe))
  }

  if (r_tg$status == "erro") {
    stop(sprintf("Falha no envio Telegram: %s", r_tg$detalhe))
  }
  if (r_tg$status == "nao_configurado" && r_wa$status == "erro") {
    stop(sprintf("Falha no envio WhatsApp Green-API: %s", r_wa$detalhe))
  }
  if (r_tg$status == "nao_configurado" && r_wa$status == "nao_configurado") {
    cat("[AVISO] Nenhum canal de envio configurado nos Secrets ainda (apenas arquivo salvo).\n")
  }
  list(telegram = r_tg, whatsapp = r_wa)
}
