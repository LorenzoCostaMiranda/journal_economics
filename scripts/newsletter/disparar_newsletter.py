#!/usr/bin/env python3
# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — MOTOR DE NEWSLETTER AUTOMÁTICA (PYTHON 3)
# Zero dependências externas (apenas biblioteca padrão): arranca em < 1s no CI!
#   1. Novas matérias publicadas no Feed (feed/publicacoes.json)
#   2. Novos Boletins gratuitos FLASH_*.pdf e ZOOM_*.pdf (NUNCA envia FORECAST)
#   3. Boas-vindas automáticas a novos cadastrados
#   4. Modo --modo=baseline para registrar histórico sem disparo retroativo
# ==============================================================================

from __future__ import annotations

import datetime
import glob
import hashlib
import html
import json
import os
import re
import time
import urllib.error
import urllib.parse
import urllib.request
from typing import Any


def esc_html(txt: Any) -> str:
    s = "" if txt is None else str(txt)
    return html.escape(s, quote=True)


def strip_html(txt: Any) -> str:
    s = "" if txt is None else str(txt)
    s = re.sub(r"<[^>]+>", " ", s)
    s = re.sub(r"\s+", " ", s)
    return html.unescape(s).strip()


def filtrar_boletins_gratuitos(paths: list[str]) -> list[str]:
    """Seleciona exclusivamente FLASH_*.pdf e ZOOM_*.pdf; FORECAST nunca é enviado no plano gratuito."""
    out: list[str] = []
    for p in paths:
        bn = os.path.basename(p)
        if re.match(r"^(FLASH|ZOOM)_.*\.pdf$", bn, re.IGNORECASE) and not re.match(r"^FORECAST", bn, re.IGNORECASE):
            out.append(p)
    return sorted(out)


def extrair_resumo_post(post: dict[str, Any], max_chars: int = 340) -> str:
    """Extrai o lead da matéria com fallbacks em cascata — nunca retorna vazio."""
    blocos = post.get("blocos") or []
    txt = ""

    if isinstance(blocos, list):
        # 1. Prefere bloco de texto substancial (> 35 caracteres)
        for b in blocos:
            if isinstance(b, dict) and b.get("tipo") == "texto":
                cand = strip_html((b.get("dados") or {}).get("html"))
                if len(cand) > 35:
                    txt = cand
                    break
        # 2. Aceita qualquer bloco de texto não-vazio (ex.: notas rápidas / feeds curtos)
        if not txt:
            for b in blocos:
                if isinstance(b, dict) and b.get("tipo") == "texto":
                    cand = strip_html((b.get("dados") or {}).get("html"))
                    if cand:
                        txt = cand
                        break

    # 3. Fallback para subtítulo
    if not txt:
        txt = strip_html(post.get("subtitulo"))

    # 4. Fallback final garantido (jamais retorna string vazia)
    if not txt:
        titulo = strip_html(post.get("titulo"))
        if titulo:
            txt = f"Confira na íntegra a nova publicação no Jornal Econômico do Tocantins: {titulo}."
        else:
            txt = "Confira a nova publicação disponível no Feed Analítico do Jornal Econômico do Tocantins (JET)."

    if len(txt) > max_chars:
        corte = txt[:max_chars]
        esp = corte.rfind(" ")
        if esp > 120:
            corte = corte[:esp]
        txt = corte.strip() + "..."

    return txt


def montar_url_imagem_publica(capa_url: Any, site_url: str) -> str:
    u = ("" if capa_url is None else str(capa_url)).strip()
    if not u:
        return ""
    if re.match(r"^https?://", u, re.IGNORECASE):
        return u
    u = re.sub(r"^\./", "", u.replace("\\", "/"))
    return site_url.rstrip("/") + "/" + u


def montar_html_email(
    kicker: str,
    titulo: str,
    subtitulo: str,
    corpo_texto: str,
    cta_label: str,
    cta_url: str,
    pref_url: str,
    img_url: str = "",
    meta_info: str = "",
    nome_leitor: str = "",
) -> str:
    nome_limpo = (nome_leitor or "").strip()
    saudacao = f"Olá, {esc_html(nome_limpo)}," if nome_limpo else "Olá,"

    bloco_img = ""
    if img_url and img_url.strip():
        bloco_img = (
            '<tr><td style="padding:0 28px 18px 28px;">'
            f'<img src="{esc_html(img_url)}" alt="{esc_html(titulo)}" '
            'style="width:100%;max-height:290px;object-fit:cover;border-radius:8px;display:block;border:1px solid #e2e8f0;" />'
            "</td></tr>"
        )

    bloco_meta = ""
    if meta_info and meta_info.strip():
        bloco_meta = (
            f'<p style="margin:0 0 12px 0;font-size:12px;color:#64748b;font-weight:600;">{esc_html(meta_info)}</p>'
        )

    bloco_sub = ""
    if subtitulo and subtitulo.strip():
        bloco_sub = (
            f'<p style="margin:0 0 14px 0;font-size:15px;line-height:1.55;color:#334155;font-weight:600;">{esc_html(subtitulo)}</p>'
        )

    return (
        '<!DOCTYPE html><html lang="pt-BR"><head><meta charset="utf-8">'
        '<meta name="viewport" content="width=device-width,initial-scale=1"></head>'
        '<body style="margin:0;padding:0;background-color:#f4f6f9;font-family:Arial,Helvetica,sans-serif;color:#1e293b;">'
        '<table role="presentation" width="100%" cellspacing="0" cellpadding="0" style="background-color:#f4f6f9;padding:26px 12px;">'
        '<tr><td align="center">'
        '<table role="presentation" width="100%" cellspacing="0" cellpadding="0" '
        'style="max-width:610px;background-color:#ffffff;border-radius:10px;border:1px solid #cbd5e1;overflow:hidden;">'
        '<tr><td style="background-color:#0f2537;padding:18px 28px;border-bottom:3px solid #c89b3c;">'
        '<span style="display:inline-block;padding:3px 8px;border:1px solid #c89b3c;border-radius:4px;'
        'color:#c89b3c;font-family:Georgia,serif;font-weight:700;font-size:12px;letter-spacing:0.6px;margin-right:8px;">JET</span>'
        '<span style="color:#ffffff;font-family:Georgia,serif;font-size:16px;font-weight:700;vertical-align:middle;">'
        "Jornal Econômico do Tocantins</span>"
        "</td></tr>"
        '<tr><td style="padding:24px 28px 12px 28px;">'
        f'<p style="margin:0 0 8px 0;font-size:11px;font-weight:700;letter-spacing:1.2px;text-transform:uppercase;color:#9a6c11;">{esc_html(kicker)}</p>'
        f'<h1 style="margin:0 0 10px 0;font-family:Georgia,serif;font-size:24px;line-height:1.25;color:#0f2537;">{esc_html(titulo)}</h1>'
        f"{bloco_meta}"
        f"{bloco_sub}"
        "</td></tr>"
        f"{bloco_img}"
        '<tr><td style="padding:0 28px 24px 28px;">'
        f'<p style="margin:0 0 10px 0;font-size:14px;line-height:1.65;color:#334155;">{saudacao}</p>'
        f'<p style="margin:0 0 20px 0;font-size:14px;line-height:1.65;color:#334155;">{esc_html(corpo_texto)}</p>'
        f'<a href="{esc_html(cta_url)}" target="_blank" '
        'style="display:inline-block;background-color:#0f2537;color:#ffffff;text-decoration:none;'
        'padding:12px 22px;border-radius:7px;font-size:14px;font-weight:700;border-bottom:2px solid #c89b3c;">'
        f"{esc_html(cta_label)}</a>"
        "</td></tr>"
        '<tr><td style="background-color:#f8fafc;padding:16px 28px;border-top:1px solid #e2e8f0;font-size:12px;line-height:1.55;color:#64748b;">'
        "Você recebeu este e-mail porque optou por acompanhar as publicações do "
        "<strong>Jornal Econômico do Tocantins (JET)</strong>.<br>"
        f'<a href="{esc_html(pref_url)}" style="color:#0f2537;font-weight:700;text-decoration:underline;">'
        "Gerenciar preferências ou cancelar inscrição com 1 clique</a>"
        "</td></tr>"
        "</table></td></tr></table></body></html>"
    )


def _http_json(method: str, url: str, headers: dict[str, str], body: Any = None, timeout: int = 25) -> dict[str, Any]:
    data_bytes = json.dumps(body, ensure_ascii=False).encode("utf-8") if body is not None else None
    req = urllib.request.Request(url, data=data_bytes, headers=headers, method=method)
    try:
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
            parsed = None
            try:
                parsed = json.loads(raw) if raw.strip() else None
            except Exception:
                parsed = None
            return {"ok": 200 <= resp.status < 300, "status": resp.status, "raw": raw, "data": parsed}
    except urllib.error.HTTPError as e:
        raw = e.read().decode("utf-8", errors="replace") if e.fp else str(e)
        return {"ok": False, "status": e.code, "raw": raw, "data": None}
    except Exception as e:
        return {"ok": False, "status": 0, "raw": str(e), "data": None}


def supa_request(method: str, path: str, body: Any = None, supa_url: str | None = None, service_key: str | None = None) -> dict[str, Any]:
    base = (supa_url if supa_url is not None else os.environ.get("SUPABASE_URL", "")).strip().rstrip("/")
    key = (service_key if service_key is not None else os.environ.get("SUPABASE_SERVICE_ROLE_KEY", "")).strip()
    if not base or not key:
        raise RuntimeError("Secrets SUPABASE_URL / SUPABASE_SERVICE_ROLE_KEY ausentes.")
    url = f"{base}/rest/v1/{path.lstrip('/')}"
    headers = {
        "apikey": key,
        "Authorization": f"Bearer {key}",
        "Content-Type": "application/json; charset=utf-8",
        "Prefer": "return=representation",
    }
    return _http_json(method, url, headers, body=body, timeout=25)


def brevo_send_email(
    to_email: str,
    to_name: str,
    subject: str,
    html_content: str,
    sender_email: str,
    sender_name: str,
    api_key: str,
) -> dict[str, Any]:
    payload = {
        "sender": {"email": sender_email, "name": sender_name},
        "to": [{"email": to_email, "name": (to_name or "").strip() or to_email}],
        "subject": subject,
        "htmlContent": html_content,
    }
    headers = {
        "accept": "application/json",
        "content-type": "application/json; charset=utf-8",
        "api-key": api_key.strip(),
    }
    return _http_json("POST", "https://api.brevo.com/v3/smtp/email", headers, body=payload, timeout=20)


def reservar_dispatch(content_type: str, content_key: str, subject: str, details: dict[str, Any] | None = None) -> bool:
    """Reserva atômica na tabela email_dispatches (content_key UNIQUE evita duplicidade em concorrência)."""
    r = supa_request("POST", "email_dispatches", body={
        "content_type": content_type,
        "content_key": content_key,
        "subject": subject,
        "recipients_count": 0,
        "sent_ok": 0,
        "sent_fail": 0,
        "details_json": details or {},
    })
    return bool(r["ok"])


def atualizar_dispatch(content_key: str, total: int, ok_n: int, fail_n: int) -> None:
    enc_key = urllib.parse.quote(content_key, safe="")
    supa_request("PATCH", f"email_dispatches?content_key=eq.{enc_key}", body={
        "recipients_count": int(total),
        "sent_ok": int(ok_n),
        "sent_fail": int(fail_n),
    })


def buscar_assinantes(filtro_coluna: str | None = None, email_teste: str = "") -> list[dict[str, Any]]:
    et = (email_teste or "").strip().lower()
    if et:
        return [{"email": et, "name": "Teste JET", "manage_token": "00000000-0000-0000-0000-000000000000"}]
    q = "subscribers?status=eq.active&select=id,email,name,manage_token,pref_feed,pref_boletins_free,welcome_sent_at&limit=1000"
    if filtro_coluna:
        q += f"&{filtro_coluna}=eq.true"
    r = supa_request("GET", q)
    if not r["ok"] or not isinstance(r["data"], list):
        return []
    return r["data"]


def disparar_para_lista(
    destinatarios: list[dict[str, Any]],
    builder_fn,
    dry_run: bool,
    sender_email: str,
    sender_name: str,
    api_key: str,
    limite_envios: int = 280,
) -> dict[str, int]:
    if not destinatarios:
        return {"total": 0, "ok": 0, "fail": 0}
    ok_n = 0
    fail_n = 0
    cap = min(len(destinatarios), limite_envios)
    for rec in destinatarios[:cap]:
        msg = builder_fn(rec)
        if dry_run:
            print(f"[DRY-RUN] Enviaria para {rec['email']} | Assunto: {msg['subject']}")
            ok_n += 1
        else:
            resp = brevo_send_email(
                rec["email"],
                rec.get("name") or "",
                msg["subject"],
                msg["html"],
                sender_email,
                sender_name,
                api_key,
            )
            if resp["ok"]:
                ok_n += 1
            else:
                fail_n += 1
                print(f"[ERRO BREVO] {rec['email']} -> HTTP {resp['status']}: {resp['raw'][:180]}")
            time.sleep(0.08)
    return {"total": cap, "ok": ok_n, "fail": fail_n}


def processar_boas_vindas(site_url: str, dry_run: bool, sender_email: str, sender_name: str, api_key: str) -> None:
    r = supa_request(
        "GET",
        "subscribers?status=eq.active&welcome_sent_at=is.null&select=id,email,name,manage_token,pref_feed,pref_boletins_free&limit=100",
    )
    if not r["ok"] or not r["data"]:
        print("[WELCOME] Nenhum novo assinante pendente de boas-vindas.")
        return

    for rec in r["data"]:
        pref_url = f"{site_url}/preferencias.html?token={rec['manage_token']}"
        parts = []
        if rec.get("pref_feed"):
            parts.append("Matérias do Feed Analítico")
        if rec.get("pref_boletins_free"):
            parts.append("Boletins Executivos FLASH e ZOOM")
        prefs_txt = " e ".join(parts) if parts else "Atualizações JET"

        body_html = montar_html_email(
            kicker="Assinatura Confirmada",
            titulo="Bem-vindo(a) às edições por e-mail do JET",
            subtitulo=f"Você receberá automaticamente: {prefs_txt}.",
            corpo_texto=(
                "Seu endereço foi cadastrado com sucesso. Sempre que uma nova análise for publicada no Feed ou sair um "
                "novo boletim FLASH/ZOOM em PDF, enviaremos um resumo direto para sua caixa de entrada — sem necessidade "
                "de senha ou checagem diária."
            ),
            cta_label="Explorar o Feed Analítico →",
            cta_url=f"{site_url}/news.html?utm_source=welcome",
            pref_url=pref_url,
            nome_leitor=rec.get("name") or "",
        )
        if dry_run:
            print(f"[DRY-RUN WELCOME] Enviaria boas-vindas para {rec['email']}")
        else:
            resp = brevo_send_email(
                rec["email"],
                rec.get("name") or "",
                "Bem-vindo(a) ao Jornal Econômico do Tocantins (JET)",
                body_html,
                sender_email,
                sender_name,
                api_key,
            )
            if resp["ok"]:
                now_utc = datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
                supa_request("PATCH", f"subscribers?id=eq.{rec['id']}", body={"welcome_sent_at": now_utc})
            time.sleep(0.08)


def processar_feed(
    site_url: str,
    dry_run: bool,
    email_teste: str,
    baseline_only: bool,
    sender_email: str,
    sender_name: str,
    api_key: str,
) -> None:
    if not os.path.exists("feed/publicacoes.json"):
        return
    with open("feed/publicacoes.json", "r", encoding="utf-8-sig") as fh:
        posts = json.load(fh)
    if not isinstance(posts, list) or not posts:
        return

    pubs = [p for p in posts if not p.get("status") or p.get("status") == "published"]
    if not pubs:
        return
    pubs.sort(key=lambda p: (str(p.get("data_iso") or ""), str(p.get("criado_em") or "")), reverse=True)

    r_disp = supa_request("GET", "email_dispatches?content_type=eq.feed&select=content_key")
    enviados = {str(x["content_key"]) for x in (r_disp.get("data") or [])} if r_disp["ok"] else set()

    if not enviados and not (email_teste or "").strip():
        idx_base = pubs if baseline_only else pubs[1:]
        for p in idx_base:
            ckey = f"feed:{p['id']}"
            if not dry_run:
                reservar_dispatch("feed", ckey, str(p.get("titulo") or p["id"]), {"baseline": True})
            enviados.add(ckey)
        if baseline_only:
            print(f"[BASELINE FEED] {len(idx_base)} matérias antigas registradas sem envio.")
            return

    novos = [p for p in pubs if f"feed:{p['id']}" not in enviados]
    if not novos:
        print("[FEED] Nenhuma matéria nova pendente de disparo.")
        return

    destinatarios = buscar_assinantes("pref_feed", email_teste)
    if not destinatarios:
        print("[FEED] Nenhum assinante ativo para Feed no momento.")
        return

    # Processa em ordem cronológica (mais antiga pendente -> mais recente) para manter coerência
    alvos = [novos[0]] if (email_teste or "").strip() else list(reversed(novos))
    for p in alvos:
        ckey = f"feed:{p['id']}"
        titulo = str(p.get("titulo") or "Nova publicação no Feed JET")
        assunto = f"JET Feed · {titulo}"

        if not dry_run and not (email_teste or "").strip():
            # Reserva atômica impede reenvio se outra execução paralela pegou este mesmo post
            if not reservar_dispatch("feed", ckey, assunto, {"post_id": p["id"], "tema": p.get("tema")}):
                print(f"[FEED] '{p['id']}' já reservado/enviado por outra execução. Pulando.")
                continue

        resumo = extrair_resumo_post(p)
        img_url = montar_url_imagem_publica(p.get("capa_url"), site_url)
        cta_url = f"{site_url}/news.html?utm_source=newsletter#artigo-{p['id']}"
        meta_parts = [str(p.get("data_extenso") or p.get("data_iso") or "")]
        if p.get("autor"):
            meta_parts.append(f"Por {p['autor']}")
        meta_txt = " · ".join([m for m in meta_parts if m])

        def _build(rec: dict[str, Any]) -> dict[str, str]:
            pref_url = f"{site_url}/preferencias.html?token={rec['manage_token']}"
            return {
                "subject": assunto,
                "html": montar_html_email(
                    kicker=f"Feed Analítico JET · {p.get('tema') or 'Economia Regional'}",
                    titulo=titulo,
                    subtitulo=str(p.get("subtitulo") or ""),
                    corpo_texto=resumo,
                    cta_label="Ler análise completa →",
                    cta_url=cta_url,
                    pref_url=pref_url,
                    img_url=img_url,
                    meta_info=meta_txt,
                    nome_leitor=rec.get("name") or "",
                ),
            }

        res = disparar_para_lista(destinatarios, _build, dry_run, sender_email, sender_name, api_key)
        if not dry_run and not (email_teste or "").strip():
            atualizar_dispatch(ckey, res["total"], res["ok"], res["fail"])
        print(f"[FEED] Disparo '{p['id']}': {res['ok']} ok / {res['fail']} falhas (total={res['total']})")


def processar_boletins(
    site_url: str,
    dry_run: bool,
    email_teste: str,
    baseline_only: bool,
    sender_email: str,
    sender_name: str,
    api_key: str,
) -> None:
    pdfs = glob.glob("boletins/publicados/*.pdf")
    gratuitos = filtrar_boletins_gratuitos(pdfs)
    if not gratuitos:
        print("[BOLETINS] Nenhum PDF FLASH ou ZOOM encontrado.")
        return

    r_disp = supa_request("GET", "email_dispatches?content_type=in.(boletim_flash,boletim_zoom)&select=content_key")
    enviados = {str(x["content_key"]) for x in (r_disp.get("data") or [])} if r_disp["ok"] else set()

    destinatarios = buscar_assinantes("pref_boletins_free", email_teste)

    for fpath in gratuitos:
        bn = os.path.basename(fpath)
        eh_flash = bn.upper().startswith("FLASH_")
        ctype = "boletim_flash" if eh_flash else "boletim_zoom"
        serie = "Boletim FLASH" if eh_flash else "Boletim ZOOM"
        with open(fpath, "rb") as fb:
            md5 = hashlib.md5(fb.read()).hexdigest()
        ckey = f"{ctype}:{bn}:{md5[:10]}"

        if ckey in enviados:
            continue

        if baseline_only and not (email_teste or "").strip():
            if not dry_run:
                reservar_dispatch(ctype, ckey, f"Baseline {serie}", {"baseline": True, "file": bn})
            print(f"[BASELINE BOLETIM] {bn} registrado como histórico.")
            continue

        if not destinatarios:
            print(f"[BOLETINS] {bn} atualizado, mas sem assinantes ativos para boletins.")
            continue

        titulo = (
            "Nova edição do Boletim FLASH disponível (Conjuntura Agropecuária do Tocantins)"
            if eh_flash
            else "Nova edição do Boletim ZOOM disponível (Radiografia Estrutural dos 139 Municípios)"
        )
        subtitulo = (
            "Síntese executiva em PDF Widescreen 16:9 com dados atualizados de CONAB, LSPA, PTL, ABATE, POG e Comex Stat."
            if eh_flash
            else "Relatório estrutural completo em PDF Widescreen 16:9 integrando PAM, PPM, PEVS, Comex Anual, RAIS/CAGED e CNPJ Rural."
        )
        hoje_br = datetime.datetime.now(datetime.timezone(datetime.timedelta(hours=-3))).strftime("%d/%m/%Y")
        assunto = f"JET · {serie} Atualizado ({hoje_br})"
        cta_url = f"{site_url}/boletins.html?utm_source=newsletter"

        if not dry_run and not (email_teste or "").strip():
            if not reservar_dispatch(ctype, ckey, assunto, {"file": bn, "md5": md5}):
                continue

        def _build_bol(rec: dict[str, Any]) -> dict[str, str]:
            pref_url = f"{site_url}/preferencias.html?token={rec['manage_token']}"
            return {
                "subject": assunto,
                "html": montar_html_email(
                    kicker=f"Estante Oficial JET · {serie}",
                    titulo=titulo,
                    subtitulo=subtitulo,
                    corpo_texto=(
                        "A nova edição já está disponível na estante de Boletins Executivos do Jornal Econômico do Tocantins "
                        "para leitura no navegador ou download direto em PDF."
                    ),
                    cta_label="Ler ou Baixar Boletim (PDF) →",
                    cta_url=cta_url,
                    pref_url=pref_url,
                    nome_leitor=rec.get("name") or "",
                ),
            }

        res = disparar_para_lista(destinatarios, _build_bol, dry_run, sender_email, sender_name, api_key)
        if not dry_run and not (email_teste or "").strip():
            atualizar_dispatch(ckey, res["total"], res["ok"], res["fail"])
        print(f"[BOLETINS] Disparo {serie} ({bn}): {res['ok']} ok / {res['fail']} falhas")


def main_newsletter() -> None:
    supa_url = os.environ.get("SUPABASE_URL", "").strip()
    supa_key = os.environ.get("SUPABASE_SERVICE_ROLE_KEY", "").strip()
    brevo_key = os.environ.get("BREVO_API_KEY", "").strip()
    sender_mail = os.environ.get("BREVO_SENDER_EMAIL", "").strip()
    sender_name = os.environ.get("BREVO_SENDER_NAME", "").strip() or "Jornal Econômico do Tocantins (JET)"
    site_url = (os.environ.get("JET_SITE_URL", "").strip() or "https://lorenzocostamiranda.github.io/journal_economics").rstrip("/")
    modo = (os.environ.get("JET_NL_MODO", "").strip() or "auto").lower()
    dry_run = (os.environ.get("JET_NL_DRY_RUN", "").strip() or "false").lower() == "true"
    email_teste = os.environ.get("JET_NL_EMAIL_TESTE", "").strip()
    evt_name = os.environ.get("JET_NL_EVENT_NAME", "").strip().lower()

    print(f"[NL] Iniciando motor Python: modo='{modo}', evento='{evt_name}', dry_run={dry_run}")

    if not supa_url or not supa_key:
        print("[AVISO] Secrets SUPABASE_URL / SUPABASE_SERVICE_ROLE_KEY ainda não configuradas. Encerrando sem erros.")
        return
    if not dry_run and (not brevo_key or not sender_mail) and modo != "baseline":
        print("[AVISO] Secrets BREVO_API_KEY / BREVO_SENDER_EMAIL ainda não configuradas. Executando apenas keep-alive Supabase.")
        try:
            supa_request("GET", "subscribers?select=id&limit=1")
        except Exception:
            pass
        return

    baseline_only = modo == "baseline"

    if modo in {"auto", "welcome", "all"}:
        processar_boas_vindas(site_url, dry_run, sender_mail, sender_name, brevo_key)
    if modo in {"auto", "feed", "all", "baseline"} and evt_name != "schedule":
        processar_feed(site_url, dry_run, email_teste, baseline_only, sender_mail, sender_name, brevo_key)
    if modo in {"auto", "boletins", "all", "baseline"} and evt_name != "schedule":
        processar_boletins(site_url, dry_run, email_teste, baseline_only, sender_mail, sender_name, brevo_key)


if __name__ == "__main__":
    main_newsletter()
