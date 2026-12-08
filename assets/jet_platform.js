/* ==============================================================================
   JORNAL ECONÔMICO DO TOCANTINS (JET) — PLATAFORMA DO LEITOR & TELEMETRIA
   1. Cadastro/Login Opcional sem senha (Feed + Boletins FLASH e ZOOM)
   2. Telemetria leve e anônima de tráfego, tempo ativo real e downloads
   ============================================================================== */
(function (global) {
  "use strict";

  const READER_KEY = "jet_reader_profile_v1";
  const DISMISS_KEY = "jet_reader_dismissed_v1";
  const VISITOR_KEY = "jet_visitor_id_v1";
  const SESSION_KEY = "jet_session_id_v1";

  function cfg() {
    return Object.assign(
      {
        supabaseUrl: "",
        supabaseAnonKey: "",
        siteBaseUrl: "https://lorenzocostamiranda.github.io/journal_economics",
        enableTelemetryInLocalhost: false
      },
      global.JET_PLATFORM_CONFIG || {}
    );
  }

  function hasBackend() {
    const c = cfg();
    return Boolean(c.supabaseUrl && c.supabaseAnonKey && /^https?:\/\//i.test(c.supabaseUrl));
  }

  function isLocalOrAdminHost() {
    const p = window.location.pathname.toLowerCase();
    if (p.indexOf("/studio") !== -1 || p.indexOf("/analytics") !== -1 || p.indexOf("preferencias.html") !== -1) {
      return true;
    }
    const h = (window.location.hostname || "").toLowerCase();
    if (!h || h === "localhost" || h === "127.0.0.1" || window.location.protocol === "file:") {
      return !cfg().enableTelemetryInLocalhost;
    }
    return false;
  }

  function genId(prefix) {
    try {
      if (window.crypto && typeof window.crypto.randomUUID === "function") {
        return prefix + "_" + window.crypto.randomUUID();
      }
    } catch (_) {}
    return prefix + "_" + Date.now().toString(36) + "_" + Math.random().toString(36).slice(2, 10);
  }

  function esc(str) {
    return String(str == null ? "" : str)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  function loadReader() {
    try {
      const raw = localStorage.getItem(READER_KEY);
      return raw ? JSON.parse(raw) : null;
    } catch (_) {
      return null;
    }
  }

  function saveReader(profile) {
    try {
      if (profile && profile.email && profile.status !== "unsubscribed") {
        localStorage.setItem(READER_KEY, JSON.stringify(profile));
        document.body.classList.add("jet-is-subscriber");
      } else {
        localStorage.removeItem(READER_KEY);
        document.body.classList.remove("jet-is-subscriber");
      }
    } catch (_) {}
    syncAccountButtons();
  }

  function getOrCreateVisitor() {
    let isReturning = false;
    let vid = "";
    try {
      vid = localStorage.getItem(VISITOR_KEY) || "";
      if (vid) {
        isReturning = true;
      } else {
        vid = genId("v");
        localStorage.setItem(VISITOR_KEY, vid);
      }
    } catch (_) {
      vid = genId("v");
    }
    let sid = "";
    try {
      sid = sessionStorage.getItem(SESSION_KEY) || "";
      if (!sid) {
        sid = genId("s");
        sessionStorage.setItem(SESSION_KEY, sid);
      }
    } catch (_) {
      sid = genId("s");
    }
    return { visitorId: vid, sessionId: sid, isReturning: isReturning };
  }

  function detectDeviceType() {
    const w = window.innerWidth || screen.width || 1280;
    if (w <= 767) return "mobile";
    if (w <= 1024) return "tablet";
    return "desktop";
  }

  function detectPageKey() {
    const p = (window.location.pathname || "").toLowerCase();
    if (p.indexOf("news.html") !== -1) return "news";
    if (p.indexOf("boletins.html") !== -1) return "boletins";
    if (p.indexOf("agro.html") !== -1) return "agro";
    return "index";
  }

  function detectSectionKey(pageKey) {
    if (pageKey === "index") {
      const attr = document.body.getAttribute("data-jet-view");
      if (attr === "database") return "banco-de-dados";
      if (attr === "painel") {
        const act = document.querySelector(".navbar-nav .nav-link.active");
        const href = act && (act.getAttribute("data-bs-target") || act.getAttribute("href"));
        return href ? href.replace(/^#/, "") : "visao-geral";
      }
      return "inicio";
    }
    if (pageKey === "agro") {
      const act = document.querySelector(".navbar-nav .nav-link.active");
      const href = act && (act.getAttribute("data-bs-target") || act.getAttribute("href"));
      return href ? href.replace(/^#/, "") : "lavouras-e-safra";
    }
    if (pageKey === "news") return "feed";
    if (pageKey === "boletins") return "estante-boletins";
    return "geral";
  }

  function getUtmSource() {
    try {
      return new URLSearchParams(window.location.search || "").get("utm_source") || "";
    } catch (_) {
      return "";
    }
  }

  function getReferrerHost() {
    try {
      if (!document.referrer) return "direto";
      const u = new URL(document.referrer);
      if (u.hostname === window.location.hostname) return "interno";
      return u.hostname.replace(/^www\./, "") || "direto";
    } catch (_) {
      return "direto";
    }
  }

  async function callRpc(fnName, payload, keepalive) {
    if (!hasBackend()) return { ok: false, unconfigured: true };
    const c = cfg();
    const url = c.supabaseUrl.replace(/\/+$/, "") + "/rest/v1/rpc/" + fnName;
    try {
      const res = await fetch(url, {
        method: "POST",
        keepalive: Boolean(keepalive),
        headers: {
          "Content-Type": "application/json",
          "apikey": c.supabaseAnonKey,
          "Authorization": "Bearer " + c.supabaseAnonKey
        },
        body: JSON.stringify(payload || {})
      });
      if (!res.ok) return { ok: false, status: res.status };
      return await res.json();
    } catch (_) {
      return { ok: false };
    }
  }

  // ============================================================================
  // PARTE 1: TELEMETRIA DE TRÁFEGO, TEMPO ATIVO E DOWNLOADS
  // ============================================================================
  const ids = getOrCreateVisitor();
  let currentEventId = null;
  let activeSeconds = 0;
  let lastTickTs = Date.now();
  let lastFlushedSeconds = 0;
  let lastTrackSignature = "";

  function flushEngagement(useBeacon) {
    if (!currentEventId || activeSeconds <= lastFlushedSeconds || isLocalOrAdminHost()) return;
    const secToSend = Math.min(1800, Math.round(activeSeconds));
    lastFlushedSeconds = secToSend;

    const payload = {
      p_event_id: currentEventId,
      p_session_id: ids.sessionId,
      p_active_seconds: secToSend
    };

    if (useBeacon && navigator.sendBeacon && hasBackend()) {
      try {
        const c = cfg();
        const url = c.supabaseUrl.replace(/\/+$/, "") + "/rest/v1/rpc/rpc_update_engagement?apikey=" + encodeURIComponent(c.supabaseAnonKey);
        const blob = new Blob([JSON.stringify(payload)], { type: "application/json" });
        navigator.sendBeacon(url, blob);
        return;
      } catch (_) {}
    }
    callRpc("rpc_update_engagement", payload, true);
  }

  async function trackPageView(customOpts) {
    if (isLocalOrAdminHost() || !hasBackend()) return;
    const opts = customOpts || {};
    const pageKey = opts.pageKey || detectPageKey();
    const sectionKey = opts.sectionKey || detectSectionKey(pageKey);
    const postId = opts.postId || "";
    const postTitle = opts.postTitle || "";

    const sig = [pageKey, sectionKey, postId].join("|");
    if (sig === lastTrackSignature) return;
    lastTrackSignature = sig;

    if (currentEventId) flushEngagement(false);
    currentEventId = null;
    activeSeconds = 0;
    lastFlushedSeconds = 0;
    lastTickTs = Date.now();

    const r = await callRpc("rpc_track_page", {
      p_session_id: ids.sessionId,
      p_visitor_id: ids.visitorId,
      p_page_key: pageKey,
      p_section_key: sectionKey,
      p_post_id: postId,
      p_post_title: postTitle,
      p_device_type: detectDeviceType(),
      p_viewport_w: window.innerWidth || 0,
      p_referrer_host: getReferrerHost(),
      p_utm_source: getUtmSource(),
      p_is_returning: ids.isReturning
    });

    if (r && r.ok && r.event_id) {
      currentEventId = r.event_id;
    }
  }

  function classifyDownload(href, anchorEl) {
    const clean = (href || "").split("?")[0].split("#")[0];
    const parts = clean.split("/");
    const fileName = decodeURIComponent(parts[parts.length - 1] || clean);
    const extMatch = fileName.match(/\.([a-z0-9]+)$/i);
    const fileExt = extMatch ? extMatch[1].toLowerCase() : "";

    let category = "Outro";
    if (/^FLASH_/i.test(fileName) || clean.indexOf("FLASH_") !== -1) category = "Boletim FLASH";
    else if (/^ZOOM_/i.test(fileName) || clean.indexOf("ZOOM_") !== -1) category = "Boletim ZOOM";
    else if (/^FORECAST_/i.test(fileName) || clean.indexOf("FORECAST_") !== -1) category = "Boletim FORECAST";
    else if (clean.indexOf("banco_dados/") !== -1 || fileExt === "xlsx" || fileExt === "rds") {
      if (fileExt === "xlsx" || fileExt === "csv") category = "Banco de Dados Excel";
      else if (fileExt === "rds") category = "Banco de Dados R";
      else if (fileExt === "pdf") category = "Banco de Dados PDF";
    } else if (fileExt === "pdf") {
      category = "Relatório PDF";
    }

    const actionType = (anchorEl && !anchorEl.hasAttribute("download") && fileExt === "pdf")
      ? "view_pdf"
      : "download";

    return {
      fileName: fileName,
      filePath: clean,
      fileExt: fileExt,
      category: category,
      actionType: actionType
    };
  }

  function initTelemetry() {
    // Cronômetro de tempo ativo real (pausa quando aba fica oculta)
    setInterval(function () {
      const now = Date.now();
      if (document.visibilityState === "visible") {
        const delta = (now - lastTickTs) / 1000;
        if (delta > 0 && delta < 10) {
          activeSeconds += delta;
        }
      }
      lastTickTs = now;
      if (activeSeconds - lastFlushedSeconds >= 25) {
        flushEngagement(false);
      }
    }, 3000);

    document.addEventListener("visibilitychange", function () {
      lastTickTs = Date.now();
      if (document.visibilityState === "hidden") {
        flushEngagement(true);
      }
    });
    window.addEventListener("pagehide", function () {
      flushEngagement(true);
    });

    // Rastreio automático de troca de abas nos painéis Quarto / Bootstrap
    document.addEventListener("shown.bs.tab", function (ev) {
      const target = ev.target && (ev.target.getAttribute("data-bs-target") || ev.target.getAttribute("href"));
      if (target && target.startsWith("#")) {
        trackPageView({ sectionKey: target.replace(/^#/, "") });
      }
    });

    // Rastreio automático de mudança de visão na Home (Início / Banco de Dados / Painel)
    window.addEventListener("hashchange", function () {
      setTimeout(function () { trackPageView(); }, 80);
    });
    if (typeof MutationObserver === "function" && detectPageKey() === "index") {
      try {
        new MutationObserver(function () {
          trackPageView();
        }).observe(document.body, { attributes: true, attributeFilter: ["data-jet-view"] });
      } catch (_) {}
    }

    // Rastreio de cada matéria aberta no Feed
    window.addEventListener("jet:post-change", function (ev) {
      const d = (ev && ev.detail) || {};
      trackPageView({
        pageKey: "news",
        sectionKey: d.tema || "feed",
        postId: d.id || "",
        postTitle: d.titulo || ""
      });
    });

    // Rastreio global de downloads (Boletins PDF + Banco de Dados Excel/PDF/RDS)
    document.addEventListener("click", function (ev) {
      const a = ev.target && ev.target.closest("a[href]");
      if (!a) return;
      const href = a.getAttribute("href") || "";
      if (!href || href.startsWith("#") || href.startsWith("mailto:") || href.startsWith("javascript:")) return;
      const isFileLink = a.hasAttribute("download") || /\.(pdf|xlsx|xls|csv|rds|zip)(\?|#|$)/i.test(href);
      if (!isFileLink) return;
      if (isLocalOrAdminHost() || !hasBackend()) return;

      const info = classifyDownload(href, a);
      callRpc("rpc_track_download", {
        p_session_id: ids.sessionId,
        p_visitor_id: ids.visitorId,
        p_file_name: info.fileName,
        p_file_path: info.filePath,
        p_file_ext: info.fileExt,
        p_category: info.category,
        p_action_type: info.actionType,
        p_page_key: detectPageKey(),
        p_device_type: detectDeviceType()
      }, true);
    }, true);

    // Registro inicial (em news.html, o evento jet:post-change dispara na sequência caso já tenha post)
    const pk = detectPageKey();
    if (pk !== "news") {
      setTimeout(function () { trackPageView(); }, 350);
    } else {
      setTimeout(function () {
        if (!currentEventId && !lastTrackSignature) trackPageView();
      }, 1500);
    }
  }

  // ============================================================================
  // PARTE 2: UI DISCRETA DE CADASTRO / LOGIN OPCIONAL DO LEITOR
  // ============================================================================
  function createAccountButtonHtml(reader) {
    if (reader && reader.email) {
      const label = reader.name ? esc(reader.name.split(/\s+/)[0]) : "Minha Conta";
      return `<span class="jet-account-dot" aria-hidden="true"></span><span>${label}</span>`;
    }
    return `
      <svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">
        <rect x="3" y="5" width="18" height="14" rx="2"></rect>
        <polyline points="3 7 12 13 21 7"></polyline>
      </svg>
      <span>Receber por e-mail</span>`;
  }

  function syncAccountButtons() {
    const reader = loadReader();
    document.querySelectorAll(".jet-account-btn").forEach(function (btn) {
      btn.classList.toggle("is-subscribed", Boolean(reader && reader.email));
      btn.innerHTML = createAccountButtonHtml(reader);
      btn.title = reader && reader.email
        ? "Conectado como " + reader.email + " (clique para gerenciar)"
        : "Receber matérias e boletins gratuitos por e-mail (opcional)";
    });
  }

  function injectHeaderAccountButtons() {
    const reader = loadReader();

    // Barra principal de navegação (index, agro, boletins e barra mobile do Feed)
    document.querySelectorAll(".jet-eco-nav").forEach(function (nav) {
      if (nav.querySelector(".jet-account-btn")) return;
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "jet-account-btn" + (reader && reader.email ? " is-subscribed" : "");
      btn.innerHTML = createAccountButtonHtml(reader);
      btn.addEventListener("click", function () { openAuthModal(); });
      nav.appendChild(btn);
    });

    // Menu lateral direito do Feed desktop
    const rightNav = document.querySelector(".jet-right-portal-nav");
    if (rightNav && !rightNav.querySelector(".jet-account-btn")) {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "jet-account-btn" + (reader && reader.email ? " is-subscribed" : "");
      btn.innerHTML = createAccountButtonHtml(reader);
      btn.addEventListener("click", function () { openAuthModal(); });
      rightNav.appendChild(btn);
    }
  }

  async function submitSubscription(payload) {
    const email = String(payload.email || "").trim().toLowerCase();
    const name = String(payload.name || "").trim();
    const prefFeed = payload.pref_feed !== false;
    const prefBol = payload.pref_boletins_free !== false;
    const sourcePage = payload.source_page || detectPageKey();

    if (!/^[^\s@]+@[^\s@]+\.[^\s@]{2,}$/.test(email)) {
      return { ok: false, error: "Informe um e-mail válido." };
    }
    if (!prefFeed && !prefBol) {
      return { ok: false, error: "Selecione pelo menos um tipo de conteúdo (Feed ou Boletins)." };
    }

    if (hasBackend()) {
      const res = await callRpc("rpc_subscribe_reader", {
        p_email: email,
        p_name: name,
        p_pref_feed: prefFeed,
        p_pref_boletins_free: prefBol,
        p_source_page: sourcePage
      });
      if (!res || !res.ok) {
        return { ok: false, error: (res && res.error) || "Não foi possível salvar agora. Tente novamente." };
      }
      saveReader({
        email: res.email || email,
        name: res.name || name,
        pref_feed: res.pref_feed !== false,
        pref_boletins_free: res.pref_boletins_free !== false,
        status: "active",
        manage_token: res.manage_token || "",
        saved_at: new Date().toISOString()
      });
      return { ok: true, remote: true, already_existed: Boolean(res.already_existed) };
    }

    // Fallback local limpo enquanto a URL da Supabase ainda não está preenchida
    saveReader({
      email: email,
      name: name,
      pref_feed: prefFeed,
      pref_boletins_free: prefBol,
      status: "active",
      saved_at: new Date().toISOString()
    });
    return { ok: true, remote: false, already_existed: false };
  }

  function ensureAuthModal() {
    let backdrop = document.getElementById("jet-auth-backdrop");
    if (backdrop) return backdrop;

    backdrop = document.createElement("div");
    backdrop.id = "jet-auth-backdrop";
    backdrop.className = "jet-auth-backdrop";
    backdrop.setAttribute("role", "dialog");
    backdrop.setAttribute("aria-modal", "true");
    backdrop.setAttribute("aria-labelledby", "jet-auth-title");

    backdrop.innerHTML = `
      <div class="jet-auth-modal">
        <button type="button" class="jet-auth-close" aria-label="Fechar janela">✕</button>
        <span class="jet-auth-kicker">Acesso Opcional do Leitor • Sem Senha</span>
        <h2 id="jet-auth-title">Receba o JET no seu e-mail</h2>
        <p class="jet-auth-lead">Informe seu e-mail uma única vez para receber automaticamente novas matérias e boletins executivos. A leitura no portal continua 100% aberta e gratuita.</p>

        <form id="jet-auth-form" novalidate>
          <div class="jet-auth-field">
            <label for="jet-auth-email">E-mail *</label>
            <input type="email" id="jet-auth-email" required placeholder="seu@email.com.br" autocomplete="email" />
          </div>
          <div class="jet-auth-field">
            <label for="jet-auth-name">Como prefere ser chamado(a)? (opcional)</label>
            <input type="text" id="jet-auth-name" placeholder="Seu nome" autocomplete="name" />
          </div>

          <div class="jet-auth-checks">
            <label class="jet-auth-check-item">
              <input type="checkbox" id="jet-auth-pref-feed" checked />
              <span>
                <strong>Matérias do Feed Analítico</strong>
                <small>Envio automático quando publicarmos novas análises no Feed.</small>
              </span>
            </label>
            <label class="jet-auth-check-item">
              <input type="checkbox" id="jet-auth-pref-bol" checked />
              <span>
                <strong>Boletins Executivos (FLASH e ZOOM)</strong>
                <small>Novas edições de conjuntura e radiografia estrutural em PDF.</small>
              </span>
            </label>
          </div>

          <button type="submit" class="jet-auth-submit" id="jet-auth-submit">Salvar e receber por e-mail</button>
          <div class="jet-auth-status" id="jet-auth-status"></div>
        </form>

        <div class="jet-auth-foot">
          <span>Sem spam. Cancele com 1 clique em qualquer e-mail.</span>
          <button type="button" class="jet-auth-link-btn" id="jet-auth-signout" style="display:none;">Usar outro e-mail</button>
        </div>
      </div>
    `;

    document.body.appendChild(backdrop);

    const close = function () { backdrop.classList.remove("open"); };
    backdrop.querySelector(".jet-auth-close").addEventListener("click", close);
    backdrop.addEventListener("click", function (ev) {
      if (ev.target === backdrop) close();
    });
    document.addEventListener("keydown", function (ev) {
      if (ev.key === "Escape" && backdrop.classList.contains("open")) close();
    });

    const form = backdrop.querySelector("#jet-auth-form");
    const statusBox = backdrop.querySelector("#jet-auth-status");
    const submitBtn = backdrop.querySelector("#jet-auth-submit");
    const signOutBtn = backdrop.querySelector("#jet-auth-signout");

    signOutBtn.addEventListener("click", function () {
      saveReader(null);
      backdrop.querySelector("#jet-auth-email").value = "";
      backdrop.querySelector("#jet-auth-name").value = "";
      backdrop.querySelector("#jet-auth-pref-feed").checked = true;
      backdrop.querySelector("#jet-auth-pref-bol").checked = true;
      statusBox.className = "jet-auth-status";
      statusBox.textContent = "";
      signOutBtn.style.display = "none";
      backdrop.querySelector("#jet-auth-title").textContent = "Receba o JET no seu e-mail";
      submitBtn.textContent = "Salvar e receber por e-mail";
    });

    form.addEventListener("submit", async function (ev) {
      ev.preventDefault();
      statusBox.className = "jet-auth-status";
      submitBtn.disabled = true;
      const origTxt = submitBtn.textContent;
      submitBtn.textContent = "Salvando...";

      const res = await submitSubscription({
        email: backdrop.querySelector("#jet-auth-email").value,
        name: backdrop.querySelector("#jet-auth-name").value,
        pref_feed: backdrop.querySelector("#jet-auth-pref-feed").checked,
        pref_boletins_free: backdrop.querySelector("#jet-auth-pref-bol").checked,
        source_page: "modal_" + detectPageKey()
      });

      submitBtn.disabled = false;
      submitBtn.textContent = origTxt;

      if (!res.ok) {
        statusBox.className = "jet-auth-status err";
        statusBox.textContent = res.error;
        return;
      }

      statusBox.className = "jet-auth-status ok";
      statusBox.textContent = res.remote
        ? (res.already_existed
            ? "Preferências atualizadas! Você seguirá recebendo nossos envios por e-mail."
            : "Cadastro confirmado! Você receberá as próximas edições automaticamente por e-mail.")
        : "E-mail registrado neste navegador! Assim que a base Supabase for conectada no portal, este fluxo sincronizará automaticamente.";
      signOutBtn.style.display = "inline";
      submitBtn.textContent = "Atualizar preferências";
    });

    return backdrop;
  }

  function openAuthModal() {
    const backdrop = ensureAuthModal();
    const reader = loadReader();
    const emailEl = backdrop.querySelector("#jet-auth-email");
    const nameEl = backdrop.querySelector("#jet-auth-name");
    const feedEl = backdrop.querySelector("#jet-auth-pref-feed");
    const bolEl = backdrop.querySelector("#jet-auth-pref-bol");
    const titleEl = backdrop.querySelector("#jet-auth-title");
    const submitBtn = backdrop.querySelector("#jet-auth-submit");
    const signOutBtn = backdrop.querySelector("#jet-auth-signout");
    const statusBox = backdrop.querySelector("#jet-auth-status");

    statusBox.className = "jet-auth-status";
    statusBox.textContent = "";

    if (reader && reader.email) {
      titleEl.textContent = "Suas preferências de leitura";
      emailEl.value = reader.email;
      nameEl.value = reader.name || "";
      feedEl.checked = reader.pref_feed !== false;
      bolEl.checked = reader.pref_boletins_free !== false;
      submitBtn.textContent = "Atualizar preferências";
      signOutBtn.style.display = "inline";
    } else {
      titleEl.textContent = "Receba o JET no seu e-mail";
      emailEl.value = "";
      nameEl.value = "";
      feedEl.checked = true;
      bolEl.checked = true;
      submitBtn.textContent = "Salvar e receber por e-mail";
      signOutBtn.style.display = "none";
    }

    backdrop.classList.add("open");
    setTimeout(function () { if (!reader) emailEl.focus(); }, 60);
  }

  function renderInlineCard(mountId, opts) {
    const mount = document.getElementById(mountId);
    if (!mount || mount.dataset.jetMounted === "1") return;
    mount.dataset.jetMounted = "1";
    const o = opts || {};

    mount.innerHTML = `
      <aside class="jet-inline-sub-card ${o.compact ? "compact" : ""}" aria-label="Receber conteúdos do JET por e-mail">
        <div class="jet-inline-sub-row">
          <div class="jet-inline-sub-copy">
            <span class="jet-inline-sub-kicker">${esc(o.kicker || "Edição por E-mail · Opcional")}</span>
            <h3>${esc(o.title || "Receba nossas análises sem precisar voltar ao site todo dia")}</h3>
            <p>${esc(o.desc || "Informe seu e-mail uma única vez para receber automaticamente novas matérias do Feed e os boletins executivos FLASH e ZOOM.")}</p>
          </div>
          <form class="jet-inline-sub-form" novalidate>
            <div class="jet-inline-input-group">
              <input type="email" required placeholder="seu@email.com.br" aria-label="Seu melhor e-mail" />
              <button type="submit" class="jet-inline-submit">Quero receber</button>
            </div>
            <div class="jet-inline-prefs">
              <label><input type="checkbox" name="pref_feed" ${o.defaultFeed !== false ? "checked" : ""} /> Feed</label>
              <label><input type="checkbox" name="pref_bol" ${o.defaultBol !== false ? "checked" : ""} /> Boletins FLASH &amp; ZOOM</label>
              <span class="jet-inline-note">Grátis · Cancele quando quiser</span>
            </div>
            <div class="jet-inline-feedback"></div>
          </form>
        </div>
      </aside>
    `;

    const form = mount.querySelector("form");
    const emailIn = mount.querySelector("input[type='email']");
    const feedIn = mount.querySelector("input[name='pref_feed']");
    const bolIn = mount.querySelector("input[name='pref_bol']");
    const submitBtn = mount.querySelector(".jet-inline-submit");
    const fb = mount.querySelector(".jet-inline-feedback");

    form.addEventListener("submit", async function (ev) {
      ev.preventDefault();
      fb.style.display = "none";
      fb.classList.remove("error");
      submitBtn.disabled = true;
      const orig = submitBtn.textContent;
      submitBtn.textContent = "Salvando...";

      const res = await submitSubscription({
        email: emailIn.value,
        pref_feed: feedIn.checked,
        pref_boletins_free: bolIn.checked,
        source_page: o.source || detectPageKey()
      });

      submitBtn.disabled = false;
      submitBtn.textContent = orig;

      if (!res.ok) {
        fb.classList.add("error");
        fb.textContent = res.error;
        fb.style.display = "block";
        return;
      }

      fb.textContent = "Pronto! E-mail confirmado com sucesso.";
      fb.style.display = "block";
    });
  }

  function injectInlineBoxes() {
    renderInlineCard("jet-inline-sub-feed", {
      kicker: "Newsletter Editorial · Gratuita",
      title: "Receba as próximas análises do Feed direto no seu e-mail",
      desc: "Deixe seu e-mail uma vez e não se preocupe em perder novas notas conjunturais nem os boletins FLASH e ZOOM.",
      source: "inline_feed"
    });

    renderInlineCard("jet-inline-sub-boletins", {
      kicker: "Alerta de Novas Edições · FLASH & ZOOM",
      title: "Seja avisado quando sair um novo Boletim FLASH ou ZOOM",
      desc: "Enviamos automaticamente o aviso e o link da nova edição em PDF para sua caixa de entrada.",
      source: "inline_boletins"
    });

    renderInlineCard("jet-inline-sub-home", {
      kicker: "Assinatura Opcional · Sem Senha",
      title: "Acompanhe a economia do Tocantins direto no seu e-mail",
      desc: "Cadastro rápido e sem senha: receba novas publicações do Feed Analítico e os boletins executivos gratuitos FLASH e ZOOM.",
      source: "inline_home",
      compact: true
    });
  }

  function mountAllUi() {
    injectHeaderAccountButtons();
    injectInlineBoxes();
    syncAccountButtons();
  }

  function init() {
    const reader = loadReader();
    if (reader && reader.email) {
      document.body.classList.add("jet-is-subscriber");
    }
    try {
      if (sessionStorage.getItem(DISMISS_KEY) === "1") {
        document.body.classList.add("jet-sub-dismissed");
      }
    } catch (_) {}

    mountAllUi();
    // Garante montagem mesmo quando a barra/home forem criadas em DOMContentLoaded (index.html)
    document.addEventListener("DOMContentLoaded", mountAllUi);
    window.addEventListener("load", mountAllUi);
    setTimeout(mountAllUi, 200);
    initTelemetry();
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }

  global.JETPlatform = {
    openAccountModal: openAuthModal,
    trackPageView: trackPageView,
    getReaderProfile: loadReader
  };
})(window);
