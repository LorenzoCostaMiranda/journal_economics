/* ==============================================================================
   LASTRO NORTE ANALYTICS & AUDIÊNCIA — MÓDULO INTEGRADO AO LASTRO NORTE STUDIO
   Compartilha automaticamente o token único salvo no Studio quando configurado,
   ou aceita token próprio / Modo Demonstração dentro da aba 3.
   ============================================================================== */
(function (global) {
  "use strict";

  const STORAGE_KEY = "ln_analytics_auth_v1";

  let state = {
    granularity: "day",
    daysBack: 30,
    demoMode: false,
    data: null,
    charts: {},
    mounted: false,
    loadedOnce: false
  };

  function getStoredAuth() {
    try {
      const raw = localStorage.getItem(STORAGE_KEY);
      return raw ? JSON.parse(raw) : {};
    } catch (_) {
      return {};
    }
  }

  function saveStoredAuth(obj) {
    try {
      const prev = getStoredAuth();
      localStorage.setItem(STORAGE_KEY, JSON.stringify(Object.assign({}, prev, obj)));
    } catch (_) {}
  }

  // Reaproveita automaticamente o token já informado no Studio (acesso com 1 token único)
  function getStudioToken() {
    try {
      if (global.LNStudioStorage && typeof global.LNStudioStorage.getConfig === "function") {
        return (global.LNStudioStorage.getConfig().token || "").trim();
      }
      const raw = localStorage.getItem("ln_feed_studio_config_v1");
      if (raw) return (JSON.parse(raw).token || "").trim();
    } catch (_) {}
    return "";
  }

  function resolveBackendConfig() {
    const stored = getStoredAuth();
    const pub = global.LN_PLATFORM_CONFIG || {};
    const studioTok = getStudioToken();
    return {
      supabaseUrl: (stored.supabaseUrl || pub.supabaseUrl || "").trim().replace(/\/+$/, ""),
      supabaseAnonKey: (stored.supabaseAnonKey || pub.supabaseAnonKey || "").trim(),
      token: (stored.token || studioTok || "").trim()
    };
  }

  async function callRpc(fnName, payload, supaUrl, anonKey) {
    const res = await fetch(supaUrl + "/rest/v1/rpc/" + fnName, {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        "apikey": anonKey,
        "Authorization": "Bearer " + anonKey
      },
      body: JSON.stringify(payload || {})
    });
    if (!res.ok) {
      const txt = await res.text().catch(() => "");
      throw new Error("Erro HTTP " + res.status + ": " + txt.slice(0, 120));
    }
    return res.json();
  }

  function fmtInt(n) {
    return Number(n || 0).toLocaleString("pt-BR");
  }

  function fmtDuration(sec) {
    const s = Math.max(0, Math.round(Number(sec || 0)));
    const m = Math.floor(s / 60);
    const r = s % 60;
    if (m === 0) return r + "s";
    return m + "m " + (r < 10 ? "0" : "") + r + "s";
  }

  function fmtDelta(cur, prev) {
    const c = Number(cur || 0);
    const p = Number(prev || 0);
    if (p <= 0) return c > 0 ? '<span class="up">▲ +100%</span> vs. anterior' : "Sem base anterior";
    const pct = ((c - p) / p) * 100;
    const cls = pct >= 0 ? "up" : "down";
    const arrow = pct >= 0 ? "▲ +" : "▼ ";
    return `<span class="${cls}">${arrow}${pct.toFixed(1).replace(".", ",")}%</span> vs. anterior`;
  }

  function esc(str) {
    return String(str == null ? "" : str)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  function buildDemoData(granularity) {
    const seriesByGran = {
      day: [
        { label: "09/11", pageviews: 112, visitors: 74, avg_sec: 165 },
        { label: "13/11", pageviews: 138, visitors: 92, avg_sec: 184 },
        { label: "17/11", pageviews: 165, visitors: 108, avg_sec: 190 },
        { label: "21/11", pageviews: 149, visitors: 96, avg_sec: 172 },
        { label: "25/11", pageviews: 218, visitors: 141, avg_sec: 215 },
        { label: "29/11", pageviews: 254, visitors: 168, avg_sec: 228 },
        { label: "03/12", pageviews: 291, visitors: 189, avg_sec: 235 },
        { label: "08/12", pageviews: 342, visitors: 224, avg_sec: 248 }
      ],
      month: [
        { label: "07/2026", pageviews: 1890, visitors: 1120, avg_sec: 175 },
        { label: "08/2026", pageviews: 2310, visitors: 1390, avg_sec: 188 },
        { label: "09/2026", pageviews: 2680, visitors: 1610, avg_sec: 196 },
        { label: "10/2026", pageviews: 3140, visitors: 1880, avg_sec: 212 },
        { label: "11/2026", pageviews: 3890, visitors: 2290, avg_sec: 225 },
        { label: "12/2026", pageviews: 4240, visitors: 2540, avg_sec: 238 }
      ],
      semester: [
        { label: "S1/2025", pageviews: 6420, visitors: 3810, avg_sec: 160 },
        { label: "S2/2025", pageviews: 9150, visitors: 5490, avg_sec: 182 },
        { label: "S1/2026", pageviews: 13400, visitors: 7920, avg_sec: 205 },
        { label: "S2/2026", pageviews: 18150, visitors: 10830, avg_sec: 226 }
      ],
      year: [
        { label: "2024", pageviews: 8400, visitors: 4900, avg_sec: 145 },
        { label: "2025", pageviews: 15570, visitors: 9300, avg_sec: 174 },
        { label: "2026", pageviews: 31550, visitors: 18750, avg_sec: 219 }
      ]
    };

    const subsByGran = {
      day: [
        { label: "13/11", signups: 6 },
        { label: "17/11", signups: 9 },
        { label: "21/11", signups: 8 },
        { label: "25/11", signups: 14 },
        { label: "29/11", signups: 17 },
        { label: "03/12", signups: 21 },
        { label: "08/12", signups: 24 }
      ],
      month: [
        { label: "07/2026", signups: 24 },
        { label: "08/2026", signups: 38 },
        { label: "09/2026", signups: 49 },
        { label: "10/2026", signups: 66 },
        { label: "11/2026", signups: 92 },
        { label: "12/2026", signups: 118 }
      ],
      semester: [
        { label: "S1/2026", signups: 142 },
        { label: "S2/2026", signups: 387 }
      ],
      year: [
        { label: "2025", signups: 118 },
        { label: "2026", signups: 529 }
      ]
    };

    return {
      ok: true,
      granularity: granularity,
      kpis: {
        pageviews: granularity === "year" ? 31550 : granularity === "semester" ? 18150 : granularity === "month" ? 18150 : 4860,
        prev_pageviews: granularity === "year" ? 15570 : 3920,
        unique_visitors: granularity === "year" ? 18750 : granularity === "month" ? 10830 : 2890,
        prev_unique_visitors: granularity === "year" ? 9300 : 2410,
        returning_pct: 38.4,
        avg_session_sec: 234,
        prev_avg_session_sec: 201,
        avg_page_sec: 148,
        downloads_total: granularity === "year" ? 4120 : 684,
        prev_downloads_total: granularity === "year" ? 2180 : 532,
        subscribers_active: 529,
        subscribers_new: 99,
        subscribers_unsub: 11,
        subscribers_feed: 486,
        subscribers_boletins: 441
      },
      traffic_series: seriesByGran[granularity] || seriesByGran.day,
      subscribers_series: subsByGran[granularity] || subsByGran.day,
      downloads_ranking: [
        { file_name: "FLASH_Conjuntura_Agropecuaria_TO.pdf", category: "Boletim FLASH", downloads: 148, views_pdf: 94, total_interactions: 242 },
        { file_name: "ZOOM_Estrutura_Agropecuaria_TO.pdf", category: "Boletim ZOOM", downloads: 116, views_pdf: 72, total_interactions: 188 },
        { file_name: "pam_tocantins.xlsx", category: "Banco de Dados Excel", downloads: 98, views_pdf: 0, total_interactions: 98 },
        { file_name: "FORECAST_Projecoes_Agropecuaria_TO_2027_2030.pdf", category: "Boletim FORECAST", downloads: 52, views_pdf: 41, total_interactions: 93 },
        { file_name: "ppm_tocantins.xlsx", category: "Banco de Dados Excel", downloads: 64, views_pdf: 0, total_interactions: 64 },
        { file_name: "conab_tocantins.xlsx", category: "Banco de Dados Excel", downloads: 49, views_pdf: 0, total_interactions: 49 },
        { file_name: "pam_tocantins.pdf", category: "Banco de Dados PDF", downloads: 28, views_pdf: 19, total_interactions: 47 },
        { file_name: "comex_agro_tocantins.rds", category: "Banco de Dados R", downloads: 21, views_pdf: 0, total_interactions: 21 }
      ],
      pages_ranking: [
        { page_key: "agro", section_key: "lavouras-e-safra", views: 1120, visitors: 690, avg_sec: 194 },
        { page_key: "news", section_key: "Lavouras", views: 940, visitors: 610, avg_sec: 226 },
        { page_key: "index", section_key: "visao-geral", views: 880, visitors: 540, avg_sec: 162 },
        { page_key: "boletins", section_key: "estante-boletins", views: 615, visitors: 420, avg_sec: 138 },
        { page_key: "index", section_key: "banco-de-dados", views: 540, visitors: 335, avg_sec: 175 },
        { page_key: "agro", section_key: "pecuaria-leite-e-abate", views: 415, visitors: 280, avg_sec: 182 },
        { page_key: "index", section_key: "financas-nacionais", views: 350, visitors: 245, avg_sec: 141 }
      ],
      posts_ranking: [
        { post_id: "2026-11-30_safra_conab_lspa", post_title: "Sucessão Soja-Milho 2ª Safra Eleva Produção do Tocantins ao Recorde de 9,23 Mi de t", views: 468, visitors: 352, avg_sec: 245 },
        { post_id: "2026-11-28_comex_agro_proj", post_title: "Agropecuária Responde por 95,2% da Pauta Exportadora e Projeta US$ 3,69 Bi até 2030", views: 344, visitors: 268, avg_sec: 218 },
        { post_id: "2026-11-25_abate_bovinos_to", post_title: "Abate Bovino e Capacidade Frigorífica Ganham Tração nos Polos do Araguaia", views: 279, visitors: 214, avg_sec: 196 },
        { post_id: "2026-11-20_emprego_agro_to", post_title: "Agropecuária Mantém Saldo Positivo no Novo CAGED e Amplia Formalização Rural", views: 215, visitors: 171, avg_sec: 184 }
      ],
      devices: [
        { device_type: "desktop", total: 2770 },
        { device_type: "mobile", total: 1895 },
        { device_type: "tablet", total: 195 }
      ],
      referrers: [
        { source_label: "direto", views: 1820, visitors: 1090 },
        { source_label: "campanha:newsletter", views: 1180, visitors: 785 },
        { source_label: "google.com", views: 940, visitors: 660 },
        { source_label: "t.me", views: 540, visitors: 370 },
        { source_label: "instagram.com", views: 380, visitors: 295 }
      ],
      dispatches: [
        { content_type: "feed", subject: "Lastro Norte Feed · Sucessão Soja-Milho 2ª Safra Eleva Produção do Tocantins", recipients_count: 482, sent_ok: 480, sent_fail: 2, sent_at: "2026-11-30T14:22:00Z" },
        { content_type: "boletim_flash", subject: "Lastro Norte · Boletim FLASH Atualizado (28/11/2026)", recipients_count: 438, sent_ok: 437, sent_fail: 1, sent_at: "2026-11-28T18:05:00Z" },
        { content_type: "boletim_zoom", subject: "Lastro Norte · Boletim ZOOM Atualizado (24/11/2026)", recipients_count: 421, sent_ok: 421, sent_fail: 0, sent_at: "2026-11-24T15:10:00Z" }
      ]
    };
  }

  function destroyChart(id) {
    if (state.charts[id]) {
      try { state.charts[id].destroy(); } catch (_) {}
      delete state.charts[id];
    }
  }

  function resizeAllCharts() {
    Object.keys(state.charts).forEach(k => {
      try { state.charts[k].resize(); } catch (_) {}
    });
  }

  function renderDashboard(data) {
    state.data = data;
    const k = data.kpis || {};

    document.getElementById("kpi-pv").textContent = fmtInt(k.pageviews);
    document.getElementById("kpi-pv-sub").innerHTML = fmtDelta(k.pageviews, k.prev_pageviews);

    document.getElementById("kpi-uv").textContent = fmtInt(k.unique_visitors);
    document.getElementById("kpi-uv-sub").textContent = `${Number(k.returning_pct || 0).toFixed(1).replace(".", ",")}% leitores recorrentes`;

    document.getElementById("kpi-time").textContent = fmtDuration(k.avg_session_sec);
    document.getElementById("kpi-time-sub").textContent = `Média de ${fmtDuration(k.avg_page_sec)} por página/aba`;

    document.getElementById("kpi-subs").textContent = fmtInt(k.subscribers_active);
    document.getElementById("kpi-subs-sub").innerHTML = `<span class="up">+${fmtInt(k.subscribers_new)}</span> novos · ${fmtInt(k.subscribers_unsub)} saídas`;

    document.getElementById("kpi-dl").textContent = fmtInt(k.downloads_total);
    document.getElementById("kpi-dl-sub").innerHTML = fmtDelta(k.downloads_total, k.prev_downloads_total);

    const devs = Array.isArray(data.devices) ? data.devices : [];
    const totalDevs = devs.reduce((s, d) => s + Number(d.total || 0), 0);
    const mobRow = devs.find(d => d.device_type === "mobile");
    const deskRow = devs.find(d => d.device_type === "desktop");
    const mobPct = totalDevs > 0 ? ((Number(mobRow ? mobRow.total : 0) / totalDevs) * 100) : 0;
    document.getElementById("kpi-mob").textContent = mobPct.toFixed(1).replace(".", ",") + "%";
    document.getElementById("kpi-mob-sub").textContent = `Desktop: ${fmtInt(deskRow ? deskRow.total : 0)} acessos`;

    const granNames = { day: "Diário (últimos 30 dias)", month: "Mensal (12 meses)", semester: "Semestral", year: "Anual" };
    document.getElementById("traffic-subtitle").textContent = `Recorte ${granNames[state.granularity] || ""} — Pageviews e Visitantes Únicos`;

    const ts = Array.isArray(data.traffic_series) ? data.traffic_series : [];
    destroyChart("traffic");
    state.charts.traffic = new Chart(document.getElementById("chart-traffic"), {
      data: {
        labels: ts.map(r => r.label),
        datasets: [
          {
            type: "bar",
            label: "Pageviews",
            data: ts.map(r => Number(r.pageviews || 0)),
            backgroundColor: "rgba(15, 37, 55, 0.85)",
            borderRadius: 5,
            order: 2
          },
          {
            type: "line",
            label: "Visitantes Únicos",
            data: ts.map(r => Number(r.visitors || 0)),
            borderColor: "#c8942b",
            backgroundColor: "#c8942b",
            borderWidth: 2.5,
            tension: 0.25,
            pointRadius: 3.5,
            order: 1
          }
        ]
      },
      options: {
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { position: "top", align: "end" } },
        scales: { y: { beginAtZero: true } }
      }
    });

    destroyChart("devices");
    const devLabels = devs.map(d => d.device_type === "mobile" ? "Celular" : d.device_type === "tablet" ? "Tablet" : "Desktop");
    state.charts.devices = new Chart(document.getElementById("chart-devices"), {
      type: "doughnut",
      data: {
        labels: devLabels.length ? devLabels : ["Sem dados"],
        datasets: [{
          data: devs.length ? devs.map(d => Number(d.total || 0)) : [1],
          backgroundColor: ["#0f2537", "#c8942b", "#64748b"],
          borderWidth: 2,
          borderColor: "#ffffff"
        }]
      },
      options: {
        responsive: true,
        maintainAspectRatio: false,
        cutout: "62%",
        plugins: { legend: { position: "right" } }
      }
    });

    const refs = Array.isArray(data.referrers) ? data.referrers : [];
    document.getElementById("tbody-referrers").innerHTML = refs.length
      ? refs.map(r => `<tr><td><strong>${esc(r.source_label)}</strong></td><td>${fmtInt(r.views)}</td><td>${fmtInt(r.visitors)}</td></tr>`).join("")
      : '<tr><td colspan="3">Sem acessos registrados no período.</td></tr>';

    const dls = Array.isArray(data.downloads_ranking) ? data.downloads_ranking : [];
    const top8Dl = dls.slice(0, 8);
    destroyChart("downloads");
    state.charts.downloads = new Chart(document.getElementById("chart-downloads"), {
      type: "bar",
      data: {
        labels: top8Dl.map(d => d.file_name.length > 34 ? d.file_name.slice(0, 32) + "..." : d.file_name),
        datasets: [{
          label: "Downloads + Leituras PDF",
          data: top8Dl.map(d => Number(d.total_interactions || d.downloads || 0)),
          backgroundColor: top8Dl.map(d => String(d.category || "").indexOf("Boletim") !== -1 ? "#c8942b" : "#0f2537"),
          borderRadius: 5
        }]
      },
      options: {
        indexAxis: "y",
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { display: false } },
        scales: { x: { beginAtZero: true } }
      }
    });

    renderDownloadsTable();

    const pages = Array.isArray(data.pages_ranking) ? data.pages_ranking : [];
    const pageMap = { index: "Início / Painel TO", agro: "Painel Agropecuário", news: "Feed Analítico", boletins: "Boletins PDF" };
    document.getElementById("tbody-pages").innerHTML = pages.length
      ? pages.map(p => `
        <tr>
          <td><span class="an-badge">${esc(pageMap[p.page_key] || p.page_key)}</span></td>
          <td>${esc(p.section_key || "geral")}</td>
          <td>${fmtInt(p.views)}</td>
          <td>${fmtInt(p.visitors)}</td>
          <td><strong>${fmtDuration(p.avg_sec)}</strong></td>
        </tr>`).join("")
      : '<tr><td colspan="5">Sem medições de páginas no período.</td></tr>';

    const posts = Array.isArray(data.posts_ranking) ? data.posts_ranking : [];
    document.getElementById("tbody-posts").innerHTML = posts.length
      ? posts.map(p => `
        <tr>
          <td><strong>${esc(p.post_title || p.post_id)}</strong></td>
          <td>${fmtInt(p.views)}</td>
          <td>${fmtInt(p.visitors)}</td>
          <td><strong>${fmtDuration(p.avg_sec)}</strong></td>
        </tr>`).join("")
      : '<tr><td colspan="4">Nenhuma leitura de matéria registrada ainda.</td></tr>';

    document.getElementById("an-sub-breakdown").innerHTML = `
      <span class="an-pref-pill">Feed Analítico: <strong>${fmtInt(k.subscribers_feed)}</strong></span>
      <span class="an-pref-pill">Boletins FLASH &amp; ZOOM: <strong>${fmtInt(k.subscribers_boletins)}</strong></span>
      <span class="an-pref-pill">Total Ativo: <strong>${fmtInt(k.subscribers_active)}</strong></span>
    `;

    const ss = Array.isArray(data.subscribers_series) ? data.subscribers_series : [];
    destroyChart("subscribers");
    state.charts.subscribers = new Chart(document.getElementById("chart-subscribers"), {
      type: "bar",
      data: {
        labels: ss.map(r => r.label),
        datasets: [{
          label: "Novos E-mails Cadastrados",
          data: ss.map(r => Number(r.signups || 0)),
          backgroundColor: "#15803d",
          borderRadius: 5
        }]
      },
      options: {
        responsive: true,
        maintainAspectRatio: false,
        plugins: { legend: { display: false } },
        scales: { y: { beginAtZero: true } }
      }
    });

    const disps = Array.isArray(data.dispatches) ? data.dispatches : [];
    const dispLabel = { feed: "Feed", boletim_flash: "FLASH", boletim_zoom: "ZOOM", welcome: "Boas-vindas" };
    document.getElementById("tbody-dispatches").innerHTML = disps.length
      ? disps.map(d => `
        <tr>
          <td><span class="an-badge gold">${esc(dispLabel[d.content_type] || d.content_type)}</span></td>
          <td>${esc(d.subject)}</td>
          <td><span class="an-badge green">${fmtInt(d.sent_ok)}</span></td>
          <td>${fmtInt(d.sent_fail)}</td>
          <td>${d.sent_at ? new Date(d.sent_at).toLocaleDateString("pt-BR") : "--"}</td>
        </tr>`).join("")
      : '<tr><td colspan="5">Nenhum disparo registrado ainda.</td></tr>';
  }

  function renderDownloadsTable() {
    if (!state.data) return;
    const dls = Array.isArray(state.data.downloads_ranking) ? state.data.downloads_ranking : [];
    const cat = document.getElementById("dl-cat-filter").value || "ALL";
    const q = (document.getElementById("dl-search").value || "").trim().toLowerCase();

    const filtered = dls.filter(d => {
      const okCat = cat === "ALL" || d.category === cat;
      const okQ = !q || String(d.file_name || "").toLowerCase().includes(q) || String(d.category || "").toLowerCase().includes(q);
      return okCat && okQ;
    });

    document.getElementById("tbody-downloads").innerHTML = filtered.length
      ? filtered.map(d => `
        <tr>
          <td><strong>${esc(d.file_name)}</strong></td>
          <td><span class="an-badge">${esc(d.category)}</span></td>
          <td>${fmtInt(d.downloads)}</td>
          <td>${fmtInt(d.views_pdf)}</td>
          <td><strong>${fmtInt(d.total_interactions)}</strong></td>
        </tr>`).join("")
      : '<tr><td colspan="5">Nenhum download encontrado para este filtro.</td></tr>';
  }

  function setUiMode(mode) {
    const pill = document.getElementById("an-conn-pill");
    const lockWrap = document.getElementById("an-lock-wrap");
    const dash = document.getElementById("an-dashboard");
    const demoBanner = document.getElementById("an-demo-banner");
    if (!pill || !lockWrap || !dash) return;

    if (mode === "online") {
      pill.className = "an-status-pill online";
      pill.textContent = "Conectado (Token válido)";
      lockWrap.classList.add("an-hidden");
      dash.classList.remove("an-hidden");
      demoBanner.classList.add("an-hidden");
    } else if (mode === "demo") {
      pill.className = "an-status-pill demo";
      pill.textContent = "Modo Demonstração";
      lockWrap.classList.add("an-hidden");
      dash.classList.remove("an-hidden");
      demoBanner.classList.remove("an-hidden");
    } else {
      pill.className = "an-status-pill locked";
      pill.textContent = "Aguardando Token";
      lockWrap.classList.remove("an-hidden");
      dash.classList.add("an-hidden");
      demoBanner.classList.add("an-hidden");
    }
  }

  function showAuthError(msg) {
    const box = document.getElementById("an-auth-err");
    if (!box) return;
    box.textContent = msg;
    box.classList.remove("an-hidden");
  }

  async function loadLiveDashboard() {
    if (state.demoMode) {
      renderDashboard(buildDemoData(state.granularity));
      setUiMode("demo");
      state.loadedOnce = true;
      setTimeout(resizeAllCharts, 40);
      return;
    }

    const cfg = resolveBackendConfig();
    if (!cfg.supabaseUrl || !cfg.supabaseAnonKey || !cfg.token) {
      setUiMode("locked");
      return;
    }

    try {
      const data = await callRpc(
        "rpc_admin_dashboard",
        {
          p_admin_token: cfg.token,
          p_granularity: state.granularity,
          p_days_back: state.daysBack
        },
        cfg.supabaseUrl,
        cfg.supabaseAnonKey
      );
      if (!data || !data.ok) {
        setUiMode("locked");
        showAuthError((data && data.error) || "Token inválido ou não corresponde ao hash salvo em admin_settings.");
        return;
      }
      renderDashboard(data);
      setUiMode("online");
      state.loadedOnce = true;
      setTimeout(resizeAllCharts, 40);
    } catch (err) {
      setUiMode("locked");
      showAuthError(err && err.message ? err.message : "Erro ao consultar Supabase.");
    }
  }

  async function exportSubscribersCsv() {
    if (state.demoMode) {
      alert("No Modo Demonstração não há lista real de e-mails para exportar.");
      return;
    }
    const cfg = resolveBackendConfig();
    if (!cfg.supabaseUrl || !cfg.supabaseAnonKey || !cfg.token) return;
    try {
      const res = await callRpc("rpc_admin_export_subscribers", { p_admin_token: cfg.token }, cfg.supabaseUrl, cfg.supabaseAnonKey);
      if (!res || !res.ok) {
        alert((res && res.error) || "Falha ao exportar.");
        return;
      }
      const rows = Array.isArray(res.subscribers) ? res.subscribers : [];
      const header = ["email", "name", "status", "pref_feed", "pref_boletins_free", "plan_tier", "source_page", "created_at"];
      const csvLines = [header.join(";")].concat(
        rows.map(r => header.map(h => '"' + String(r[h] == null ? "" : r[h]).replace(/"/g, '""') + '"').join(";"))
      );
      const blob = new Blob(["\ufeff" + csvLines.join("\n")], { type: "text/csv;charset=utf-8;" });
      const url = URL.createObjectURL(blob);
      const a = document.createElement("a");
      a.href = url;
      a.download = "assinantes_lastro_norte_" + new Date().toISOString().slice(0, 10) + ".csv";
      document.body.appendChild(a);
      a.click();
      a.remove();
      URL.revokeObjectURL(url);
    } catch (_) {
      alert("Erro de rede ao exportar assinantes.");
    }
  }

  function initPanel() {
    if (state.mounted || !document.getElementById("env-analytics")) return;
    state.mounted = true;

    const cfg = resolveBackendConfig();
    const urlInput = document.getElementById("in-supa-url");
    const anonInput = document.getElementById("in-supa-anon");
    const tokInput = document.getElementById("in-an-token");
    if (urlInput) urlInput.value = cfg.supabaseUrl;
    if (anonInput) anonInput.value = cfg.supabaseAnonKey;
    if (tokInput && cfg.token) tokInput.value = cfg.token;

    document.querySelectorAll(".an-gran-btn").forEach(btn => {
      btn.addEventListener("click", function () {
        document.querySelectorAll(".an-gran-btn").forEach(b => b.classList.remove("active"));
        this.classList.add("active");
        state.granularity = this.getAttribute("data-gran") || "day";
        state.daysBack = parseInt(this.getAttribute("data-days") || "30", 10);
        loadLiveDashboard();
      });
    });

    document.getElementById("dl-cat-filter").addEventListener("change", renderDownloadsTable);
    document.getElementById("dl-search").addEventListener("input", renderDownloadsTable);
    document.getElementById("btn-an-refresh").addEventListener("click", loadLiveDashboard);
    document.getElementById("btn-export-subs").addEventListener("click", exportSubscribersCsv);

    const openLockFn = function () {
      state.demoMode = false;
      const errBox = document.getElementById("an-auth-err");
      if (errBox) errBox.classList.add("an-hidden");
      const curCfg = resolveBackendConfig();
      if (tokInput && curCfg.token) tokInput.value = curCfg.token;
      if (urlInput && curCfg.supabaseUrl) urlInput.value = curCfg.supabaseUrl;
      if (anonInput && curCfg.supabaseAnonKey) anonInput.value = curCfg.supabaseAnonKey;
      setUiMode("locked");
    };

    document.getElementById("btn-an-auth").addEventListener("click", openLockFn);
    document.getElementById("btn-demo-connect").addEventListener("click", openLockFn);

    document.getElementById("btn-enter-demo").addEventListener("click", function () {
      state.demoMode = true;
      loadLiveDashboard();
    });

    document.getElementById("an-auth-form").addEventListener("submit", async function (ev) {
      ev.preventDefault();
      document.getElementById("an-auth-err").classList.add("an-hidden");

      const token = (tokInput.value || "").trim() || getStudioToken();
      const supaUrl = (urlInput.value || "").trim().replace(/\/+$/, "");
      const anonKey = (anonInput.value || "").trim();

      if (!token) {
        showAuthError("Informe o Token de acesso (pode ser o mesmo Token configurado para o Studio).");
        return;
      }
      if (!supaUrl || !anonKey) {
        showAuthError("Preencha a URL e a Anon Key da Supabase (abaixo em Configuração da Supabase) ou clique em Modo Demonstração.");
        return;
      }

      const btn = document.getElementById("btn-verify-token");
      btn.disabled = true;
      btn.textContent = "Validando...";

      try {
        const chk = await callRpc("rpc_admin_verify_token", { p_admin_token: token }, supaUrl, anonKey);
        if (!chk || !chk.ok) {
          showAuthError("Token recusado pela Supabase. Confira se o token corresponde ao hash salvo em admin_settings.");
          return;
        }
        saveStoredAuth({ token: token, supabaseUrl: supaUrl, supabaseAnonKey: anonKey });
        state.demoMode = false;
        await loadLiveDashboard();
      } catch (err) {
        showAuthError(err && err.message ? err.message : "Não foi possível conectar à Supabase.");
      } finally {
        btn.disabled = false;
        btn.textContent = "Validar Token e Entrar";
      }
    });
  }

  function onTabActivated() {
    initPanel();
    const cfg = resolveBackendConfig();
    const tokInput = document.getElementById("in-an-token");
    if (tokInput && !tokInput.value && cfg.token) tokInput.value = cfg.token;

    if (!state.loadedOnce) {
      if (state.demoMode || (cfg.supabaseUrl && cfg.supabaseAnonKey && cfg.token)) {
        loadLiveDashboard();
      } else {
        setUiMode("locked");
      }
    } else {
      setTimeout(resizeAllCharts, 40);
    }
  }

  global.LNAnalyticsPanel = {
    init: initPanel,
    onTabActivated: onTabActivated,
    refresh: loadLiveDashboard
  };

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initPanel);
  } else {
    initPanel();
  }
})(window);
