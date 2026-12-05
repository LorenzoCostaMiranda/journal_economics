/* ==============================================================================
   JORNAL ECONÔMICO DO TOCANTINS (JET) — MOTOR INTERATIVO MOBILE (<= 991.98px)
   100% inativo em desktop (>= 992px); restaura snapshots se redimensionado.
   ============================================================================== */
(function (global) {
  "use strict";

  const MOBILE_MQ = "(max-width: 991.98px)";
  const PHONE_MQ = "(max-width: 768px)";
  const NARROW_MQ = "(max-width: 420px)";

  function isMobileViewport() {
    return window.matchMedia(MOBILE_MQ).matches;
  }
  function isPhoneViewport() {
    return window.matchMedia(PHONE_MQ).matches;
  }
  function isNarrowViewport() {
    return window.matchMedia(NARROW_MQ).matches;
  }

  function clonarSeguro(obj) {
    try {
      return JSON.parse(JSON.stringify(obj));
    } catch (_) {
      return obj;
    }
  }

  function quebrarRotulo(txt, maxLen) {
    const s = String(txt || "").trim();
    if (s.length <= maxLen) return s;
    const words = s.split(/\s+/);
    const lines = [];
    let cur = "";
    words.forEach(w => {
      if ((cur + " " + w).trim().length <= maxLen) {
        cur = (cur + " " + w).trim();
      } else {
        if (cur) lines.push(cur);
        cur = w;
      }
    });
    if (cur) lines.push(cur);
    return lines.slice(0, 3).join("<br>");
  }

  /* 1. Auto-centraliza a aba ativa nos trilhos deslizáveis */
  function centralizarAbasAtivas() {
    if (!isMobileViewport()) return;
    document.querySelectorAll(".jet-eco-nav").forEach(nav => {
      const act = nav.querySelector(".active");
      if (act && typeof act.scrollIntoView === "function") {
        try {
          act.scrollIntoView({ inline: "center", block: "nearest", behavior: "auto" });
        } catch (_) {}
      }
    });
    document.querySelectorAll("#quarto-dashboard-header .navbar-nav, .quarto-dashboard-header .navbar-nav").forEach(nav => {
      const act = nav.querySelector(".nav-link.active");
      if (act && typeof act.scrollIntoView === "function") {
        try {
          act.scrollIntoView({ inline: "center", block: "nearest", behavior: "auto" });
        } catch (_) {}
      }
    });
  }

  /* 2. Motor unificado de Plotly para Painel Agropecuário & reforço no Painel Tocantins */
  function ajustarPlotly(scopeEl) {
    if (!global.Plotly) return;
    const isMob = isPhoneViewport();
    const isNar = isNarrowViewport();
    const root = scopeEl && scopeEl.querySelectorAll ? scopeEl : document;

    root.querySelectorAll(".plotly.html-widget").forEach(el => {
      if (!el.layout || !el.data || el.data.length === 0) return;
      const rect = el.getBoundingClientRect();
      if (rect.width === 0 && !isMob) return;

      if (!el._jetMobSnapshot) {
        const t0 = el.data[0] || {};
        el._jetMobSnapshot = {
          margin: clonarSeguro(el.layout.margin || {}),
          height: el.layout.height || null,
          titleFontSize: el.layout.title && el.layout.title.font ? el.layout.title.font.size : null,
          xTickFontSize: el.layout.xaxis && el.layout.xaxis.tickfont ? el.layout.xaxis.tickfont.size : null,
          xNticks: el.layout.xaxis ? el.layout.xaxis.nticks : null,
          xTickAngle: el.layout.xaxis && typeof el.layout.xaxis.tickangle !== "undefined" ? el.layout.xaxis.tickangle : null,
          xFixed: el.layout.xaxis && typeof el.layout.xaxis.fixedrange !== "undefined" ? el.layout.xaxis.fixedrange : null,
          yTickFontSize: el.layout.yaxis && el.layout.yaxis.tickfont ? el.layout.yaxis.tickfont.size : null,
          yTickMode: el.layout.yaxis ? el.layout.yaxis.tickmode : null,
          yFixed: el.layout.yaxis && typeof el.layout.yaxis.fixedrange !== "undefined" ? el.layout.yaxis.fixedrange : null,
          legendFontSize: el.layout.legend && el.layout.legend.font ? el.layout.legend.font.size : null,
          legendY: el.layout.legend && typeof el.layout.legend.y !== "undefined" ? el.layout.legend.y : null,
          annotations: clonarSeguro(el.layout.annotations || []),
          dragmode: el.layout.dragmode || null,
          traceType: t0.type || ""
        };
      }

      if (!isMob) {
        if (el.dataset.jetMobAdjusted === "true") {
          const s = el._jetMobSnapshot;
          const restore = {
            margin: clonarSeguro(s.margin),
            height: s.height
          };
          if (s.titleFontSize !== null) restore["title.font.size"] = s.titleFontSize;
          if (s.xTickFontSize !== null) restore["xaxis.tickfont.size"] = s.xTickFontSize;
          if (s.xNticks !== null) restore["xaxis.nticks"] = s.xNticks;
          if (s.xTickAngle !== null) restore["xaxis.tickangle"] = s.xTickAngle;
          if (s.xFixed !== null) restore["xaxis.fixedrange"] = s.xFixed;
          if (s.yTickFontSize !== null) restore["yaxis.tickfont.size"] = s.yTickFontSize;
          if (s.yFixed !== null) restore["yaxis.fixedrange"] = s.yFixed;
          restore["yaxis.tickmode"] = s.yTickMode || "auto";
          restore["yaxis.tickvals"] = null;
          restore["yaxis.ticktext"] = null;
          if (s.legendFontSize !== null) restore["legend.font.size"] = s.legendFontSize;
          if (s.legendY !== null) restore["legend.y"] = s.legendY;
          if (s.dragmode !== null) restore.dragmode = s.dragmode;
          if (s.annotations && s.annotations.length > 0) restore.annotations = clonarSeguro(s.annotations);
          try {
            global.Plotly.relayout(el, restore);
            global.Plotly.Plots.resize(el);
          } catch (_) {}
          el.dataset.jetMobAdjusted = "false";
        }
        return;
      }

      const trace0 = el.data[0] || {};
      const snap = el._jetMobSnapshot;
      const update = {
        dragmode: false,
        "xaxis.fixedrange": true,
        "yaxis.fixedrange": true
      };

      if (trace0.orientation === "h") {
        const origY = Array.isArray(trace0.y) ? trace0.y : [];
        if (origY.length > 0) {
          update["yaxis.tickmode"] = "array";
          update["yaxis.tickvals"] = origY;
          update["yaxis.ticktext"] = origY.map(lbl => quebrarRotulo(lbl, isNar ? 14 : 18));
        }
        update["yaxis.automargin"] = true;
        update["margin.l"] = 8;
        update["margin.r"] = 18;
        update["margin.t"] = 30;
        update["margin.b"] = 18;
        update["yaxis.tickfont.size"] = isNar ? 9.5 : 10.5;
        update["height"] = Math.max(270, Math.min(390, origY.length * 36 + 70));
      } else if (trace0.type === "pie") {
        update["margin.l"] = 10;
        update["margin.r"] = 10;
        update["margin.t"] = 18;
        update["margin.b"] = 70;
        update["height"] = 295;
        update["legend.font.size"] = isNar ? 9.5 : 10.5;
      } else if (trace0.type === "choropleth" || trace0.type === "indicator") {
        update["margin.l"] = 8;
        update["margin.r"] = 8;
        update["height"] = 290;
      } else {
        update["margin.l"] = isNar ? 38 : 44;
        update["margin.r"] = 12;
        update["margin.t"] = 38;
        update["margin.b"] = 48;
        update["height"] = 285;
        update["xaxis.tickfont.size"] = isNar ? 8.8 : 9.5;
        update["xaxis.nticks"] = isNar ? 5 : 7;
        update["xaxis.tickangle"] = -30;
        update["yaxis.tickfont.size"] = 9.5;
        update["yaxis.automargin"] = true;
        update["legend.font.size"] = isNar ? 9.2 : 10.2;
        update["legend.y"] = 1.13;

        if (snap.annotations && snap.annotations.length > 0 && isNar && snap.annotations.length > 4) {
          const filtered = snap.annotations.filter((a, idx) => idx === 0 || idx >= snap.annotations.length - 2 || a.xref === "paper");
          update.annotations = clonarSeguro(filtered);
        }
      }

      try {
        global.Plotly.relayout(el, update);
        global.Plotly.Plots.resize(el);
        el.dataset.jetMobAdjusted = "true";
      } catch (_) {}
    });
  }

  /* 3. Gaveta recolhível de Outras Notícias & Filtros no Feed Mobile */
  function iniciarGavetaFeedMobile() {
    const ws = document.querySelector(".jet-feed-workspace");
    const rail = document.querySelector(".jet-news-rail");
    const navList = document.getElementById("feed-nav-list");
    if (!ws || !rail || document.getElementById("btn-mobile-feed-rail")) return;

    const btn = document.createElement("button");
    btn.type = "button";
    btn.id = "btn-mobile-feed-rail";
    btn.className = "jet-mobile-rail-toggle";
    btn.setAttribute("aria-expanded", "false");
    btn.innerHTML = '<span>☰ Outras Notícias &amp; Filtros por Tema</span><span class="jet-mob-pill-count">Abrir</span>';
    ws.insertBefore(btn, rail);

    const pillEl = btn.querySelector(".jet-mob-pill-count");

    function setCollapsed(collapsed) {
      rail.classList.toggle("jet-mob-collapsed", collapsed);
      btn.setAttribute("aria-expanded", collapsed ? "false" : "true");
      if (pillEl) pillEl.textContent = collapsed ? "Abrir" : "Fechar ✕";
    }

    setCollapsed(true);

    btn.addEventListener("click", function () {
      const next = !rail.classList.contains("jet-mob-collapsed");
      setCollapsed(next);
    });

    if (navList) {
      navList.addEventListener("click", function (ev) {
        if (window.innerWidth <= 1020 && ev.target && ev.target.closest(".jet-news-nav-item")) {
          setCollapsed(true);
        }
      });
    }
  }

  /* 4. Cartão Tátil no Mapa SVG do Tocantins (sem depender de hover de mouse) */
  function iniciarCartaoToqueMapaSvg() {
    const wrap = document.getElementById("to-svg-map-wrap");
    if (!wrap || wrap.dataset.mobBound === "true") return;
    wrap.dataset.mobBound = "true";

    const stage = wrap.querySelector(".to-svg-stage");
    if (!stage) return;

    const card = document.createElement("div");
    card.id = "to-svg-mobile-card";
    card.className = "to-svg-mobile-card empty";
    card.innerHTML = '<span>Toque em qualquer município no mapa para ver os dados.</span>';
    wrap.insertBefore(card, wrap.querySelector("#to-svg-tooltip") || null);

    let selectedPath = null;
    let currentVar = "soja";

    function renderSelected(p) {
      if (!p) {
        if (selectedPath) selectedPath.classList.remove("selected");
        selectedPath = null;
        card.className = "to-svg-mobile-card empty";
        card.innerHTML = '<span>Toque em qualquer município no mapa para ver os dados.</span>';
        return;
      }
      if (selectedPath && selectedPath !== p) selectedPath.classList.remove("selected");
      selectedPath = p;
      p.classList.add("selected");

      const mun = p.getAttribute("data-mun") || "Município";
      let detalhe = "";
      if (currentVar === "soja") {
        detalhe = `Soja: <strong>${p.getAttribute("data-soja") || "0"} t</strong> · Área: ${p.getAttribute("data-area") || "0"} ha`;
      } else if (currentVar === "bov") {
        detalhe = `Rebanho Bovino: <strong>${p.getAttribute("data-bov") || "0"} cabeças</strong>`;
      } else if (currentVar === "exp") {
        detalhe = `Exportações: <strong>US$ ${p.getAttribute("data-exp") || "0"} Mi</strong>`;
      } else {
        detalhe = `Focos de Queimadas: <strong>${p.getAttribute("data-quei") || "0"} focos</strong>`;
      }

      card.className = "to-svg-mobile-card";
      card.innerHTML = `<div><div style="font-weight:800;color:#facc15;font-size:0.84rem;">${mun}</div><div>${detalhe}</div></div><button type="button" class="to-svg-mobile-close" aria-label="Limpar seleção">✕</button>`;
      const clsBtn = card.querySelector(".to-svg-mobile-close");
      if (clsBtn) {
        clsBtn.addEventListener("click", function () { renderSelected(null); });
      }
    }

    wrap.querySelectorAll(".to-svg-var-btn").forEach(b => {
      b.addEventListener("click", function () {
        currentVar = this.getAttribute("data-metric") || "soja";
        if (selectedPath) renderSelected(selectedPath);
      });
    });

    wrap.addEventListener("click", function (ev) {
      const p = ev.target && ev.target.closest(".to-mun-path");
      if (p) {
        renderSelected(p);
      }
    });
  }

  /* 5. Indicador de rolagem horizontal em tabelas que excedem a largura da tela */
  function atualizarDicasScrollTabelas() {
    if (!isMobileViewport()) return;
    const seletores = [
      ".ipar-micro-tbl-wrap",
      ".mapa-tabela-scroll",
      ".mercados-table-scroll",
      ".jet-blk-tabela",
      ".dataTables_wrapper"
    ];
    document.querySelectorAll(seletores.join(", ")).forEach(box => {
      if (box.dataset.scrollHintAdded === "true") return;
      const needsScroll = (box.scrollWidth - box.clientWidth) > 12;
      if (!needsScroll) return;
      box.dataset.scrollHintAdded = "true";
      const hint = document.createElement("div");
      hint.className = "jet-table-scroll-hint";
      hint.textContent = "← Deslize lateralmente para ver mais colunas →";
      if (box.parentNode) {
        box.parentNode.insertBefore(hint, box);
      }
    });
  }

  function executarAjustesMobile() {
    centralizarAbasAtivas();
    const activePane = document.querySelector(".dashboard-page.tab-pane.active") || document;
    ajustarPlotly(activePane);
    atualizarDicasScrollTabelas();
  }

  function init() {
    iniciarGavetaFeedMobile();
    iniciarCartaoToqueMapaSvg();
    setTimeout(executarAjustesMobile, 160);
    setTimeout(executarAjustesMobile, 550);

    document.addEventListener("shown.bs.tab", function (ev) {
      const targetHref = (ev.target && (ev.target.getAttribute("data-bs-target") || ev.target.getAttribute("href"))) || "";
      const paneEl = targetHref.startsWith("#") ? document.querySelector(targetHref) : document.querySelector(".dashboard-page.tab-pane.active");
      setTimeout(function () {
        centralizarAbasAtivas();
        ajustarPlotly(paneEl || document);
        atualizarDicasScrollTabelas();
      }, 90);
    });

    document.addEventListener("click", function (ev) {
      const navLink = ev.target && ev.target.closest("#quarto-dashboard-header .navbar-nav .nav-link, .quarto-dashboard-header .navbar-nav .nav-link");
      if (navLink) {
        setTimeout(function () {
          centralizarAbasAtivas();
          const activePane = document.querySelector(".dashboard-page.tab-pane.active");
          ajustarPlotly(activePane || document);
          atualizarDicasScrollTabelas();
        }, 120);
      }
    });

    let resizeT = null;
    global.addEventListener("resize", function () {
      clearTimeout(resizeT);
      resizeT = setTimeout(executarAjustesMobile, 180);
    });
    global.addEventListener("orientationchange", function () {
      setTimeout(executarAjustesMobile, 250);
    });
  }

  global.JETMobile = {
    ajustarPlotly: ajustarPlotly,
    centralizarAbasAtivas: centralizarAbasAtivas,
    executarAjustesMobile: executarAjustesMobile
  };

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})(window);
