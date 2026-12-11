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

  function quebrarRotulo(txt, maxLen, maxLines) {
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
    return (typeof maxLines === "number" && maxLines > 0 ? lines.slice(0, maxLines) : lines).join("<br>");
  }

  /* 1. Auto-centraliza APENAS a faixa horizontal (nunca usa scrollIntoView vertical) */
  function centralizarBarraHorizontal(nav, act) {
    if (!nav || !act) return;
    try {
      const targetLeft = Math.max(0, act.offsetLeft - Math.max(0, (nav.clientWidth - act.offsetWidth) / 2));
      nav.scrollLeft = targetLeft;
    } catch (_) {}
  }

  function centralizarAbasAtivas() {
    if (!isMobileViewport()) return;
    document.querySelectorAll(".jet-eco-nav").forEach(nav => {
      centralizarBarraHorizontal(nav, nav.querySelector(".active"));
    });
    document.querySelectorAll("#quarto-dashboard-header .navbar-nav, .quarto-dashboard-header .navbar-nav").forEach(nav => {
      centralizarBarraHorizontal(nav, nav.querySelector(".nav-link.active"));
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
      if (el.dataset.mobileAdjusted === "true" && isMob) return;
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
          x2TickFontSize: el.layout.xaxis2 && el.layout.xaxis2.tickfont ? el.layout.xaxis2.tickfont.size : null,
          x2Nticks: el.layout.xaxis2 ? el.layout.xaxis2.nticks : null,
          x2TickAngle: el.layout.xaxis2 && typeof el.layout.xaxis2.tickangle !== "undefined" ? el.layout.xaxis2.tickangle : null,
          xRangeSel: el.layout.xaxis && el.layout.xaxis.rangeselector ? clonarSeguro(el.layout.xaxis.rangeselector) : null,
          yTickFontSize: el.layout.yaxis && el.layout.yaxis.tickfont ? el.layout.yaxis.tickfont.size : null,
          yTickMode: el.layout.yaxis ? el.layout.yaxis.tickmode : null,
          yFixed: el.layout.yaxis && typeof el.layout.yaxis.fixedrange !== "undefined" ? el.layout.yaxis.fixedrange : null,
          yDomain: el.layout.yaxis && el.layout.yaxis.domain ? clonarSeguro(el.layout.yaxis.domain) : null,
          y2Domain: el.layout.yaxis2 && el.layout.yaxis2.domain ? clonarSeguro(el.layout.yaxis2.domain) : null,
          xTitleText: el.layout.xaxis && el.layout.xaxis.title ? clonarSeguro(el.layout.xaxis.title) : null,
          yTitleText: el.layout.yaxis && el.layout.yaxis.title ? clonarSeguro(el.layout.yaxis.title) : null,
          y2TitleText: el.layout.yaxis2 && el.layout.yaxis2.title ? clonarSeguro(el.layout.yaxis2.title) : null,
          legendFontSize: el.layout.legend && el.layout.legend.font ? el.layout.legend.font.size : null,
          legendY: el.layout.legend && typeof el.layout.legend.y !== "undefined" ? el.layout.legend.y : null,
          legendX: el.layout.legend && typeof el.layout.legend.x !== "undefined" ? el.layout.legend.x : null,
          legendXAnchor: el.layout.legend ? el.layout.legend.xanchor : null,
          annotations: clonarSeguro(el.layout.annotations || []),
          shapes: clonarSeguro(el.layout.shapes || []),
          traceTextPositions: el.data.map(t => (typeof t.textposition !== "undefined" ? t.textposition : null)),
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
          if (s.x2TickFontSize !== null) restore["xaxis2.tickfont.size"] = s.x2TickFontSize;
          if (s.x2Nticks !== null) restore["xaxis2.nticks"] = s.x2Nticks;
          if (s.x2TickAngle !== null) restore["xaxis2.tickangle"] = s.x2TickAngle;
          if (s.xRangeSel) restore["xaxis.rangeselector"] = clonarSeguro(s.xRangeSel);
          if (s.yTickFontSize !== null) restore["yaxis.tickfont.size"] = s.yTickFontSize;
          if (s.yFixed !== null) restore["yaxis.fixedrange"] = s.yFixed;
          if (s.yDomain) restore["yaxis.domain"] = clonarSeguro(s.yDomain);
          if (s.y2Domain) restore["yaxis2.domain"] = clonarSeguro(s.y2Domain);
          if (s.xTitleText) restore["xaxis.title"] = clonarSeguro(s.xTitleText);
          if (s.yTitleText) restore["yaxis.title"] = clonarSeguro(s.yTitleText);
          if (s.y2TitleText) restore["yaxis2.title"] = clonarSeguro(s.y2TitleText);
          restore["yaxis.tickmode"] = s.yTickMode || "auto";
          restore["yaxis.tickvals"] = null;
          restore["yaxis.ticktext"] = null;
          if (s.legendFontSize !== null) restore["legend.font.size"] = s.legendFontSize;
          if (s.legendY !== null) restore["legend.y"] = s.legendY;
          if (s.legendX !== null) restore["legend.x"] = s.legendX;
          if (s.legendXAnchor) restore["legend.xanchor"] = s.legendXAnchor;
          if (s.dragmode !== null) restore.dragmode = s.dragmode;
          if (s.annotations && s.annotations.length > 0) restore.annotations = clonarSeguro(s.annotations);
          if (s.shapes && s.shapes.length > 0) restore.shapes = clonarSeguro(s.shapes);
          try {
            s.traceTextPositions.forEach((tp, idx) => {
              if (tp !== null) global.Plotly.restyle(el, { textposition: tp }, [idx]);
            });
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
      const hasRangeSelector = Boolean(snap.xRangeSel && Array.isArray(snap.xRangeSel.buttons));
      const isSubplotVertical = Boolean(snap.y2Domain);

      if (trace0.orientation === "h") {
        const origY = Array.isArray(trace0.y) ? trace0.y : [];
        if (origY.length > 0) {
          update["yaxis.tickmode"] = "array";
          update["yaxis.tickvals"] = origY;
          update["yaxis.ticktext"] = origY.map(lbl => quebrarRotulo(lbl, isNar ? 14 : 18, 3));
        }
        update["yaxis.automargin"] = true;
        update["yaxis.ticklen"] = 6;
        update["yaxis.tickcolor"] = "rgba(0,0,0,0)";
        update["xaxis.automargin"] = true;
        update["xaxis.title.font.size"] = 8.6;
        if (snap.xTitleText && typeof snap.xTitleText.text === "string" && snap.xTitleText.text.length > 28) {
          update["xaxis.title.text"] = quebrarRotulo(snap.xTitleText.text.replace(/<br>/gi, " "), 26, 2);
        }
        update["margin.l"] = 8;
        update["margin.r"] = 18;
        update["margin.t"] = 42;
        update["margin.b"] = 72;
        update["yaxis.tickfont.size"] = isNar ? 9.5 : 10.2;
        update["height"] = Math.max(315, Math.min(445, origY.length * 40 + 110));

        if (snap.annotations && snap.annotations.length > 0) {
          const cleanAnns = clonarSeguro(snap.annotations).map(a => {
            if (a.xref === "paper" && a.y >= 1) {
              a.y = 1.04;
              a.xanchor = "right";
              a.x = 0.98;
              a.xref = "paper";
              a.font = Object.assign({}, a.font || {}, { size: 9 });
            } else if (a.xref === "paper" && a.y <= 0) {
              a.yshift = -26;
              a.font = Object.assign({}, a.font || {}, { size: 8.2 });
              a.text = quebrarRotulo(String(a.text || "").replace(/<\/?i>/g, ""), 44, 0);
            }
            return a;
          });
          update.annotations = cleanAnns;
        }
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
      } else if (isSubplotVertical) {
        /* Subplot vertical de 2 gráficos (ex.: Divisão 01 vs Divisões 02/03) */
        update["height"] = 470;
        update["margin.l"] = 52;
        update["margin.r"] = 12;
        update["margin.t"] = 58;
        update["margin.b"] = 66;
        update["yaxis.domain"] = [0.58, 1.0];
        update["yaxis2.domain"] = [0.0, 0.40];
        update["yaxis.title"] = { text: "Div. 01", font: { size: 9.5, color: "#0f2537" }, standoff: 4 };
        update["yaxis2.title"] = { text: "Div. 02/03", font: { size: 9.5, color: "#9a6c11" }, standoff: 4 };
        update["xaxis.tickfont.size"] = 8.4;
        update["xaxis.nticks"] = 5;
        update["xaxis.tickangle"] = -25;
        update["xaxis2.tickfont.size"] = 8.4;
        update["xaxis2.nticks"] = 5;
        update["xaxis2.tickangle"] = -25;
        update["legend.font.size"] = 9.2;
        update["legend.x"] = 0.5;
        update["legend.xanchor"] = "center";
        update["legend.y"] = 1.04;

        /* Oculta rótulos numéricos sobre barras agrupadas densas no celular (mantém tooltip ao tocar) */
        el.data.forEach((tr, idx) => {
          if (tr.type === "bar" && Array.isArray(tr.x) && tr.x.length >= 6 && idx >= 1) {
            try { global.Plotly.restyle(el, { textposition: "none" }, [idx]); } catch (_) {}
          }
        });

        if (snap.annotations && snap.annotations.length > 0) {
          update.annotations = clonarSeguro(snap.annotations).filter(a => a.xref === "paper").map(a => {
            a.yshift = -38;
            a.font = Object.assign({}, a.font || {}, { size: 8.2 });
            a.text = quebrarRotulo(String(a.text || "").replace(/<\/?i>/g, ""), 46);
            return a;
          });
        }
      } else {
        update["margin.l"] = isNar ? 42 : 48;
        update["margin.r"] = 12;
        update["margin.t"] = hasRangeSelector ? 78 : 48;
        update["margin.b"] = 74;
        update["height"] = hasRangeSelector ? 350 : 330;
        update["xaxis.tickfont.size"] = isNar ? 8.6 : 9.4;
        update["xaxis.nticks"] = isNar ? 5 : 6;
        update["xaxis.tickangle"] = -25;
        update["yaxis.tickfont.size"] = 9.5;
        update["yaxis.automargin"] = true;
        update["yaxis.title.font.size"] = 9.5;
        update["yaxis.title.standoff"] = 4;
        update["legend.font.size"] = isNar ? 9.2 : 10;
        update["legend.x"] = 0.5;
        update["legend.xanchor"] = "center";
        update["legend.y"] = hasRangeSelector ? 1.24 : 1.13;

        if (hasRangeSelector) {
          update["xaxis.rangeselector.x"] = 0.5;
          update["xaxis.rangeselector.xanchor"] = "center";
          update["xaxis.rangeselector.y"] = 1.03;
          update["xaxis.rangeselector.activecolor"] = "#c8942b";
          update["xaxis.rangeselector.font.size"] = 9.5;
        }

        /* Oculta rótulos verticais densos em barras agrupadas (ex.: Admissões/Desligamentos 12m) */
        const barCount = el.data.filter(t => t.type === "bar").length;
        const maxPts = el.data.reduce((mx, t) => Math.max(mx, Array.isArray(t.x) ? t.x.length : 0), 0);
        if (barCount >= 2 && maxPts >= 6) {
          el.data.forEach((tr, idx) => {
            if (tr.type === "bar") {
              try { global.Plotly.restyle(el, { textposition: "none" }, [idx]); } catch (_) {}
            }
          });
        }

        if (snap.annotations && snap.annotations.length > 0) {
          const paperFooter = clonarSeguro(snap.annotations)
            .filter(a => a.xref === "paper" && a.y <= 0)
            .map(a => {
              a.yshift = -32;
              a.font = Object.assign({}, a.font || {}, { size: 8.2 });
              a.text = quebrarRotulo(String(a.text || "").replace(/<\/?i>/g, ""), 44, 0);
              return a;
            });

          /* Em séries com muitos pontos anotados (> 4 anotações), preserva só rodapé e último SA no topo */
          if (snap.annotations.length > 4) {
            const lastSa = snap.annotations.find(a => a.xref !== "paper" && String(a.text || "").indexOf("SA:") !== -1);
            const extras = [];
            if (lastSa) {
              const saCopy = clonarSeguro(lastSa);
              saCopy.xanchor = "right";
              saCopy.yshift = 14;
              saCopy.font = Object.assign({}, saCopy.font || {}, { size: 9 });
              extras.push(saCopy);
            }
            update.annotations = paperFooter.concat(extras);
          } else {
            update.annotations = paperFooter.concat(
              clonarSeguro(snap.annotations).filter(a => !(a.xref === "paper" && a.y <= 0))
            );
          }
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

    let mobTabFrame = null;
    function agendarAjusteAbaMobile(paneEl) {
      if (!isMobileViewport()) return;
      if (mobTabFrame) cancelAnimationFrame(mobTabFrame);
      mobTabFrame = requestAnimationFrame(function () {
        mobTabFrame = null;
        centralizarAbasAtivas();
        ajustarPlotly(paneEl || document);
        atualizarDicasScrollTabelas();
      });
    }

    document.addEventListener("shown.bs.tab", function (ev) {
      const targetHref = (ev.target && (ev.target.getAttribute("data-bs-target") || ev.target.getAttribute("href"))) || "";
      const paneEl = targetHref.startsWith("#") ? document.querySelector(targetHref) : document.querySelector(".dashboard-page.tab-pane.active");
      agendarAjusteAbaMobile(paneEl);
    });

    document.addEventListener("click", function (ev) {
      const navLink = ev.target && ev.target.closest("#quarto-dashboard-header .navbar-nav .nav-link, .quarto-dashboard-header .navbar-nav .nav-link");
      if (navLink) {
        const targetHref = navLink.getAttribute("data-bs-target") || navLink.getAttribute("href") || "";
        const paneEl = targetHref.startsWith("#") ? document.querySelector(targetHref) : document.querySelector(".dashboard-page.tab-pane.active");
        agendarAjusteAbaMobile(paneEl);
      }
    });

    let lastViewportW = global.innerWidth;
    let resizeT = null;
    global.addEventListener("resize", function () {
      const curW = global.innerWidth;
      /* Ignora resize exclusivo de altura (barra de endereço recolhendo ao rolar no celular) */
      if (Math.abs(curW - lastViewportW) <= 2) return;
      lastViewportW = curW;
      clearTimeout(resizeT);
      resizeT = setTimeout(executarAjustesMobile, 180);
    });
    global.addEventListener("orientationchange", function () {
      setTimeout(function () {
        lastViewportW = global.innerWidth;
        executarAjustesMobile();
      }, 260);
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
