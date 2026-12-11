/* ==============================================================================
   JORNAL ECONÔMICO DO TOCANTINS (JET) — ACELERADOR DE RENDERIZAÇÃO & NAVEGAÇÃO
   1. Lazy Rendering de HTMLWidgets / Plotly (renderiza só a aba visível)
   2. Resize cirúrgico por aba sem disparar window.dispatchEvent(new Event("resize"))
   3. Prefetch inteligente no hover/touch para navegação instantânea entre páginas
   ============================================================================== */
(function (global) {
  "use strict";

  let origStaticRender = null;
  let hookInstalled = false;

  function isElementRenderableNow(el) {
    if (!el) return false;
    const view = document.body ? document.body.getAttribute("data-jet-view") : null;
    if ((view === "landing" || view === "database") && el.closest(".dashboard-page, #quarto-dashboard-content")) {
      return false;
    }
    if (el.closest(".tab-pane:not(.active)")) {
      return false;
    }
    return el.getClientRects().length > 0;
  }

  function installHtmlWidgetsLazyHook() {
    if (hookInstalled) return true;
    const hw = global.HTMLWidgets;
    if (!hw || typeof hw.staticRender !== "function") return false;

    origStaticRender = hw.staticRender.bind(hw);
    hookInstalled = true;

    hw.staticRender = function jetLazyStaticRender(scopeEl) {
      const allWidgets = Array.from(document.querySelectorAll(".html-widget"));
      if (!allWidgets.length) return origStaticRender();

      const deferredEls = [];
      allWidgets.forEach(function (el) {
        if (el.classList.contains("html-widget-static-bound")) return;
        const allowNow = scopeEl
          ? (scopeEl.contains(el) && !el.closest(".tab-pane:not(.active)"))
          : isElementRenderableNow(el);
        if (!allowNow) {
          el.classList.add("html-widget-static-bound");
          el.dataset.jetDeferred = "1";
          deferredEls.push(el);
        } else {
          delete el.dataset.jetDeferred;
          el.dataset.jetHydrated = "1";
        }
      });

      try {
        return origStaticRender();
      } finally {
        deferredEls.forEach(function (el) {
          if (el.dataset.jetDeferred === "1") {
            el.classList.remove("html-widget-static-bound");
          }
        });
      }
    };

    return true;
  }

  function hydratePane(paneEl) {
    const scope = paneEl || document.querySelector(".dashboard-page.tab-pane.active") || document;
    installHtmlWidgetsLazyHook();
    if (!global.HTMLWidgets || typeof global.HTMLWidgets.staticRender !== "function") return 0;

    const pending = Array.from(scope.querySelectorAll(".html-widget:not(.html-widget-static-bound)"));
    if (!pending.length) return 0;

    let renderedCount = 0;
    pending.forEach(function (el) {
      if (!el.closest(".tab-pane:not(.active)") && el.getClientRects().length > 0) {
        renderedCount += 1;
      }
    });
    if (renderedCount === 0) return 0;

    global.HTMLWidgets.staticRender(scope);

    // Registra largura inicial renderizada para evitar resizes redundantes depois
    pending.forEach(function (el) {
      if (el.classList.contains("html-widget-static-bound") && el.clientWidth > 0) {
        el.dataset.jetLastW = String(el.clientWidth);
      }
    });

    return renderedCount;
  }

  function resizeVisiblePlots(scopeEl, force) {
    if (!global.Plotly || !global.Plotly.Plots) return 0;
    const scope = scopeEl || document.querySelector(".dashboard-page.tab-pane.active") || document;
    const plots = scope.querySelectorAll(".plotly.html-widget.html-widget-static-bound");
    let resized = 0;

    plots.forEach(function (el) {
      if (el.closest(".tab-pane:not(.active)")) return;
      const curW = el.clientWidth;
      if (curW <= 0) return;
      const lastW = parseInt(el.dataset.jetLastW || "0", 10);
      if (!force && lastW > 0 && Math.abs(curW - lastW) <= 2) return;

      el.dataset.jetLastW = String(curW);
      try {
        global.Plotly.Plots.resize(el);
        resized += 1;
      } catch (_) {}
    });

    return resized;
  }

  // Prefetch silencioso das páginas internas do portal no hover/touch
  const prefetchedUrls = new Set();
  function prefetchUrl(href) {
    if (!href || href.startsWith("#") || href.startsWith("mailto:") || href.startsWith("javascript:")) return;
    const conn = navigator.connection || navigator.mozConnection || navigator.webkitConnection;
    if (conn && (conn.saveData || (conn.effectiveType && /2g/i.test(conn.effectiveType)))) return;

    try {
      const u = new URL(href, global.location.href);
      if (u.origin !== global.location.origin) return;
      const cleanPath = u.pathname;
      if (cleanPath === global.location.pathname) return;
      if (!/\.(html?)$/i.test(cleanPath) && !cleanPath.endsWith("/")) return;
      const key = u.origin + cleanPath;
      if (prefetchedUrls.has(key)) return;
      prefetchedUrls.add(key);

      const link = document.createElement("link");
      link.rel = "prefetch";
      link.as = "document";
      link.href = key;
      document.head.appendChild(link);
    } catch (_) {}
  }

  function initPrefetch() {
    const onIntent = function (ev) {
      const targetEl = ev.target && typeof ev.target.closest === "function"
        ? ev.target
        : (ev.target && ev.target.parentElement ? ev.target.parentElement : null);
      const a = targetEl ? targetEl.closest("a[href]") : null;
      if (!a) return;
      if (!a.closest(".jet-eco-nav, .jet-right-portal-nav, .jet-pillars-grid, .jet-right-nav-card")) return;
      prefetchUrl(a.getAttribute("href"));
    };
    document.addEventListener("pointerenter", onIntent, true);
    document.addEventListener("touchstart", onIntent, { passive: true, capture: true });
  }

  function markRenderedPlotWidths() {
    document.querySelectorAll(".plotly.html-widget.html-widget-static-bound").forEach(function (el) {
      if (el.clientWidth > 0 && !el.dataset.jetLastW) {
        el.dataset.jetLastW = String(el.clientWidth);
      }
    });
  }

  // Instala imediatamente antes do DOMContentLoaded para interceptar HTMLWidgets.staticRender
  installHtmlWidgetsLazyHook();

  document.addEventListener("DOMContentLoaded", function () {
    installHtmlWidgetsLazyHook();
    initPrefetch();
    requestAnimationFrame(markRenderedPlotWidths);
  });

  // Se a janela mudar de largura real (não altura do endereço mobile), redimensiona gráficos visíveis
  let lastWinW = global.innerWidth;
  let winResizeTimer = null;
  global.addEventListener("resize", function () {
    const w = global.innerWidth;
    if (Math.abs(w - lastWinW) <= 2) return;
    lastWinW = w;
    clearTimeout(winResizeTimer);
    winResizeTimer = setTimeout(function () {
      resizeVisiblePlots(null, true);
    }, 120);
  });

  global.JETPerf = {
    hydratePane: hydratePane,
    resizeVisiblePlots: resizeVisiblePlots,
    prefetchUrl: prefetchUrl
  };
})(window);
