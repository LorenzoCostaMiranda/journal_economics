/* ==============================================================================
   JORNAL ECONÔMICO DO TOCANTINS (JET) — RENDERIZADOR UNIVERSAL DE FEEDS (JS)
   Compartilhado entre o Site Público (news.html) e o JET Feed Studio
   Suporta os 11 Layouts (01–10 Revista + 11 Padrão Jornal) e Blocos Livres 12-Col
   ============================================================================== */

(function (global) {
  "use strict";

  const THEMES = [
    "Lavouras",
    "Pecuária",
    "Silvicultura e Extração Vegetal",
    "Comércio Exterior",
    "Mercado de Trabalho",
    "Dinâmica Empresarial",
    "Clima e Queimadas",
    "Indicadores Próprios (IPAR / ICEX)",
    "Macroeconomia Tocantins"
  ];

  const AUTHORS_PRESETS = [
    { nome: "Lorenzo Costa", cargo: "Economista / Analista de Dados JET" },
    { nome: "Tarcisio Iago", cargo: "Economista JET" },
    { nome: "Gustavo Guimarães", cargo: "Graduado em Direito / Análise Institucional JET" },
    { nome: "Lorenzo Costa & Tarcisio Iago", cargo: "Economistas JET" },
    { nome: "Equipe Econômica JET", cargo: "Jornal Econômico do Tocantins" }
  ];

  let uidCounter = 1;
  function nextBlockId() {
    uidCounter += 1;
    return "blk_" + Date.now().toString(36) + "_" + uidCounter;
  }

  function escHtml(str) {
    if (str === null || str === undefined) return "";
    return String(str)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  function sanitizeRichHtml(html) {
    if (!html) return "";
    const tmp = document.createElement("div");
    tmp.innerHTML = String(html);
    const allowedTags = new Set(["P", "BR", "STRONG", "B", "EM", "I", "U", "S", "UL", "OL", "LI", "A", "SPAN", "H4", "DIV"]);
    function cleanNode(node) {
      const children = Array.from(node.childNodes);
      for (const ch of children) {
        if (ch.nodeType === Node.TEXT_NODE) continue;
        if (ch.nodeType !== Node.ELEMENT_NODE) {
          node.removeChild(ch);
          continue;
        }
        if (!allowedTags.has(ch.tagName)) {
          const frag = document.createDocumentFragment();
          cleanNode(ch);
          while (ch.firstChild) frag.appendChild(ch.firstChild);
          node.replaceChild(frag, ch);
          continue;
        }
        const attrs = Array.from(ch.attributes);
        for (const a of attrs) {
          const name = a.name.toLowerCase();
          if (ch.tagName === "A" && (name === "href" || name === "target" || name === "rel")) {
            if (name === "href" && !/^(https?:|mailto:|#|\/|agro\.html|index\.html|news\.html|boletins\.html)/i.test(a.value.trim())) {
              ch.removeAttribute(a.name);
            }
          } else if (name === "style") {
            const safeParts = [];
            if (ch.style.color) safeParts.push("color:" + ch.style.color);
            if (ch.style.textAlign) safeParts.push("text-align:" + ch.style.textAlign);
            if (ch.style.fontWeight) safeParts.push("font-weight:" + ch.style.fontWeight);
            if (ch.style.fontSize) safeParts.push("font-size:" + ch.style.fontSize);
            if (safeParts.length) ch.setAttribute("style", safeParts.join(";"));
            else ch.removeAttribute("style");
          } else {
            ch.removeAttribute(a.name);
          }
        }
        if (ch.tagName === "A") {
          ch.setAttribute("rel", "noopener noreferrer");
        }
        cleanNode(ch);
      }
    }
    cleanNode(tmp);
    return tmp.innerHTML;
  }

  function resolveImgUrl(src, prefix) {
    const s = String(src || "").trim();
    if (!s) return "";
    if (/^(https?:|data:|blob:)/i.test(s)) return s;
    const clean = s.replace(/\\/g, "/").replace(/^\.\//, "");
    if (prefix === "../") {
      if (clean.startsWith("feed/")) return "../" + clean;
      return "../../" + clean;
    }
    if (prefix) return prefix + clean;
    return clean;
  }

  function makeBlock(tipo, colSpan, dados, extra) {
    return Object.assign({
      id: nextBlockId(),
      tipo: tipo,
      colSpan: colSpan || 12,
      minHeight: (extra && extra.minHeight) || null,
      slot: (extra && extra.slot) || null,
      dados: dados || {}
    }, extra || {});
  }

  const LAYOUTS = {
    "01": {
      id: "01",
      nome: "Newsletter Clássica & Caixa Dourada",
      descricao: "Foto principal com título sobreposto à esquerda, texto introdutório à direita e 3 colunas na base com foto central e caixa dourada.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="72" height="5" fill="#e0a629"/><rect x="4" y="12" width="42" height="18" fill="#0f2537"/><rect x="49" y="12" width="27" height="18" fill="#cbd5e1"/><rect x="4" y="34" width="22" height="18" fill="#e2e8f0"/><rect x="29" y="34" width="22" height="18" fill="#64748b"/><rect x="54" y="34" width="22" height="18" fill="#f3be4c"/></svg>'
    },
    "02": {
      id: "02",
      nome: "Manchete Empilhada & Destaques",
      descricao: "Faixa dourada no topo, foto grande à esquerda, intertítulo/texto à direita e 3 colunas abaixo com caixa de destaques.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="72" height="5" fill="#9a6c11"/><rect x="4" y="12" width="38" height="19" fill="#64748b"/><rect x="45" y="12" width="31" height="19" fill="#e2e8f0"/><rect x="4" y="34" width="22" height="18" fill="#cbd5e1"/><rect x="29" y="34" width="22" height="18" fill="#cbd5e1"/><rect x="54" y="34" width="22" height="18" fill="#0f2537"/></svg>'
    },
    "03": {
      id: "03",
      nome: "Banner Panorâmico & Coluna Azul-Marinho",
      descricao: "Banner largo de capa com KPI em destaque, seguido por texto à esquerda e painel Azul-Marinho à direita.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="52" height="18" fill="#0f2537"/><rect x="59" y="4" width="17" height="18" fill="#f3be4c"/><rect x="4" y="25" width="35" height="27" fill="#e2e8f0"/><rect x="42" y="25" width="34" height="27" fill="#0f2537"/></svg>'
    },
    "04": {
      id: "04",
      nome: "Capa de Revista & Painel de Indicadores",
      descricao: "Cabeçalho centralizado com filete duplo e corpo em 3 blocos: texto/citação à esquerda, foto ao centro e caixa/KPI à direita.",
      svg: '<svg viewBox="0 0 80 56"><rect x="16" y="4" width="48" height="6" fill="#0f2537"/><rect x="4" y="14" width="23" height="38" fill="#e2e8f0"/><rect x="30" y="14" width="20" height="38" fill="#64748b"/><rect x="53" y="14" width="23" height="38" fill="#0f2537"/></svg>'
    },
    "05": {
      id: "05",
      nome: "Mosaico Cruzado em Z",
      descricao: "Texto à esquerda e foto com legenda sobreposta à direita no topo; foto secundária à esquerda e análise à direita na base.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="34" height="22" fill="#e2e8f0"/><rect x="41" y="4" width="35" height="22" fill="#0f2537"/><rect x="4" y="30" width="35" height="22" fill="#64748b"/><rect x="41" y="30" width="35" height="22" fill="#cbd5e1"/></svg>'
    },
    "06": {
      id: "06",
      nome: "Dossiê com Sidebar Azul-Petróleo",
      descricao: "Coluna lateral de destaque à esquerda combinada com foto ampla e prosa analítica à direita.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="24" height="48" fill="#0f2537"/><rect x="32" y="4" width="44" height="20" fill="#64748b"/><rect x="32" y="28" width="44" height="24" fill="#e2e8f0"/></svg>'
    },
    "07": {
      id: "07",
      nome: "Faixa Fotográfica & Capitular",
      descricao: "Faixa superior com duas fotos e KPI dourado, abrindo para texto editorial com capitular destacada.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="26" height="19" fill="#64748b"/><rect x="33" y="4" width="24" height="19" fill="#94a3b8"/><rect x="60" y="4" width="16" height="19" fill="#f3be4c"/><rect x="4" y="27" width="34" height="25" fill="#e2e8f0"/><rect x="41" y="27" width="35" height="25" fill="#cbd5e1"/></svg>'
    },
    "08": {
      id: "08",
      nome: "Ilha Fotográfica Central",
      descricao: "Coluna central ocupada por foto alta e caixa dourada, cercada por texto analítico nas laterais.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="22" height="48" fill="#e2e8f0"/><rect x="29" y="4" width="22" height="28" fill="#64748b"/><rect x="29" y="34" width="22" height="18" fill="#f3be4c"/><rect x="54" y="4" width="22" height="48" fill="#cbd5e1"/></svg>'
    },
    "09": {
      id: "09",
      nome: "Coluna Fotográfica Vertical & Dupla Caixa",
      descricao: "Análise e caixas comparativas (Azul-Marinho + Dourada) à esquerda com fotografia vertical à direita.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="44" height="24" fill="#e2e8f0"/><rect x="4" y="32" width="20" height="20" fill="#0f2537"/><rect x="28" y="32" width="20" height="20" fill="#f3be4c"/><rect x="52" y="4" width="24" height="48" fill="#64748b"/></svg>'
    },
    "10": {
      id: "10",
      nome: "Caderno Executivo Modular (2×2)",
      descricao: "Bloco analítico e KPI à esquerda ao lado de mosaico 2×2 combinando fotos, texto e caixa à direita.",
      svg: '<svg viewBox="0 0 80 56"><rect x="4" y="4" width="24" height="48" fill="#0f2537"/><rect x="31" y="4" width="21" height="22" fill="#64748b"/><rect x="55" y="4" width="21" height="22" fill="#e2e8f0"/><rect x="31" y="30" width="21" height="22" fill="#cbd5e1"/><rect x="55" y="30" width="21" height="22" fill="#f3be4c"/></svg>'
    },
    "11": {
      id: "11",
      nome: "Padrão Jornal (Horizontal Clássico)",
      descricao: "Estilo portal de notícias tradicional: foto ampla com crédito abaixo, mini parágrafos horizontais, intertítulos em negrito e tags.",
      svg: '<svg viewBox="0 0 80 56"><rect x="10" y="4" width="60" height="20" rx="2" fill="#64748b"/><rect x="10" y="28" width="60" height="5" fill="#cbd5e1"/><rect x="10" y="35" width="46" height="4" fill="#0f2537"/><rect x="10" y="42" width="60" height="5" fill="#e2e8f0"/><rect x="10" y="50" width="16" height="3" rx="1.5" fill="#c8942b"/><rect x="28" y="50" width="16" height="3" rx="1.5" fill="#c8942b"/></svg>'
    }
  };

  function getPresetBlueprint(layoutId) {
    switch (layoutId) {
      case "02":
        return [
          { tipo: "imagem", colSpan: 7, minHeight: 280, overlay: false },
          { tipo: "texto", colSpan: 5 },
          { tipo: "texto", colSpan: 4 },
          { tipo: "intertitulo", colSpan: 4 },
          { tipo: "caixa", colSpan: 4, estilo: "azul" }
        ];
      case "03":
        return [
          { tipo: "imagem", colSpan: 8, minHeight: 290, overlay: true },
          { tipo: "kpi", colSpan: 4, tema: "dourado" },
          { tipo: "texto", colSpan: 6 },
          { tipo: "caixa", colSpan: 6, estilo: "azul" },
          { tipo: "imagem", colSpan: 12, minHeight: 220, overlay: false }
        ];
      case "04":
        return [
          { tipo: "texto", colSpan: 4 },
          { tipo: "imagem", colSpan: 4, minHeight: 260, overlay: false },
          { tipo: "kpi", colSpan: 4, tema: "azul" },
          { tipo: "citacao", colSpan: 6 },
          { tipo: "caixa", colSpan: 6, estilo: "dourado" }
        ];
      case "05":
        return [
          { tipo: "texto", colSpan: 6 },
          { tipo: "imagem", colSpan: 6, minHeight: 260, overlay: true },
          { tipo: "imagem", colSpan: 5, minHeight: 250, overlay: false },
          { tipo: "texto", colSpan: 7 }
        ];
      case "06":
        return [
          { tipo: "caixa", colSpan: 4, estilo: "azul" },
          { tipo: "imagem", colSpan: 8, minHeight: 260, overlay: false },
          { tipo: "kpi", colSpan: 4, tema: "dourado" },
          { tipo: "texto", colSpan: 8 }
        ];
      case "07":
        return [
          { tipo: "imagem", colSpan: 5, minHeight: 210, overlay: false },
          { tipo: "imagem", colSpan: 4, minHeight: 210, overlay: false },
          { tipo: "kpi", colSpan: 3, tema: "dourado" },
          { tipo: "texto", colSpan: 6, lead: true },
          { tipo: "texto", colSpan: 6 }
        ];
      case "08":
        return [
          { tipo: "texto", colSpan: 4 },
          { tipo: "imagem", colSpan: 4, minHeight: 280, overlay: false },
          { tipo: "texto", colSpan: 4 },
          { tipo: "caixa", colSpan: 12, estilo: "dourado" }
        ];
      case "09":
        return [
          { tipo: "texto", colSpan: 7 },
          { tipo: "imagem", colSpan: 5, minHeight: 340, overlay: false },
          { tipo: "caixa", colSpan: 6, estilo: "azul" },
          { tipo: "caixa", colSpan: 6, estilo: "dourado" }
        ];
      case "10":
        return [
          { tipo: "kpi", colSpan: 4, tema: "azul" },
          { tipo: "imagem", colSpan: 4, minHeight: 220, overlay: false },
          { tipo: "texto", colSpan: 4 },
          { tipo: "citacao", colSpan: 4 },
          { tipo: "imagem", colSpan: 4, minHeight: 220, overlay: false },
          { tipo: "caixa", colSpan: 4, estilo: "dourado" }
        ];
      case "11":
        return [
          { tipo: "imagem", colSpan: 12, minHeight: 370, overlay: false },
          { tipo: "texto", colSpan: 12 },
          { tipo: "intertitulo", colSpan: 12 },
          { tipo: "texto", colSpan: 12 },
          { tipo: "citacao", colSpan: 12 }
        ];
      case "01":
      default:
        return [
          { tipo: "imagem", colSpan: 7, minHeight: 290, overlay: true },
          { tipo: "texto", colSpan: 5 },
          { tipo: "texto", colSpan: 4 },
          { tipo: "imagem", colSpan: 4, minHeight: 210, overlay: false },
          { tipo: "caixa", colSpan: 4, estilo: "dourado" }
        ];
    }
  }

  function createEmptyBlockData(spec) {
    switch (spec.tipo) {
      case "texto":
        return makeBlock("texto", spec.colSpan, { html: "" }, { isLead: !!spec.lead });
      case "intertitulo":
        return makeBlock("intertitulo", spec.colSpan, { titulo: "", subtitulo: "" });
      case "imagem":
        return makeBlock("imagem", spec.colSpan, { src: "", overlayTitulo: spec.overlay ? "" : "", usarOverlay: !!spec.overlay, legenda: "", fonte: "" }, { minHeight: spec.minHeight || 240 });
      case "caixa":
        return makeBlock("caixa", spec.colSpan, { titulo: "", html: "", estilo: spec.estilo || "dourado" });
      case "citacao":
        return makeBlock("citacao", spec.colSpan, { texto: "", autor: "" });
      case "kpi":
        return makeBlock("kpi", spec.colSpan, { valor: "", rotulo: "", detalhe: "", tema: spec.tema || "azul" });
      case "grafico":
        return makeBlock("grafico", spec.colSpan, {
          tipoGrafico: "bar",
          titulo: "",
          unidade: "",
          fonte: "",
          labels: ["2023", "2024", "2025"],
          series: [{ nome: "Série 1", cor: "#0f2537", valores: [100, 115, 130] }]
        }, { minHeight: spec.minHeight || 270 });
      case "tabela":
        return makeBlock("tabela", spec.colSpan, {
          titulo: "",
          colunas: ["Indicador", "Período Ant.", "Atual", "Var. %"],
          linhas: [["Item 1", "", "", ""], ["Item 2", "", "", ""]],
          fonte: ""
        });
      case "cta":
        return makeBlock("cta", spec.colSpan, { texto: "", url: "agro.html" });
      case "divisor":
        return makeBlock("divisor", spec.colSpan, {});
      default:
        return makeBlock("texto", spec.colSpan, { html: "" });
    }
  }

  function buildBlankPost(layoutId) {
    const lid = LAYOUTS[layoutId] ? layoutId : "01";
    const bp = getPresetBlueprint(lid);
    return {
      id: "post_" + Date.now().toString(36),
      status: "draft",
      tema: "",
      data_iso: new Date().toISOString().slice(0, 10),
      data_extenso: formatDatePt(new Date().toISOString().slice(0, 10)),
      autor: "",
      cargo_autor: "Economista JET",
      titulo: "",
      subtitulo: "",
      capa_url: "",
      tags: [],
      layout_base: lid,
      layout_customizado: false,
      blocos: bp.map(createEmptyBlockData)
    };
  }

  // Remapeia blocos existentes ao trocar de Layout preservando todo o conteúdo já escrito
  function applyLayoutPresetToPost(post, newLayoutId) {
    const lid = LAYOUTS[newLayoutId] ? newLayoutId : "01";
    const oldBlocks = Array.isArray(post.blocos) ? post.blocos.map(b => JSON.parse(JSON.stringify(b))) : [];
    const bp = getPresetBlueprint(lid);
    const pool = {};
    oldBlocks.forEach(b => {
      if (!pool[b.tipo]) pool[b.tipo] = [];
      pool[b.tipo].push(b);
    });

    const newBlocks = bp.map(spec => {
      const matchList = pool[spec.tipo];
      if (matchList && matchList.length > 0) {
        const reused = matchList.shift();
        reused.colSpan = spec.colSpan;
        if (spec.minHeight) reused.minHeight = spec.minHeight;
        if (spec.tipo === "imagem" && reused.dados) reused.dados.usarOverlay = !!spec.overlay;
        if (spec.tipo === "caixa" && reused.dados && spec.estilo) reused.dados.estilo = spec.estilo;
        if (spec.tipo === "kpi" && reused.dados && spec.tema) reused.dados.tema = spec.tema;
        if (spec.tipo === "texto") reused.isLead = !!spec.lead;
        return reused;
      }
      return createEmptyBlockData(spec);
    });

    // Blocos extras criados pelo redator (ex: gráficos, tabelas, fotos adicionais) permanecem preservados na sequência
    Object.keys(pool).forEach(k => {
      pool[k].forEach(extraBlk => newBlocks.push(extraBlk));
    });

    post.layout_base = lid;
    post.blocos = newBlocks;
    return post;
  }

  const MESES_PT = [
    "Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
    "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro"
  ];

  function formatDatePt(isoStr) {
    if (!isoStr || !/^\d{4}-\d{2}-\d{2}$/.test(isoStr)) return "";
    const parts = isoStr.split("-");
    const y = parts[0];
    const m = parseInt(parts[1], 10);
    const d = parseInt(parts[2], 10);
    return `${String(d).padStart(2, "0")} de ${MESES_PT[m - 1] || ""} de ${y}`;
  }

  const chartInstances = new Map();

  // Plugin leve do Chart.js para exibir sempre rótulos numéricos sobre barras/pontos
  const jetValueLabelsPlugin = {
    id: "jetValueLabels",
    afterDatasetsDraw(chart) {
      const ctx = chart.ctx;
      const chartType = chart.config.type;
      ctx.save();
      ctx.font = "700 10.5px 'Plus Jakarta Sans', sans-serif";
      ctx.textAlign = "center";
      ctx.textBaseline = "bottom";

      chart.data.datasets.forEach((dataset, dsIdx) => {
        const meta = chart.getDatasetMeta(dsIdx);
        if (!meta || meta.hidden) return;
        meta.data.forEach((el, idx) => {
          const val = dataset.data[idx];
          if (val === null || val === undefined || isNaN(val)) return;
          const labelTxt = Number(val).toLocaleString("pt-BR", { maximumFractionDigits: 2 });
          const pos = el.tooltipPosition();
          if (chartType === "doughnut" || chartType === "pie") {
            ctx.fillStyle = "#ffffff";
            ctx.textBaseline = "middle";
            ctx.fillText(labelTxt, pos.x, pos.y);
          } else if (chart.options.indexAxis === "y") {
            ctx.fillStyle = "#0f2537";
            ctx.textAlign = "left";
            ctx.textBaseline = "middle";
            ctx.fillText(labelTxt, pos.x + 6, pos.y);
          } else {
            ctx.fillStyle = dsIdx === 0 ? "#0f2537" : "#9a6c11";
            ctx.textBaseline = "bottom";
            ctx.fillText(labelTxt, pos.x, pos.y - 4);
          }
        });
      });
      ctx.restore();
    }
  };

  function mountBlockChart(canvasEl, blk) {
    if (!global.Chart || !canvasEl) return;
    const prev = chartInstances.get(canvasEl);
    if (prev) {
      try { prev.destroy(); } catch (_) {}
      chartInstances.delete(canvasEl);
    }
    const d = blk.dados || {};
    const tipo = d.tipoGrafico || "bar";
    const isHorizontal = tipo === "horizontalBar";
    const realType = isHorizontal ? "bar" : tipo;
    const palette = ["#0f2537", "#c8942b", "#0b3948", "#16a34a", "#64748b"];
    const datasets = (d.series || []).map((s, idx) => {
      const cor = s.cor || palette[idx % palette.length];
      return {
        label: s.nome || ("Série " + (idx + 1)),
        data: (s.valores || []).map(v => Number(v) || 0),
        backgroundColor: realType === "doughnut" ? palette : (realType === "line" ? "rgba(15,37,55,0.12)" : cor),
        borderColor: cor,
        borderWidth: realType === "line" ? 2.5 : 1,
        tension: 0.25,
        fill: false,
        borderRadius: realType === "bar" ? 4 : 0
      };
    });

    const instance = new global.Chart(canvasEl.getContext("2d"), {
      type: realType,
      data: {
        labels: d.labels || [],
        datasets: datasets
      },
      options: {
        responsive: true,
        maintainAspectRatio: false,
        indexAxis: isHorizontal ? "y" : "x",
        layout: { padding: { top: 20, right: isHorizontal ? 38 : 14, left: 6, bottom: 4 } },
        plugins: {
          legend: {
            display: datasets.length > 1 || realType === "doughnut",
            position: "bottom",
            labels: { boxWidth: 11, font: { size: 11, family: "Plus Jakarta Sans" } }
          },
          tooltip: { enabled: true }
        },
        scales: realType === "doughnut" ? {} : {
          x: {
            grid: { display: isHorizontal, color: "#f1f5f9" },
            ticks: { font: { size: 10.5 } }
          },
          y: {
            grid: { display: !isHorizontal, color: "#f1f5f9" },
            ticks: { font: { size: 10.5 } },
            grace: "15%"
          }
        }
      },
      plugins: [jetValueLabelsPlugin]
    });
    chartInstances.set(canvasEl, instance);
  }

  function renderBlockInnerHtml(blk, opts) {
    const imgPrefix = (opts && opts.imgPrefix) || "";
    const editable = !!(opts && opts.editable);
    const d = blk.dados || {};

    switch (blk.tipo) {
      case "texto": {
        const html = sanitizeRichHtml(d.html || "");
        const leadCls = blk.isLead ? " jet-is-lead" : "";
        if (editable) {
          return `<div class="jet-blk-texto${leadCls} jet-ed-rich" contenteditable="true" data-field="html" data-placeholder="Digite os parágrafos da análise econômica aqui (selecione o texto para formatar)...">${html}</div>`;
        }
        return `<div class="jet-blk-texto${leadCls}">${html || "<p></p>"}</div>`;
      }

      case "intertitulo": {
        if (editable) {
          return `
            <div class="jet-blk-intertitulo">
              <h3 contenteditable="true" class="jet-ed-inline" data-field="titulo" data-placeholder="Digite o intertítulo da seção...">${escHtml(d.titulo || "")}</h3>
              ${d.subtitulo !== undefined ? `<p contenteditable="true" class="jet-ed-inline" data-field="subtitulo" data-placeholder="Subtítulo opcional da seção...">${escHtml(d.subtitulo || "")}</p>` : ""}
            </div>`;
        }
        return `
          <div class="jet-blk-intertitulo">
            <h3>${escHtml(d.titulo || "")}</h3>
            ${d.subtitulo ? `<p>${escHtml(d.subtitulo)}</p>` : ""}
          </div>`;
      }

      case "imagem": {
        const src = resolveImgUrl(d.src || "", imgPrefix);
        const hStyle = blk.minHeight ? `height:${parseInt(blk.minHeight, 10)}px;` : "min-height:220px;";
        const focusPos = d.focusPos || "50% 50%";
        const hasOverlay = !!(d.usarOverlay && (d.overlayTitulo || editable));
        const innerImg = src
          ? `<img src="${escHtml(src)}" alt="${escHtml(d.legenda || "Imagem da matéria")}" loading="lazy" decoding="async" style="object-position:${escHtml(focusPos)};" />`
          : `<div class="jet-blk-imagem-empty"><span>Nenhuma imagem selecionada</span><small>${editable ? "Use o botão 'Enviar Imagem do PC' no painel do bloco ou clique para escolher" : ""}</small></div>`;
        const overlayHtml = hasOverlay
          ? `<div class="jet-blk-imagem-overlay">${editable
              ? `<h4 contenteditable="true" class="jet-ed-inline" style="pointer-events:auto;width:100%;" data-field="overlayTitulo" data-placeholder="Título sobreposto na imagem...">${escHtml(d.overlayTitulo || "")}</h4>`
              : `<h4>${escHtml(d.overlayTitulo || "")}</h4>`
            }</div>`
          : "";
        const capHtml = editable
          ? `<div class="jet-blk-imagem-caption"><span contenteditable="true" class="jet-ed-inline" data-field="legenda" data-placeholder="Legenda da imagem...">${escHtml(d.legenda || "")}</span> · <span contenteditable="true" class="jet-ed-inline jet-blk-imagem-fonte" data-field="fonte" data-placeholder="Foto: Crédito / Fonte">${escHtml(d.fonte || "")}</span></div>`
          : ((d.legenda || d.fonte)
              ? `<div class="jet-blk-imagem-caption">${escHtml(d.legenda || "")}${d.legenda && d.fonte ? " — " : ""}${d.fonte ? `<span class="jet-blk-imagem-fonte">${escHtml(d.fonte)}</span>` : ""}</div>`
              : "");
        return `
          <div class="jet-blk-imagem">
            <div class="jet-blk-imagem-frame" style="${hStyle}">${innerImg}${overlayHtml}</div>
            ${capHtml}
          </div>`;
      }

      case "caixa": {
        const est = d.estilo || "dourado";
        const bodyHtml = sanitizeRichHtml(d.html || "");
        if (editable) {
          return `
            <div class="jet-blk-caixa estilo-${escHtml(est)}">
              <h4 contenteditable="true" class="jet-ed-inline" data-field="titulo" data-placeholder="Título da caixa destacada...">${escHtml(d.titulo || "")}</h4>
              <div class="jet-blk-caixa-body jet-ed-rich" contenteditable="true" data-field="html" data-placeholder="Escreva pontos-chave ou informações de destaque...">${bodyHtml}</div>
            </div>`;
        }
        return `
          <div class="jet-blk-caixa estilo-${escHtml(est)}">
            ${d.titulo ? `<h4>${escHtml(d.titulo)}</h4>` : ""}
            <div class="jet-blk-caixa-body">${bodyHtml}</div>
          </div>`;
      }

      case "citacao": {
        if (editable) {
          return `
            <div class="jet-blk-citacao">
              <blockquote contenteditable="true" class="jet-ed-inline" data-field="texto" data-placeholder="Digite uma citação ou frase de destaque...">${escHtml(d.texto || "")}</blockquote>
              <cite contenteditable="true" class="jet-ed-inline" data-field="autor" data-placeholder="Fonte ou autor da citação (opcional)...">${escHtml(d.autor || "")}</cite>
            </div>`;
        }
        return `
          <div class="jet-blk-citacao">
            <blockquote>${escHtml(d.texto || "")}</blockquote>
            ${d.autor ? `<cite>${escHtml(d.autor)}</cite>` : ""}
          </div>`;
      }

      case "kpi": {
        const tm = d.tema || "azul";
        if (editable) {
          return `
            <div class="jet-blk-kpi tema-${escHtml(tm)}">
              <div class="jet-blk-kpi-val jet-ed-inline" contenteditable="true" data-field="valor" data-placeholder="0,0 Mi">${escHtml(d.valor || "")}</div>
              <div class="jet-blk-kpi-lbl jet-ed-inline" contenteditable="true" data-field="rotulo" data-placeholder="Rótulo do indicador">${escHtml(d.rotulo || "")}</div>
              <div class="jet-blk-kpi-delta jet-ed-inline" contenteditable="true" data-field="detalhe" data-placeholder="Variação ou contexto (opcional)">${escHtml(d.detalhe || "")}</div>
            </div>`;
        }
        return `
          <div class="jet-blk-kpi tema-${escHtml(tm)}">
            <div class="jet-blk-kpi-val">${escHtml(d.valor || "")}</div>
            <div class="jet-blk-kpi-lbl">${escHtml(d.rotulo || "")}</div>
            ${d.detalhe ? `<div class="jet-blk-kpi-delta">${escHtml(d.detalhe)}</div>` : ""}
          </div>`;
      }

      case "grafico": {
        const hBox = blk.minHeight ? `${Math.max(190, parseInt(blk.minHeight, 10) - 65)}px` : "230px";
        return `
          <div class="jet-blk-grafico">
            <div class="jet-blk-grafico-head">
              <h4>${escHtml(d.titulo || "Gráfico Analítico")}</h4>
              ${d.unidade ? `<span class="jet-blk-grafico-unit">${escHtml(d.unidade)}</span>` : ""}
            </div>
            <div class="jet-blk-grafico-canvas-box" style="height:${hBox};">
              <canvas data-chart-block="${escHtml(blk.id)}"></canvas>
            </div>
            ${d.fonte ? `<div class="jet-blk-grafico-fonte">${escHtml(d.fonte)}</div>` : ""}
          </div>`;
      }

      case "tabela": {
        const cols = Array.isArray(d.colunas) ? d.colunas : [];
        const rows = Array.isArray(d.linhas) ? d.linhas : [];
        const ths = cols.map(c => `<th>${escHtml(c)}</th>`).join("");
        const trs = rows.map(r => `<tr>${cols.map((_, ci) => `<td>${escHtml((r && r[ci]) || "")}</td>`).join("")}</tr>`).join("");
        return `
          <div class="jet-blk-tabela">
            ${d.titulo ? `<h4>${escHtml(d.titulo)}</h4>` : ""}
            <div class="jet-blk-tabela-scroll">
              <table><thead><tr>${ths}</tr></thead><tbody>${trs}</tbody></table>
            </div>
            ${d.fonte ? `<div class="jet-blk-tabela-fonte">${escHtml(d.fonte)}</div>` : ""}
          </div>`;
      }

      case "cta": {
        const txt = d.texto || "Explorar Painel Agropecuário →";
        const url = d.url || "agro.html";
        return `<div class="jet-blk-cta-wrap"><a href="${escHtml(url)}" class="jet-mag-cta">${escHtml(txt)}</a></div>`;
      }

      case "divisor":
        return `<hr class="jet-blk-divisor" />`;

      default:
        return `<div class="jet-blk-texto">${sanitizeRichHtml(d.html || "")}</div>`;
    }
  }

  function isBlockEmpty(blk) {
    if (!blk || !blk.dados) return true;
    const d = blk.dados;
    const stripHtml = s => String(s || "").replace(/<[^>]+>/g, "").replace(/&nbsp;/g, " ").trim();
    switch (blk.tipo) {
      case "texto": return !stripHtml(d.html);
      case "intertitulo": return !String(d.titulo || "").trim() && !String(d.subtitulo || "").trim();
      case "imagem": return !String(d.src || "").trim();
      case "caixa": return !String(d.titulo || "").trim() && !stripHtml(d.html);
      case "citacao": return !String(d.texto || "").trim();
      case "kpi": return !String(d.valor || "").trim() && !String(d.rotulo || "").trim();
      case "cta": return !String(d.texto || "").trim();
      case "grafico": return !Array.isArray(d.labels) || d.labels.length === 0;
      case "tabela": return !Array.isArray(d.linhas) || d.linhas.length === 0;
      default: return false;
    }
  }

  function renderPost(containerEl, post, opts) {
    if (!containerEl || !post) return;
    const options = opts || {};
    const layoutId = LAYOUTS[post.layout_base] ? post.layout_base : "01";
    const dataExt = post.data_extenso || formatDatePt(post.data_iso) || "";
    const tema = post.tema || "Agronegócio";
    const autor = post.autor || "";
    const cargo = post.cargo_autor || "";
    const titulo = post.titulo || (options.editable ? "Sem título definido" : "");
    const subtitulo = post.subtitulo || "";
    const tags = Array.isArray(post.tags) ? post.tags.filter(Boolean) : [];
    const rawBlocks = Array.isArray(post.blocos) ? post.blocos : [];
    const blocks = options.editable ? rawBlocks : rawBlocks.filter(b => !isBlockEmpty(b));

    const ribbonHtml = layoutId === "01"
      ? `<div class="jet-mag-layout-ribbon"><div class="jet-mag-ribbon-tag">${escHtml(tema)}</div><div class="jet-mag-ribbon-bar"></div></div>`
      : "";

    const tagsHtml = tags.length > 0
      ? `<div class="jet-mag-tags-band">
           <h5>Assuntos Relacionados</h5>
           <div class="jet-mag-tags-list">${tags.map(t => `<span class="jet-mag-tag-chip">${escHtml(t)}</span>`).join("")}</div>
         </div>`
      : "";

    const blocksHtml = blocks.map((blk, idx) => {
      const span = Math.min(12, Math.max(3, parseInt(blk.colSpan || 12, 10)));
      const inner = renderBlockInnerHtml(blk, options);
      if (options.renderBlockWrapper) {
        return options.renderBlockWrapper(blk, idx, span, inner);
      }
      return `<div class="jet-blk-cell jet-col-${span}" data-block-id="${escHtml(blk.id)}">${inner}</div>`;
    }).join("\n");

    containerEl.innerHTML = `
      <article class="jet-mag-sheet" data-layout="${escHtml(layoutId)}">
        <div class="jet-mag-topbar">
          <div class="jet-mag-topbar-brand">
            <span class="jet-mag-mini-badge">JET</span>
            <span>Jornal Econômico do Tocantins</span>
          </div>
          <div class="jet-mag-topbar-meta">
            <span class="jet-mag-tema-pill">${escHtml(tema)}</span>
            <span>${escHtml(dataExt)}</span>
          </div>
        </div>
        ${ribbonHtml}
        <header class="jet-mag-core-header">
          <span class="jet-mag-core-kicker">${escHtml(tema)}</span>
          <h1 class="jet-mag-core-title">${escHtml(titulo)}</h1>
          ${subtitulo ? `<p class="jet-mag-core-sub">${escHtml(subtitulo)}</p>` : ""}
          <div class="jet-mag-core-byline">
            ${autor ? `<span>Por <strong>${escHtml(autor)}</strong>${cargo ? ` • ${escHtml(cargo)}` : ""}</span>` : ""}
            ${dataExt ? `<span>Publicado em ${escHtml(dataExt)}</span>` : ""}
          </div>
        </header>
        <div class="jet-mag-blocks-wrap">
          <div class="jet-mag-grid" data-jet-grid="true">
            ${blocksHtml}
          </div>
        </div>
        ${tagsHtml}
        <footer class="jet-mag-footer">
          <div>
            <strong>${escHtml(autor || "Equipe Econômica JET")}</strong>
            ${cargo ? ` &nbsp;·&nbsp; ${escHtml(cargo)}` : ""}
            ${dataExt ? ` &nbsp;·&nbsp; ${escHtml(dataExt)}` : ""}
          </div>
          <div>
            <span>Jornal Econômico do Tocantins • Editoria ${escHtml(tema)}</span>
          </div>
        </footer>
      </article>
    `;

    // Monta os gráficos Chart.js dentro do artigo renderizado
    blocks.forEach(blk => {
      if (blk.tipo === "grafico") {
        const cvs = containerEl.querySelector(`canvas[data-chart-block="${blk.id}"]`);
        if (cvs) mountBlockChart(cvs, blk);
      }
    });
  }

  global.JETFeedRenderer = {
    THEMES,
    AUTHORS_PRESETS,
    LAYOUTS,
    escHtml,
    sanitizeRichHtml,
    resolveImgUrl,
    formatDatePt,
    nextBlockId,
    makeBlock,
    createEmptyBlockData,
    buildBlankPost,
    applyLayoutPresetToPost,
    mountBlockChart,
    renderBlockInnerHtml,
    renderPost
  };
})(window);
