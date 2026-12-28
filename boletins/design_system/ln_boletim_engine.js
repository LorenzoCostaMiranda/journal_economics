/* ==============================================================================
   LASTRO NORTE — MOTOR EDITORIAL DOS 30 LAYOUTS & PRODUTOS (FLASH, ZOOM, FORECAST)
   Compartilhado entre o Catálogo Interativo Web e o Compilador PDF (Edge Headless)
   ============================================================================== */

(function (global) {
  "use strict";

  const DEFAULT_SUB_URL = "https://lorenzocostamiranda.github.io/journal_economics/assinantes.html";

  function esc(str) {
    if (str === null || str === undefined) return "";
    return String(str)
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  // Catálogo oficial dos 29 layouts (9 FLASH permanentes por pesquisa + 10 ZOOM + 10 FORECAST)
  const CATALOG_30 = [
    // --- SÉRIE FLASH (9 MODELOS PERMANENTES — 1 POR PESQUISA) ---
    { id: "LSPA",  serie: "FLASH", nome: "Caderno de Safra (LSPA)", sub: "Topo creme editorial, fotografia ampla da lavoura, filetes finos e comparativo anual.", tag: "Permanente · LSPA", coverType: "editorial_classic", accentBar: "#c8942b" },
    { id: "ABATE", serie: "FLASH", nome: "Placar Pecuário (Abate)", sub: "Capa fotográfica dividida, indicadores X-13 em destaque e série trimestral/mensal.", tag: "Permanente · Abate", coverType: "photo_split", accentBar: "#0f2537" },
    { id: "PTL",   serie: "FLASH", nome: "Caderno Lácteo (Leite · PTL)", sub: "Capa assimétrica com foto lateral, saldo de captação e abertura mensal do trimestre.", tag: "Permanente · PTL", coverType: "side_split", accentBar: "#0b3948" },
    { id: "POG",   serie: "FLASH", nome: "Ficha Técnica Avícola (Ovos · POG)", sub: "Estética suíça ultra-limpa com filete duplo, taxa de postura e série aberta.", tag: "Permanente · POG", coverType: "swiss_clean", accentBar: "#9a6c11" },
    { id: "CONAB", serie: "FLASH", nome: "Monitor de Safra (CONAB)", sub: "Termômetro agronômico de plantio/colheita, desvio de 5 anos e tendência de rendimento.", tag: "Permanente · CONAB", coverType: "thermo_clean", accentBar: "#2e8b57" },
    { id: "COMEX", serie: "FLASH", nome: "Balança Comercial (Comex Stat)", sub: "Dupla leitura Geral vs. Agropecuário, barras de pauta exportadora e X-13 mensal.", tag: "Permanente · Comex", coverType: "comex_dual", accentBar: "#0e7490" },
    { id: "CNPJ",  serie: "FLASH", nome: "Mercado de Trabalho (CNPJs/CAGED)", sub: "Abertura de CNPJs, movimentação do Novo CAGED e ForecasTO.", tag: "Permanente · Trabalho/CNPJ", coverType: "cnpj_ledger", accentBar: "#0f2537" },
    { id: "ARRECADACAO", serie: "FLASH", nome: "Arrecadação Fiscal do Agro (SEFAZ-TO)", sub: "ICMS direto da agropecuária por atividade, peso setorial e efeito Lei Kandir.", tag: "Permanente · Arrecadação Agro", coverType: "fiscal_agro", accentBar: "#c8942b" },
    { id: "IPAR_TO",     serie: "FLASH", nome: "IPAR-TO (Performance Agro Regional)", sub: "Índice coincidente dessazonalizado (Base 2019=100), pilares e 8 microrregiões.", tag: "Permanente · IPAR-TO", coverType: "ipar_regional", accentBar: "#0b3948" },

    // --- SÉRIE ZOOM (Z01 - Z10) ---
    { id: "Z01", serie: "ZOOM", nome: "Dossiê Territorial (Atlas TO)", sub: "Silhueta estilizada do Tocantins + capítulos regionais + 3 ganchos borrados.", tag: "Geografia & Dados", coverType: "atlas", accentBar: "#0f2537" },
    { id: "Z02", serie: "ZOOM", nome: "Revista de Especialista (Guia Longo)", sub: "Evolução do formato referência para 16–22 págs com ritmo escuro/claro constante.", tag: "Padrão Dossiê", coverType: "guide", accentBar: "#c8942b" },
    { id: "Z03", serie: "ZOOM", nome: "Anatomia da Cadeia Produtiva", sub: "Fluxo visual Do Campo ao Porto mostrando valor agregado por elo produtivo.", tag: "Didático & Leigo", coverType: "chain", accentBar: "#9a6c11" },
    { id: "Z04", serie: "ZOOM", nome: "Contraste Regional (Lado a Lado)", sub: "Comparação visual direta entre polos, safras e décadas sem tabelas densas.", tag: "Comparativo", coverType: "compare", accentBar: "#0b3948" },
    { id: "Z05", serie: "ZOOM", nome: "Monografia Fotográfica de Campo", sub: "Capítulos abertos por fotografia ampla e tese humana antes dos números.", tag: "Narrativa Forte", coverType: "fullphoto", accentBar: "#0f2537" },
    { id: "Z06", serie: "ZOOM", nome: "Grandes Números & Micro-Histórias", sub: "Páginas escuras de impacto estadual alternadas com casos municipais reais.", tag: "Macro + Micro", coverType: "scorecard", accentBar: "#e5b34c" },
    { id: "Z07", serie: "ZOOM", nome: "Caderno com Abas de Navegação", sub: "Trilha superior contínua situando o leitor entre os capítulos do estudo.", tag: "Orientação Clara", coverType: "tabs", accentBar: "#0f2537" },
    { id: "Z08", serie: "ZOOM", nome: "Infográfico de Profundidade", sub: "Gráficos anotados com balões explicativos e caixa 'Como ler esta conta'.", tag: "Zero Esforço", coverType: "infographic", accentBar: "#0e7490" },
    { id: "Z09", serie: "ZOOM", nome: "Relatório de Mesa Executiva", sub: "Cada capítulo inicia com 'Resumo em 1 minuto' seguido pela evidência visual.", tag: "Duas Velocidades", coverType: "radar", accentBar: "#c8942b" },
    { id: "Z10", serie: "ZOOM", nome: "Edição Colecionável Premium", sub: "Manchetes amplas em Newsreader, muito respiro e checklist estratégico final.", tag: "Edição Anual", coverType: "swiss", accentBar: "#9a6c11" },

    // --- SÉRIE FORECAST / ForecasTO (FC01 - FC10) — 100% ASSINANTES (ZERO BORRÕES) ---
    { id: "FC01", serie: "FORECAST", nome: "Console ForecasTO (Fan Chart Hero)", sub: "Noite executiva + cones probabilísticos 50%/80%/95% estilo Bank of England.", tag: "Padrão ForecasTO", coverType: "forecasto", accentBar: "#22d3ee" },
    { id: "FC02", serie: "FORECAST", nome: "Tríade de Cenários", sub: "Cartões Base, Otimista e Pessimista com premissas prontas para viabilidade.", tag: "Crédito & Projetos", coverType: "triad", accentBar: "#e5b34c" },
    { id: "FC03", serie: "FORECAST", nome: "Bússola de Risco & Sensibilidade", sub: "Ranking de fatores que movem a projeção (câmbio, CBOT, frete, clima).", tag: "Gestão de Risco", coverType: "compass", accentBar: "#22d3ee" },
    { id: "FC04", serie: "FORECAST", nome: "Linha do Tempo 2026 → 2030", sub: "Marcos anuais cronológicos destacando saltos produtivos e pontos de virada.", tag: "Planejamento", coverType: "timeline", accentBar: "#e5b34c" },
    { id: "FC05", serie: "FORECAST", nome: "Dossiê de Crédito & Financiamento", sub: "Cada projeção traz painel 'Implicação para Bancos, Cooperativas e Margem'.", tag: "Analistas de Crédito", coverType: "credit", accentBar: "#22d3ee" },
    { id: "FC06", serie: "FORECAST", nome: "Painel Comparativo de Cadeias", sub: "Grade limpa comparando crescimento projetado entre soja, milho, arroz e boi.", tag: "Alocação de Portfólio", coverType: "matrix", accentBar: "#0e7490" },
    { id: "FC07", serie: "FORECAST", nome: "Caderno Econométrico Limpo", sub: "Estética clara estilo The Economist com linhas precisas e premissas diretas.", tag: "Rigor Leve", coverType: "swiss", accentBar: "#0f2537" },
    { id: "FC08", serie: "FORECAST", nome: "Radar de Inflexão (CAGR)", sub: "Contraste nítido entre histórico realizado e taxa composta projetada ForecasTO.", tag: "Tendências", coverType: "infographic", accentBar: "#22d3ee" },
    { id: "FC09", serie: "FORECAST", nome: "One-Pager por Ativo/Variável", sub: "1 página autossuficiente por série: tese + fan chart + 3 cenários + veredito.", tag: "Compartilhável", coverType: "scorecard", accentBar: "#e5b34c" },
    { id: "FC10", serie: "FORECAST", nome: "Edição Anual Dark Luxury", sub: "Abertura de alto luxo com matriz executiva consolidada de todo o ForecasTO.", tag: "Produto Âncora", coverType: "darklux", accentBar: "#e5b34c" }
  ];

  // Fotos reais do repositório (feed/imagens/)
  const PHOTOS = {
    soja: "soja_colheita_to.jpg",
    gado: "pecuaria_bovinos_to.jpg",
    ppm: "ppm_confinamento_to.jpg",
    silvi: "silvicultura_eucalipto_to.jpg",
    porto: "exportacao_porto_graos.jpg",
    logistica: "logistica_graos_to.jpg",
    proteina: "leite_ovos_proteina_to.jpg",
    ovos: "ovos_poedeiras_to.jpg",
    comex: "containers_comex_agro.jpg",
    emprego: "emprego_agro_tecnologia.jpg",
    empresas: "empresas_agro_gestao.jpg",
    mercado_trabalho: "mercado_trabalho_agro_to.jpg",
    arrecadacao: "arrecadacao_agro_to.jpg",
    ipar_to: "ipar_agrotins_to.jpg",
    cerrado: "cerrado_extrativismo_to.jpg"
  };

  function photoUrl(key, opts) {
    const fn = PHOTOS[key] || key;
    const base = (opts && opts.imgPrefix) ? opts.imgPrefix : "../feed/imagens/";
    return base + fn;
  }

  function blurUrl(name, opts) {
    const base = (opts && opts.blurPrefix) ? opts.blurPrefix : "design_system/blur_assets/";
    return base + name;
  }

  function subLink(opts, serie, layoutId, recurso) {
    const base = (opts && opts.subUrl) ? opts.subUrl : DEFAULT_SUB_URL;
    const sep = base.indexOf("?") >= 0 ? "&" : "?";
    return `${base}${sep}origem=${encodeURIComponent(serie)}&layout=${encodeURIComponent(layoutId)}&recurso=${encodeURIComponent(recurso)}`;
  }

  // Ícones SVG minimalistas (linha fina)
  function svgIcon(kind, color) {
    const c = color || "#e5b34c";
    const icons = {
      clock: `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="9"/><path d="M12 7v5l3 2"/></svg>`,
      grain: `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round"><path d="M12 22V9"/><path d="M12 13c-4 0-7-3-7-7 4 0 7 3 7 7z"/><path d="M12 10c4 0 7-3 7-7-4 0-7 3-7 7z"/></svg>`,
      chart: `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round"><path d="M3 19h18"/><path d="M6 15l4-5 4 3 5-7"/></svg>`,
      lock: `<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="#e5b34c" stroke-width="2.4" stroke-linecap="round"><rect x="4" y="11" width="16" height="10" rx="2"/><path d="M8 11V7a4 4 0 0 1 8 0v4"/></svg>`,
      globe: `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="9"/><path d="M3.6 9h16.8M3.6 15h16.8M12 3a14 14 0 0 1 0 18M12 3a14 14 0 0 0 0 18"/></svg>`,
      shield: `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round"><path d="M12 3l8 3v6c0 5-3.5 8.5-8 10-4.5-1.5-8-5-8-10V6l8-3z"/></svg>`,
      map: `<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="${c}" stroke-width="2" stroke-linecap="round"><path d="M3 6l6-2 6 2 6-2v14l-6 2-6-2-6 2V6z"/><path d="M9 4v14M15 6v14"/></svg>`
    };
    return icons[kind] || icons.chart;
  }

  // Silhueta estilizada do Tocantins (SVG minimalista com 4 polos produtivos)
  function svgTocantinsMap() {
    return `
    <svg viewBox="0 0 220 270" width="100%" height="185" style="display:block;">
      <defs>
        <linearGradient id="toFill" x1="0" y1="0" x2="0" y2="1">
          <stop offset="0%" stop-color="#173d59"/>
          <stop offset="100%" stop-color="#0b2436"/>
        </linearGradient>
      </defs>
      <path d="M98 14 L126 24 L138 56 L154 78 L168 118 L156 154 L148 192 L134 226 L108 248 L76 238 L62 204 L70 156 L58 112 L72 68 L84 36 Z"
            fill="url(#toFill)" stroke="#c8942b" stroke-width="2.2"/>
      <!-- Eixos Ferrovia / Br-153 -->
      <path d="M108 24 Q104 128 112 238" fill="none" stroke="rgba(34,211,238,0.45)" stroke-width="1.8" stroke-dasharray="4 3"/>
      <!-- Polos -->
      <circle cx="130" cy="68" r="6" fill="#e5b34c"/><text x="140" y="71" fill="#f8fafc" font-size="9.5" font-weight="700">Campos Lindos</text>
      <circle cx="122" cy="116" r="5" fill="#22d3ee"/><text x="131" y="119" fill="#cbd5e1" font-size="9" font-weight="600">Pedro Afonso</text>
      <circle cx="105" cy="142" r="6.5" fill="#e5b34c" stroke="#fff" stroke-width="1.5"/><text x="20" y="145" fill="#e5b34c" font-size="9.5" font-weight="800">Palmas / Porto</text>
      <circle cx="104" cy="202" r="5" fill="#22d3ee"/><text x="26" y="205" fill="#cbd5e1" font-size="9" font-weight="600">Gurupi / Formoso</text>
    </svg>`;
  }

  // Gráfico SVG de Barras Verticais (estilo card escuro do guia: 1 barra dourada destaque + outras contornadas)
  function svgDarkBarChart(bars, opts) {
    const h = (opts && opts.height) || 152;
    const w = 235;
    const maxV = Math.max.apply(null, bars.map(b => b.val)) * 1.24;
    const bw = 42;
    const gap = (w - bars.length * bw) / (bars.length + 1);
    let inner = "";
    bars.forEach((b, i) => {
      const x = gap + i * (bw + gap);
      const bh = Math.max(12, Math.round((b.val / maxV) * (h - 46)));
      const y = h - 24 - bh;
      const fill = b.win ? "#e5b34c" : "rgba(255,255,255,0.08)";
      const stroke = b.win ? "#e5b34c" : "rgba(255,255,255,0.42)";
      const tcol = b.win ? "#e5b34c" : "#e2e8f0";
      inner += `
        <rect x="${x.toFixed(1)}" y="${y.toFixed(1)}" width="${bw}" height="${bh}" rx="5" fill="${fill}" stroke="${stroke}" stroke-width="1.4"/>
        <text x="${(x + bw / 2).toFixed(1)}" y="${(y - 6).toFixed(1)}" text-anchor="middle" fill="${tcol}" font-size="11" font-weight="800">${esc(b.lbl)}</text>
        <text x="${(x + bw / 2).toFixed(1)}" y="${h - 7}" text-anchor="middle" fill="rgba(255,255,255,0.75)" font-size="9.5" font-weight="700">${esc(b.cat)}</text>
      `;
    });
    return `<svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">${inner}</svg>`;
  }

  // Gráfico SVG de Barras Horizontais Limpas (ranking municipal / cadeia)
  function svgHBarChart(items, dark, heightPx) {
    const h = heightPx || (items.length * 32 + 10);
    const rowH = Math.floor((h - 6) / Math.max(1, items.length));
    const w = 466;
    const maxV = Math.max(0.01, Math.max.apply(null, items.map(x => Math.max(0, Number(x.val) || 0)))) * 1.05;
    const maxTxtLen = Math.max.apply(null, items.map(x => String(x.txt || "").length));
    const maxLblLen = Math.max.apply(null, items.map(x => String(x.label || "").length));
    const labelW = maxLblLen > 18 ? 140 : 124;
    const rightSpace = maxTxtLen >= 22 ? 156 : (maxTxtLen >= 16 ? 132 : 96);
    const barMaxW = Math.max(110, w - labelW - rightSpace - 8);
    const barH = Math.max(10, Math.min(14, rowH - 6));
    const lblFont = maxLblLen > 18 ? "9.5" : "10.0";
    const txtFont = maxTxtLen >= 22 ? "8.8" : (maxTxtLen >= 16 ? "9.3" : "9.8");
    let out = "";
    items.forEach((it, i) => {
      const y = i * rowH + Math.max(2, Math.floor((rowH - barH) / 2));
      const bw = Math.max(6, (Math.max(0, Number(it.val) || 0) / maxV) * barMaxW);
      const cBar = it.highlight ? "#c8942b" : (dark ? "#22d3ee" : "#0f2537");
      const cTxt = dark ? "#f8fafc" : "#0f2537";
      const cSub = dark ? "#e5b34c" : "#0f2537";
      const yTxt = y + Math.round(barH * 0.80);
      out += `
        <text x="0" y="${yTxt}" fill="${cTxt}" font-size="${lblFont}" font-weight="700">${esc(it.label)}</text>
        <rect x="${labelW}" y="${y}" width="${bw.toFixed(1)}" height="${barH}" rx="2.5" fill="${cBar}"/>
        <text x="${(labelW + bw + 6).toFixed(1)}" y="${yTxt}" fill="${cSub}" font-size="${txtFont}" font-weight="700">${esc(it.txt)}</text>
      `;
    });
    return `<svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">${out}</svg>`;
  }

  // Gráfico SVG de Linha Limpa (com área suave + ponto final destacado)
  function svgLineChart(pts, dark) {
    const w = 440, h = 135;
    const padL = 24, padR = 48, padT = 24, padB = 22;
    const vals = pts.map(p => p.val);
    const minV = Math.min.apply(null, vals) * 0.92;
    const maxV = Math.max.apply(null, vals) * 1.08;
    const span = Math.max(maxV - minV, 1);
    const coords = pts.map((p, i) => {
      const x = padL + (i / Math.max(1, pts.length - 1)) * (w - padL - padR);
      const y = h - padB - ((p.val - minV) / span) * (h - padT - padB);
      return { x, y, lbl: p.lbl, cat: p.cat };
    });
    const lineD = coords.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const areaD = `${lineD} L${coords[coords.length - 1].x.toFixed(1)} ${h - padB} L${coords[0].x.toFixed(1)} ${h - padB} Z`;
    const stroke = dark ? "#22d3ee" : "#0b3948";
    const fillArea = dark ? "rgba(34,211,238,0.14)" : "rgba(11,57,72,0.10)";
    const textCol = dark ? "#cbd5e1" : "#475569";
    const last = coords[coords.length - 1];
    const first = coords[0];
    let ticks = "";
    coords.forEach((c, idx) => {
      if (idx === 0 || idx === coords.length - 1 || idx === Math.floor(coords.length / 2)) {
        ticks += `<text x="${c.x.toFixed(1)}" y="${h - 4}" text-anchor="middle" fill="${textCol}" font-size="9" font-weight="700">${esc(c.cat)}</text>`;
      }
      ticks += `<circle cx="${c.x.toFixed(1)}" cy="${c.y.toFixed(1)}" r="2.8" fill="${stroke}"/>`;
    });
    return `
      <svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">
        <line x1="${padL}" y1="${h - padB}" x2="${w - padR}" y2="${h - padB}" stroke="${dark ? "rgba(255,255,255,0.2)" : "#cbd5e1"}" stroke-width="1"/>
        <path d="${areaD}" fill="${fillArea}"/>
        <path d="${lineD}" fill="none" stroke="${stroke}" stroke-width="2.6" stroke-linecap="round"/>
        ${ticks}
        <circle cx="${last.x.toFixed(1)}" cy="${last.y.toFixed(1)}" r="5" fill="#e5b34c" stroke="#091926" stroke-width="1.5"/>
        <text x="${last.x.toFixed(1)}" y="${(last.y - 9).toFixed(1)}" text-anchor="middle" fill="${dark ? "#e5b34c" : "#0f2537"}" font-size="11" font-weight="800">${esc(last.lbl)}</text>
        <text x="${first.x.toFixed(1)}" y="${(first.y - 10).toFixed(1)}" text-anchor="start" fill="${textCol}" font-size="9.5" font-weight="700">${esc(first.lbl)}</text>
      </svg>`;
  }

  // Metade HISTÓRICA para o módulo ForecasTO (usada quando modo = FREE, sem futuros no DOM!)
  function svgForecastoHistOnly(histPts, heightPx) {
    const w = 225, h = heightPx || 132;
    const padL = 16, padR = 16, padT = 22, padB = 22;
    const vals = histPts.map(p => p.val);
    const minV = Math.min.apply(null, vals) * 0.88;
    const maxV = Math.max.apply(null, vals) * 1.15;
    const span = Math.max(maxV - minV, 1);
    const coords = histPts.map((p, i) => {
      const x = padL + (i / Math.max(1, histPts.length - 1)) * (w - padL - padR);
      const y = h - padB - ((p.val - minV) / span) * (h - padT - padB);
      return { x, y, lbl: p.lbl, cat: p.cat };
    });
    const lineD = coords.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const areaD = `${lineD} L${coords[coords.length - 1].x.toFixed(1)} ${h - padB} L${coords[0].x.toFixed(1)} ${h - padB} Z`;
    const last = coords[coords.length - 1];
    const xFontSz = coords.length > 6 ? "6.2" : "7.0";
    let dots = "";
    coords.forEach((c) => {
      dots += `<circle cx="${c.x.toFixed(1)}" cy="${c.y.toFixed(1)}" r="2.8" fill="#22d3ee"/>`;
      dots += `<text x="${c.x.toFixed(1)}" y="${h - 4}" text-anchor="middle" fill="#94a3b8" font-size="${xFontSz}" font-weight="700">${esc(c.cat)}</text>`;
    });
    return `
      <svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">
        <text x="${padL}" y="11" fill="#94a3b8" font-size="8" font-weight="800" letter-spacing="0.8">HISTÓRICO REALIZADO</text>
        <path d="${areaD}" fill="rgba(34,211,238,0.14)"/>
        <path d="${lineD}" fill="none" stroke="#22d3ee" stroke-width="2.5" stroke-linecap="round"/>
        ${dots}
        <circle cx="${last.x.toFixed(1)}" cy="${last.y.toFixed(1)}" r="4.5" fill="#e5b34c"/>
        <text x="${(last.x - 4).toFixed(1)}" y="${Math.max(20, last.y - 10).toFixed(1)}" text-anchor="end" fill="#e5b34c" font-size="9.2" font-weight="800">${esc(last.lbl)}</text>
      </svg>`;
  }

  // Fan Chart ForecasTO Completo (Bank of England / Economist Style — usado no modo FULL e no FORECAST!)
  function svgForecastoFanChart(histPts, futPts, opts) {
    const w = (opts && opts.width) || 460;
    const h = (opts && opts.height) || 175;
    const showAllPts = (h >= 195) || !!(opts && opts.showAllPoints);
    const padL = 24, padR = 60, padT = showAllPts ? 28 : 24, padB = showAllPts ? 26 : 24;
    const allVals = []
      .concat(histPts.map(p => p.val))
      .concat(futPts.map(p => p.hi95))
      .concat(futPts.map(p => p.lo95));
    const minV = Math.min.apply(null, allVals) * (showAllPts ? 0.93 : 0.90);
    const maxV = Math.max.apply(null, allVals) * (showAllPts ? 1.07 : 1.10);
    const span = Math.max(maxV - minV, 1);
    const totalN = histPts.length + futPts.length;
    const toX = idx => padL + (idx / Math.max(1, totalN - 1)) * (w - padL - padR);
    const toY = val => h - padB - ((val - minV) / span) * (h - padT - padB);
    const fmtValBr = v => {
      if (v === null || v === undefined || isNaN(v)) return "";
      const r = Math.abs(v) >= 100 ? Math.round(v * 10) / 10 : Math.round(v * 100) / 100;
      return String(r).replace(".", ",");
    };
    const shortPt = s => String(s || "").replace(/\s+(milh[õo]es(?:\s+\w+)?|mil|mi\s*[tL]?|mi\s*dz|dúzias|cabeças|emp\.)$/i, "");

    const hCoords = histPts.map((p, i) => ({ x: toX(i), y: toY(p.val), cat: p.cat, lbl: p.lbl || fmtValBr(p.val) }));
    const pivot = hCoords[hCoords.length - 1];
    const fCoords = futPts.map((p, i) => {
      const idx = histPts.length + i;
      return {
        x: toX(idx),
        yMid: toY(p.base),
        yHi95: toY(p.hi95),
        yLo95: toY(p.lo95),
        yHi50: toY(p.hi50),
        yLo50: toY(p.lo50),
        cat: p.cat,
        lblBase: p.lblBase || fmtValBr(p.base),
        lblOpt: p.lblOpt || fmtValBr(p.hi95),
        lblPess: p.lblPess || fmtValBr(p.lo95)
      };
    });

    const fan95Top = [pivot].concat(fCoords.map(c => ({ x: c.x, y: c.yHi95 })));
    const fan95Bot = [pivot].concat(fCoords.map(c => ({ x: c.x, y: c.yLo95 }))).reverse();
    const fan50Top = [pivot].concat(fCoords.map(c => ({ x: c.x, y: c.yHi50 })));
    const fan50Bot = [pivot].concat(fCoords.map(c => ({ x: c.x, y: c.yLo50 }))).reverse();

    const poly95 = fan95Top.concat(fan95Bot).map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ") + " Z";
    const poly50 = fan50Top.concat(fan50Bot).map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ") + " Z";
    const histD = hCoords.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const futD = [pivot].concat(fCoords.map(c => ({ x: c.x, y: c.yMid }))).map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");

    const lastF = fCoords[fCoords.length - 1];
    const lightBg = opts && opts.light;
    const textCol = lightBg ? "#475569" : "#94a3b8";
    const gridCol = lightBg ? "#e2e8f0" : "rgba(255,255,255,0.10)";
    const histCol = lightBg ? "#0f2537" : "#ffffff";
    const optCol = lightBg ? "#15803d" : "#4ade80";
    const pessCol = lightBg ? "#b91c1c" : "#f87171";
    const baseCol = lightBg ? "#9a6c11" : "#e5b34c";

    const xFanFontSz = (hCoords.length + fCoords.length) > 10 ? "7.0" : "7.6";
    let xLabels = "";
    hCoords.forEach((c) => {
      xLabels += `<text x="${c.x.toFixed(1)}" y="${h - 5}" text-anchor="middle" fill="${textCol}" font-size="${xFanFontSz}" font-weight="700">${esc(c.cat)}</text>`;
    });
    fCoords.forEach((c) => {
      xLabels += `<text x="${c.x.toFixed(1)}" y="${h - 5}" text-anchor="middle" fill="${lightBg ? "#0e7490" : "#22d3ee"}" font-size="${xFanFontSz}" font-weight="800">${esc(c.cat)}</text>`;
    });

    let pointMarks = "";
    if (showAllPts) {
      hCoords.forEach((c, i) => {
        const isLast = (i === hCoords.length - 1);
        pointMarks += `<circle cx="${c.x.toFixed(1)}" cy="${c.y.toFixed(1)}" r="${isLast ? 4 : 3}" fill="${histCol}"/>`;
        if (isLast) {
          const prev = i > 0 ? hCoords[i - 1] : null;
          const belowLeft = prev && prev.y < c.y - 2;
          const py = belowLeft ? Math.min(h - padB - 6, c.y + 13) : Math.max(padT + 8, c.y - 8);
          pointMarks += `<text x="${(c.x - 5).toFixed(1)}" y="${py.toFixed(1)}" text-anchor="end" fill="${histCol}" font-size="8.2" font-weight="800">${esc(shortPt(c.lbl))}</text>`;
        } else {
          const prev = i > 0 ? hCoords[i - 1] : null;
          const next = i < hCoords.length - 1 ? hCoords[i + 1] : null;
          let lx = c.x;
          let ly = Math.max(padT + 8, c.y - 8);
          let anchor = "middle";
          if (!prev && next) {
            if (next.y < c.y - 2) {
              lx = c.x + 4; ly = Math.min(h - padB - 6, c.y + 13.5); anchor = "start";
            } else {
              lx = c.x + 4; ly = Math.max(padT + 8, c.y - 7.5); anchor = "start";
            }
          } else if (prev && next) {
            const isPeak = (c.y <= prev.y && c.y <= next.y);
            const isValley = (c.y >= prev.y && c.y >= next.y);
            const isMonoFall = (prev.y < c.y - 1 && next.y > c.y - 1);
            const isMonoRise = (prev.y > c.y + 1 && next.y < c.y + 1);
            if (isPeak) {
              ly = Math.max(padT + 8, c.y - 8); anchor = "middle";
            } else if (isValley) {
              ly = Math.min(h - padB - 6, c.y + 13); anchor = "middle";
            } else if (isMonoFall) {
              lx = c.x - 5; ly = Math.min(h - padB - 6, c.y + 12.5); anchor = "end";
            } else if (isMonoRise) {
              lx = c.x - 5; ly = Math.max(padT + 8, c.y - 7); anchor = "end";
            }
          }
          pointMarks += `<text x="${lx.toFixed(1)}" y="${ly.toFixed(1)}" text-anchor="${anchor}" fill="${histCol}" font-size="8.0" font-weight="700">${esc(shortPt(c.lbl))}</text>`;
        }
      });
      fCoords.forEach((c, i) => {
        const isLast = (i === fCoords.length - 1);
        pointMarks += `<circle cx="${c.x.toFixed(1)}" cy="${c.yHi95.toFixed(1)}" r="2.4" fill="${optCol}"/>`;
        pointMarks += `<circle cx="${c.x.toFixed(1)}" cy="${c.yLo95.toFixed(1)}" r="2.4" fill="${pessCol}"/>`;
        pointMarks += `<circle cx="${c.x.toFixed(1)}" cy="${c.yMid.toFixed(1)}" r="${isLast ? 4.8 : 3.2}" fill="${baseCol}"/>`;
        if (!isLast) {
          pointMarks += `<text x="${c.x.toFixed(1)}" y="${Math.max(10, c.yHi95 - 6.5).toFixed(1)}" text-anchor="middle" fill="${optCol}" font-size="7.7" font-weight="700">${esc(shortPt(c.lblOpt))}</text>`;
          pointMarks += `<text x="${c.x.toFixed(1)}" y="${(c.yMid - 7).toFixed(1)}" text-anchor="middle" fill="${baseCol}" font-size="8.1" font-weight="800">${esc(shortPt(c.lblBase))}</text>`;
          pointMarks += `<text x="${c.x.toFixed(1)}" y="${Math.min(h - padB - 4, c.yLo95 + 12).toFixed(1)}" text-anchor="middle" fill="${pessCol}" font-size="7.7" font-weight="700">${esc(shortPt(c.lblPess))}</text>`;
        }
      });
    } else {
      pointMarks += `<circle cx="${pivot.x.toFixed(1)}" cy="${pivot.y.toFixed(1)}" r="4" fill="${histCol}"/>`;
      pointMarks += `<circle cx="${lastF.x.toFixed(1)}" cy="${lastF.yMid.toFixed(1)}" r="5" fill="${baseCol}"/>`;
    }

    return `
      <svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">
        <line x1="${padL}" y1="${padT + 20}" x2="${w - padR}" y2="${padT + 20}" stroke="${gridCol}" stroke-dasharray="3 3"/>
        <line x1="${padL}" y1="${h * 0.52}" x2="${w - padR}" y2="${h * 0.52}" stroke="${gridCol}" stroke-dasharray="3 3"/>
        <line x1="${pivot.x.toFixed(1)}" y1="${padT - 6}" x2="${pivot.x.toFixed(1)}" y2="${h - padB}" stroke="#e5b34c" stroke-width="1.3" stroke-dasharray="4 3"/>
        <text x="${(pivot.x + 5).toFixed(1)}" y="${padT - 8}" fill="#e5b34c" font-size="7.6" font-weight="800" letter-spacing="0.6">HORIZONTE ForecasTO →</text>
        <path d="${poly95}" fill="rgba(14, 165, 233, 0.16)"/>
        <path d="${poly50}" fill="rgba(14, 165, 233, 0.34)"/>
        <path d="${histD}" fill="none" stroke="${histCol}" stroke-width="2.5" stroke-linecap="round"/>
        <path d="${futD}" fill="none" stroke="#e5b34c" stroke-width="2.8" stroke-dasharray="5 3" stroke-linecap="round"/>
        ${pointMarks}
        <text x="${(lastF.x + 6).toFixed(1)}" y="${(lastF.yHi95 + 4).toFixed(1)}" fill="${optCol}" font-size="8.8" font-weight="800">${esc(shortPt(lastF.lblOpt || ""))}</text>
        <text x="${(lastF.x + 6).toFixed(1)}" y="${(lastF.yMid + 3).toFixed(1)}" fill="${baseCol}" font-size="10.2" font-weight="800">${esc(shortPt(lastF.lblBase))}</text>
        <text x="${(lastF.x + 6).toFixed(1)}" y="${(lastF.yLo95 + 3).toFixed(1)}" fill="${pessCol}" font-size="8.8" font-weight="800">${esc(shortPt(lastF.lblPess || ""))}</text>
        ${xLabels}
      </svg>`;
  }

  // Rodapé padrão
  function renderFooter(serie, pageNum, totalPages) {
    return `
      <footer class="lnb-footer">
        <span class="lnb-footer-brand"><span class="lnb-footer-dot"></span>Lastro Norte · ${esc(serie)}</span>
        <span class="lnb-page-num">${pageNum}</span>
      </footer>`;
  }

  // ============================================================================
  // COMPONENTE 1: COMENTÁRIO DO ANALISTA (CRÍTICO: ZERO DADOS SECRETOS EM MODE FREE)
  // ============================================================================
  function renderAnalystBox(cfg, opts) {
    const mode = (opts && opts.mode) || "free";
    const dark = !!cfg.dark;
    const isFree = (mode === "free");
    const link = subLink(opts, cfg.serie || "FLASH", cfg.layoutId || "F01", "comentario_analista");

    if (!isFree) {
      return `
        <div class="lnb-analyst-box">
          <div class="lnb-analyst-head">
            <span class="lnb-analyst-kicker">COMENTÁRIO DO ANALISTA · LIBERADO</span>
            <span class="lnb-analyst-who">${esc(cfg.who || "Equipe Econômica Lastro Norte")}</span>
          </div>
          <p class="lnb-analyst-visible" style="margin-bottom:0;">
            ${esc(cfg.hook)} <strong>${esc(cfg.secretFull || "")}</strong>
          </p>
        </div>`;
    }

    const blurImg = blurUrl(dark ? "blur_analyst_dark.png" : "blur_analyst_light.png", opts);
    return `
      <a href="${esc(link)}" target="_blank" rel="noopener" class="lnb-gate-link">
        <div class="lnb-analyst-box">
          <div class="lnb-analyst-head">
            <span class="lnb-analyst-kicker">COMENTÁRIO DO ANALISTA</span>
            <span class="lnb-analyst-who">${esc(cfg.who || "Equipe Lastro Norte")}</span>
          </div>
          <p class="lnb-analyst-visible">${esc(cfg.hook)}</p>
          <div class="lnb-blur-zone">
            <img src="${esc(blurImg)}" alt="Conteúdo exclusivo para assinantes" class="lnb-blur-raster" />
            <span class="lnb-lock-pill lnb-lock-overlay">${svgIcon("lock")} Exclusivo para assinantes</span>
          </div>
        </div>
      </a>`;
  }

  // ============================================================================
  // COMPONENTE 2: PREVISÃO ESTATÍSTICA — ForecasTO (ZERO FUTURO EM MODE FREE)
  // ============================================================================
  function renderForecastoBox(cfg, opts) {
    const mode = (opts && opts.mode) || "free";
    const isFree = (mode === "free");
    const link = subLink(opts, cfg.serie || "FLASH", cfg.layoutId || "F01", "forecasto");

    if (!isFree) {
      return `
        <div class="lnb-forecasto-box">
          <div class="lnb-forecasto-head">
            <span class="lnb-forecasto-brand"><span>PREVISÃO ESTATÍSTICA ·</span> <b>ForecasTO</b></span>
            <span style="font-size:8.6px;font-weight:600;letter-spacing:0.08em;text-transform:uppercase;color:#cbd5e1;">Horizonte ${esc(cfg.horizon || "2027–2030")}</span>
          </div>
          <h4 class="lnb-forecasto-title">${esc(cfg.title)}</h4>
          ${svgForecastoFanChart(cfg.hist, cfg.future, { height: cfg.chartHeight || 158 })}
          <div class="lnb-forecasto-sub">
            <span>${esc(cfg.explain || "Cenário Base (amarelo) + intervalos de confiança de 50% e 95%.")}</span>
          </div>
        </div>`;
    }

    const blurCone = blurUrl(cfg.blurType === "bars" ? "blur_forecasto_bars.png" : "blur_forecasto_cone.png", opts);
    const hFree = cfg.chartHeight >= 250 ? 195 : 126;
    return `
      <a href="${esc(link)}" target="_blank" rel="noopener" class="lnb-gate-link">
        <div class="lnb-forecasto-box">
          <div class="lnb-forecasto-head">
            <span class="lnb-forecasto-brand"><span>PREVISÃO ESTATÍSTICA ·</span> <b>ForecasTO</b></span>
            <span class="lnb-forecasto-tag">Projeção Restrita</span>
          </div>
          <h4 class="lnb-forecasto-title">${esc(cfg.title)}</h4>
          <div class="lnb-forecasto-split">
            <div class="lnb-forecasto-hist">
              ${svgForecastoHistOnly(cfg.hist, hFree)}
            </div>
            <div class="lnb-forecasto-future">
              <img src="${esc(blurCone)}" alt="Projeção ForecasTO exclusiva para assinantes" style="width:100%;height:${hFree}px;object-fit:cover;border-radius:6px;display:block;" />
              <span class="lnb-lock-pill lnb-lock-overlay lnb-lock-overlay--center">${svgIcon("lock")} Exclusivo para assinantes</span>
            </div>
          </div>
          <div class="lnb-forecasto-sub">
            <span>${esc(cfg.explain || "Toque para liberar projeções ForecasTO e bandas de confiança.")}</span>
            <strong style="color:#e5b34c;white-space:nowrap;">Abrir ForecasTO →</strong>
          </div>
        </div>
      </a>`;
  }

  // ============================================================================
  // COMPONENTE 3: TABELA COM LINHAS BORRADAS INLINE (PARA ZOOM / RANKINGS)
  // ============================================================================
  function renderRestrictedRanking(cfg, opts) {
    const mode = (opts && opts.mode) || "free";
    const isFree = (mode === "free");
    const link = subLink(opts, cfg.serie || "ZOOM", cfg.layoutId || "Z02", "ranking_forecasto");

    let rowsHtml = cfg.visibleRows.map(r => `
      <tr>
        <td>${esc(r.pos)}</td>
        <td>${esc(r.name)}</td>
        <td class="num">${esc(r.val)}</td>
        <td class="num" style="color:var(--lnb-gold-deep);font-weight:800;">${esc(r.share)}</td>
      </tr>`).join("");

    if (!isFree && cfg.secretRows) {
      rowsHtml += cfg.secretRows.map(r => `
        <tr style="background:rgba(200,148,43,0.08);">
          <td>${esc(r.pos)}</td>
          <td><strong>${esc(r.name)}</strong></td>
          <td class="num">${esc(r.val)}</td>
          <td class="num" style="color:#0e7490;font-weight:800;">${esc(r.share)}</td>
        </tr>`).join("");
      return `
        <div class="lnb-light-card">
          <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:8px;">
            <span class="lnb-kicker">${esc(cfg.kicker)}</span>
            <span style="font-size:9px;font-weight:800;color:#0e7490;">ASSINANTE LIBERADO</span>
          </div>
          <table class="lnb-mini-table">
            <thead><tr><th>#</th><th>Município / Eixo</th><th class="num">${esc(cfg.colVal)}</th><th class="num">${esc(cfg.colShare)}</th></tr></thead>
            <tbody>${rowsHtml}</tbody>
          </table>
        </div>`;
    }

    return `
      <a href="${esc(link)}" target="_blank" rel="noopener" class="lnb-gate-link">
        <div class="lnb-light-card">
          <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:8px;">
            <span class="lnb-kicker">${esc(cfg.kicker)}</span>
            <span style="font-size:9px;font-weight:800;color:#9a6c11;">PRÉVIA ABERTA</span>
          </div>
          <table class="lnb-mini-table">
            <thead><tr><th>#</th><th>Município / Eixo</th><th class="num">${esc(cfg.colVal)}</th><th class="num">${esc(cfg.colShare)}</th></tr></thead>
            <tbody>${rowsHtml}</tbody>
          </table>
          <div class="lnb-blur-zone" style="margin-top:4px;">
            <img src="${esc(blurUrl("blur_table_rows.png", opts))}" alt="Ranking completo para assinantes" class="lnb-blur-raster" />
            <span class="lnb-lock-pill lnb-lock-overlay lnb-lock-overlay--center">${svgIcon("lock")} Exclusivo para assinantes</span>
          </div>
        </div>
      </a>`;
  }

  // ============================================================================
  // CAPAS DIVERSIFICADAS (7 ARQUITETURAS VISUAIS PARA COBRIR TODOS OS 30 LAYOUTS)
  // ============================================================================
  function renderCover(cfg, layoutMeta, opts) {
    const serie = layoutMeta.serie;
    const totalPages = cfg.totalPages || 9;
    const brandPill = `
      <div class="lnb-badge-brand">
        <span class="lnb-monogram">LN</span>
        <div>
          <div style="font-family:var(--lnb-serif);font-size:13px;font-weight:800;line-height:1.05;">Lastro Norte</div>
          <div style="font-size:8px;letter-spacing:0.11em;text-transform:uppercase;opacity:0.74;font-weight:700;">Inteligência Agropecuária &amp; Econômica</div>
        </div>
      </div>`;

    // Estilo 1: Guia Referência (Faixa Creme Superior + Hero Escuro embaixo)
    if (layoutMeta.coverType === "guide" || layoutMeta.coverType === "tabs" || layoutMeta.coverType === "chain") {
      return `
      <section class="lnb-page" data-serie="${serie}" data-layout="${layoutMeta.id}">
        <div class="lnb-cover-teaser">
          <span class="lnb-kicker">${esc(cfg.teaserTag || "BOLETIM " + serie + " · TOCANTINS")}</span>
          <p class="lnb-cover-hook">${esc(cfg.hookQuestion)}</p>
          <div style="display:flex;align-items:center;gap:12px;">
            <span class="lnb-btn-pill">${esc(cfg.ctaText || "Leia nesta edição →")}</span>
            <span style="font-size:10.5px;color:#64748b;font-weight:600;">${esc(cfg.readTime || "Leitura de 5 min")}</span>
          </div>
        </div>
        <div class="lnb-cover-hero">
          <div style="display:flex;justify-content:space-between;align-items:center;">
            ${brandPill}
            <span class="lnb-badge-edicao">${esc(cfg.edicao || "EDIÇÃO 01 · 2026")}</span>
          </div>
          <div style="margin:auto 0;">
            <span style="display:inline-block;font-size:9.5px;font-weight:800;letter-spacing:0.14em;color:#e5b34c;text-transform:uppercase;margin-bottom:8px;">LAYOUT ${layoutMeta.id} · ${esc(layoutMeta.nome)}</span>
            <h1 class="lnb-h1" style="font-size:38px;color:#ffffff;margin-bottom:12px;">${esc(cfg.title)}</h1>
            <p class="lnb-lead" style="color:rgba(255,255,255,0.82);max-width:440px;">${esc(cfg.subtitle)}</p>
          </div>
          <div style="display:flex;flex-direction:column;gap:14px;">
            <div class="lnb-cover-focus-box">
              <small>${esc(cfg.focusKicker || "DESTAQUE DA EDIÇÃO")}</small>
              <strong>${esc(cfg.focusHeadline)}</strong>
            </div>
            <div style="display:flex;justify-content:space-between;align-items:center;font-size:11px;color:rgba(255,255,255,0.72);font-weight:600;">
              <span>${esc(cfg.dateStr || "Novembro de 2026 · Palmas — TO")}</span>
              <span>${totalPages} lâminas</span>
            </div>
          </div>
        </div>
        ${renderFooter(serie, 1, totalPages)}
      </section>`;
    }

    // Estilo 2: Full-Bleed Fotográfica
    if (layoutMeta.coverType === "fullphoto") {
      return `
      <section class="lnb-page lnb-page--dark" data-serie="${serie}" data-layout="${layoutMeta.id}">
        <div class="lnb-cover-fullphoto">
          <img src="${esc(photoUrl(cfg.photo || "soja", opts))}" alt="" class="lnb-cover-fullphoto-bg" />
          <div class="lnb-cover-fullphoto-scrim"></div>
          <div style="display:flex;justify-content:space-between;align-items:center;">
            ${brandPill}
            <span class="lnb-badge-edicao">${esc(cfg.edicao || serie + " · 2026")}</span>
          </div>
          <div style="margin-top:auto;">
            <span class="lnb-chapter-pill" style="margin-bottom:12px;">${esc(layoutMeta.id)} · ${esc(layoutMeta.nome)}</span>
            <h1 class="lnb-h1" style="font-size:36px;color:#fff;margin-bottom:12px;">${esc(cfg.title)}</h1>
            <p class="lnb-lead" style="color:rgba(255,255,255,0.88);margin-bottom:18px;">${esc(cfg.subtitle)}</p>
            <div class="lnb-grid-3">
              ${(cfg.coverKpis || [
                { k: "Safra TO", v: "9,23 mi t" },
                { k: "Rebanho", v: "11,5 mi cab" },
                { k: "Exportação", v: "95,2% agro" }
              ]).map(x => `
                <div style="background:rgba(9,25,38,0.72);border:1px solid rgba(229,179,76,0.4);border-radius:10px;padding:9px 10px;">
                  <div style="font-size:8.5px;text-transform:uppercase;letter-spacing:0.09em;color:#e5b34c;font-weight:800;">${esc(x.k)}</div>
                  <div style="font-family:var(--lnb-serif);font-size:17px;font-weight:800;color:#fff;margin-top:2px;">${esc(x.v)}</div>
                </div>`).join("")}
            </div>
          </div>
        </div>
        ${renderFooter(serie, 1, totalPages)}
      </section>`;
    }

    // Estilo 3: ForecasTO / Noite Executiva / Dark Luxury
    if (layoutMeta.coverType === "forecasto" || layoutMeta.coverType === "darklux" || layoutMeta.coverType === "triad" || layoutMeta.coverType === "credit" || layoutMeta.coverType === "compass" || layoutMeta.coverType === "timeline" || layoutMeta.coverType === "matrix") {
      return `
      <section class="lnb-page lnb-page--dark" data-serie="${serie}" data-layout="${layoutMeta.id}">
        <div class="lnb-inner" style="justify-content:space-between;background:radial-gradient(circle at 88% 12%, rgba(34,211,238,0.16), transparent 46%), radial-gradient(circle at 15% 85%, rgba(229,179,76,0.14), transparent 45%);">
          <div style="display:flex;justify-content:space-between;align-items:center;">
            ${brandPill}
            <span class="lnb-chapter-pill" style="background:rgba(34,211,238,0.15);color:#22d3ee;border-color:rgba(34,211,238,0.4);">🔒 ASSINANTES · ForecasTO</span>
          </div>
          <div>
            <span class="lnb-kicker" style="color:#22d3ee;">PRODUTO PREDITIVO EXCLUSIVO · LAYOUT ${layoutMeta.id}</span>
            <h1 class="lnb-h1" style="font-size:37px;color:#ffffff;margin:8px 0 10px 0;">${esc(cfg.title)}</h1>
            <p class="lnb-lead" style="color:rgba(241,245,249,0.86);">${esc(cfg.subtitle)}</p>
          </div>
          <div class="lnb-dark-card lnb-dark-card--soft" style="border-color:rgba(34,211,238,0.30);">
            <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:6px;">
              <span style="font-size:9px;font-weight:800;letter-spacing:0.12em;color:#e5b34c;text-transform:uppercase;">Horizonte 2027–2030 · Prévia da Modelagem</span>
              <span style="font-size:9px;color:#22d3ee;font-weight:700;">Bandas 50% / 95%</span>
            </div>
            ${svgForecastoFanChart(
              [{ cat: "2023", val: 2.35, lbl: "2,35" }, { cat: "2024", val: 2.68, lbl: "2,68" }, { cat: "2025", val: 2.91, lbl: "2,91" }, { cat: "2026", val: 3.12, lbl: "3,12" }],
              [
                { cat: "2027", base: 3.28, hi50: 3.40, lo50: 3.16, hi95: 3.55, lo95: 3.01, lblBase: "3,28" },
                { cat: "2028", base: 3.43, hi50: 3.60, lo50: 3.25, hi95: 3.82, lo95: 3.02, lblBase: "3,43" },
                { cat: "2029", base: 3.56, hi50: 3.79, lo50: 3.32, hi95: 4.04, lo95: 3.05, lblBase: "3,56" },
                { cat: "2030", base: 3.68, hi50: 3.96, lo50: 3.39, hi95: 4.25, lo95: 3.08, lblBase: "3,68 bi", lblOpt: "4,25", lblPess: "3,08" }
              ],
              { height: 152 }
            )}
          </div>
          <div class="lnb-grid-3">
            <div class="lnb-scenario-card lnb-scenario-card--pess"><small>Pessimista</small><strong style="color:#f87171;">US$ 3,08 bi</strong><span>Choque clima / frete</span></div>
            <div class="lnb-scenario-card lnb-scenario-card--base"><small>Referência</small><strong style="color:#e5b34c;">US$ 3,68 bi</strong><span>+6,2% a.a. até 2030</span></div>
            <div class="lnb-scenario-card lnb-scenario-card--opt"><small>Otimista</small><strong style="color:#4ade80;">US$ 4,25 bi</strong><span>Demanda + câmbio</span></div>
          </div>
        </div>
        ${renderFooter("FORECAST · ForecasTO", 1, totalPages)}
      </section>`;
    }

    // Estilo 4: Atlas Map (ZOOM)
    if (layoutMeta.coverType === "atlas") {
      return `
      <section class="lnb-page lnb-page--dark" data-serie="${serie}" data-layout="${layoutMeta.id}">
        <div class="lnb-inner" style="justify-content:space-between;">
          <div style="display:flex;justify-content:space-between;align-items:center;">
            ${brandPill}
            <span class="lnb-badge-edicao">${esc(layoutMeta.id)} · ATLAS TO</span>
          </div>
          <div>
            <span class="lnb-kicker">139 MUNICÍPIOS · RADIOGRAFIA ESTRUTURAL</span>
            <h1 class="lnb-h1" style="font-size:34px;color:#fff;margin:8px 0;">${esc(cfg.title)}</h1>
            <p class="lnb-lead" style="color:rgba(255,255,255,0.82);">${esc(cfg.subtitle)}</p>
          </div>
          <div class="lnb-dark-card lnb-dark-card--soft" style="display:grid;grid-template-columns:1.1fr 0.9fr;gap:10px;align-items:center;">
            ${svgTocantinsMap()}
            <div style="display:flex;flex-direction:column;gap:12px;">
              <div><div class="lnb-kpi-big" style="font-size:28px;">15,07 bi</div><div class="lnb-kpi-unit">Valor Bruto PAM (R$)</div></div>
              <div><div class="lnb-kpi-big" style="font-size:28px;color:#22d3ee;">11,53 mi</div><div class="lnb-kpi-unit">Cabeças Bovinas (PPM)</div></div>
              <div><div class="lnb-kpi-big" style="font-size:28px;color:#fff;">139</div><div class="lnb-kpi-unit">Municípios Mapeados</div></div>
            </div>
          </div>
          <div class="lnb-explain-box"><strong>O que muda neste ZOOM:</strong> Em vez de tabelas brutas, você percorre os 4 eixos produtivos do Estado com leitura leve e direta.</div>
        </div>
        ${renderFooter(serie, 1, totalPages)}
      </section>`;
    }

    // Estilo 5: Swiss / Minimalist / Radar / Thermo / Scorecard / Showcase / Pocket
    return `
    <section class="lnb-page" data-serie="${serie}" data-layout="${layoutMeta.id}">
      <div class="lnb-inner" style="justify-content:space-between;">
        <div style="display:flex;justify-content:space-between;align-items:center;">
          ${brandPill}
          <span class="lnb-chapter-pill">${esc(layoutMeta.id)} · ${esc(serie)}</span>
        </div>
        <div>
          <div class="lnb-swiss-rule" style="margin-bottom:14px;"></div>
          <span class="lnb-kicker">${esc(layoutMeta.nome)} · ${esc(layoutMeta.tag)}</span>
          <h1 class="lnb-h1" style="font-size:35px;color:var(--lnb-navy);margin:8px 0 10px 0;">${esc(cfg.title)}</h1>
          <p class="lnb-lead">${esc(cfg.subtitle)}</p>
        </div>
        ${layoutMeta.coverType === "thermo" ? `
          <div class="lnb-thermo-bar">
            ${(cfg.thermoItems || [
              { k: "Lavouras", v: "▲ +8,4%", cls: "" },
              { k: "Bovinos", v: "● Estável", cls: "warn" },
              { k: "Comex Agro", v: "▲ 95,2%", cls: "" }
            ]).map(ti => `<div class="lnb-thermo-item ${esc(ti.cls || "")}"><small>${esc(ti.k)}</small><strong>${esc(ti.v)}</strong></div>`).join("")}
          </div>` : ""}
        <div class="lnb-radar-list">
          ${(cfg.tocItems || [
            { n: "01", t: "Safra recorde e ganho de produtividade por hectare", p: "pág. 3" },
            { n: "02", t: "Frigoríficos, laticínios e avicultura de postura", p: "pág. 5" },
            { n: "03", t: "Comentário do Analista + Previsão ForecasTO", p: "pág. 7" }
          ]).map(it => `
            <div class="lnb-radar-row">
              <span class="lnb-radar-idx">${esc(it.n)}</span>
              <span style="font-size:12px;font-weight:700;color:var(--lnb-navy);">${esc(it.t)}</span>
              <span style="font-size:10px;font-weight:800;color:#64748b;">${esc(it.p)}</span>
            </div>`).join("")}
        </div>
        <div class="lnb-photo-wrap" style="height:190px;">
          <img src="${esc(photoUrl(cfg.photo || "logistica", opts))}" alt="" class="lnb-photo" />
        </div>
      </div>
      ${renderFooter(serie, 1, totalPages)}
    </section>`;
  }

  // Contracapa Institucional Padrão (conversão + compartilhamento)
  function renderBackCover(cfg, opts) {
    const mode = (opts && opts.mode) || "free";
    const isFree = (mode === "free");
    const link = subLink(opts, cfg.serie, cfg.layoutId || "F01", "contracapa");
    return `
    <section class="lnb-page" data-serie="${cfg.serie}" data-layout="${cfg.layoutId || ""}">
      <div class="lnb-backcover-strip">
        <span class="lnb-kicker">${esc(cfg.nextKicker || "NA PRÓXIMA EDIÇÃO")}</span>
        <p style="font-family:var(--lnb-serif);font-size:16px;font-weight:700;margin:4px 0 0 0;color:var(--lnb-navy);">${esc(cfg.nextText)}</p>
      </div>
      <div class="lnb-backcover-body">
        <div>
          <span class="lnb-kicker" style="color:#e5b34c;">ASSINATURA LASTRO NORTE + ForecasTO</span>
          <h2 class="lnb-h2" style="color:#fff;font-size:27px;margin:6px 0 18px 0;">Dados de hoje para decidir a safra e o crédito de amanhã.</h2>
          <div style="display:flex;flex-direction:column;gap:14px;">
            <div class="lnb-value-prop"><span class="lnb-value-num">01</span><div><strong style="display:block;font-size:13.5px;">Leitura rápida sem excesso de ruído</strong><span style="font-size:11.5px;color:rgba(255,255,255,0.74);">Gráficos limpos, mapas municipais e explicações claras de quanto muda na margem e no frete.</span></div></div>
            <div class="lnb-value-prop"><span class="lnb-value-num">02</span><div><strong style="display:block;font-size:13.5px;">Comentários completos dos analistas</strong><span style="font-size:11.5px;color:rgba(255,255,255,0.74);">Leitura de risco e interpretação de bastidores econômicos sem cortes ou borrões.</span></div></div>
            <div class="lnb-value-prop"><span class="lnb-value-num">03</span><div><strong style="display:block;font-size:13.5px;">Previsões estatísticas ForecasTO</strong><span style="font-size:11.5px;color:rgba(255,255,255,0.74);">Cones de probabilidade 50%/95% e cenários 2027–2030 desenhados para projetistas e crédito rural.</span></div></div>
          </div>
        </div>
        <div style="display:flex;flex-direction:column;gap:10px;">
          <a href="${esc(link)}" target="_blank" rel="noopener" class="lnb-gate-link" style="background:#f4f1ea;color:#0f2537 !important;padding:16px;border-radius:14px;text-align:center;">
            <strong style="display:block;font-family:var(--lnb-serif);font-size:18px;margin-bottom:4px;">${isFree ? "Desbloquear Comentários & ForecasTO" : "Você está na Edição Completa de Assinante"}</strong>
            <span style="display:block;font-size:11px;color:#475569;margin-bottom:10px;">${isFree ? "Toque para conhecer o ambiente de assinantes Lastro Norte" : "Acesse também todas as séries históricas em Excel/RDS no portal"}</span>
            <span class="lnb-btn-pill lnb-btn-pill--gold" style="padding:8px 18px;font-size:11.5px;">${isFree ? "🔒 Acessar área de assinantes →" : "Ir ao Portal Lastro Norte →"}</span>
          </a>
          <div style="font-size:9px;color:rgba(255,255,255,0.52);line-height:1.4;text-align:center;">
            Protótipo de Design Editorial Lastro Norte · Valores e projeções ilustrativos nesta etapa criativa · Fontes base: CONAB, IBGE (PAM/PPM/PEVS/LSPA/ABATE/PTL/POG), Comex Stat, RAIS/CAGED.
          </div>
        </div>
      </div>
      ${renderFooter(cfg.serie, cfg.totalPages, cfg.totalPages)}
    </section>`;
  }

  // ============================================================================
  // PROTÓTIPOS COMPLETOS DE PRODUÇÃO CRIATIVA (FLASH 9p · ZOOM 18p · FORECAST 14p)
  // ============================================================================

  function buildFlashPrototypeHtml(layoutId, opts) {
    const meta = CATALOG_30.find(x => x.id === (layoutId || "F01")) || CATALOG_30[0];
    const total = 9;
    const p = [];

    // Pág 1: Capa
    p.push(renderCover({
      edicao: "FLASH · EDIÇÃO PROTÓTIPO 01",
      teaserTag: "CONJUNTURA AGROPECUÁRIA · TOCANTINS",
      hookQuestion: "O Tocantins já colhe 9,23 mi de toneladas — mas onde o frete e a armazenagem apertam sua margem em 2027?",
      ctaText: "Abrir síntese executiva →",
      readTime: "Leitura de 4 min · 9 lâminas",
      title: "Safra Recorde, Proteína Firme e Pressão Logística",
      subtitle: "Um retrato direto das pesquisas mensais e trimestrais (CONAB, LSPA, Abate, Leite, Ovos e Comex) sem tabelas pesadas.",
      focusKicker: "EIXO EM DESTAQUE",
      focusHeadline: "Soja + Milho 2ª Safra sustentam 95% das exportações",
      dateStr: "Novembro de 2026 · Palmas — TO",
      photo: "soja",
      totalPages: total
    }, meta, opts));

    // Pág 2: Sumário Visual 2x2 (igual pág 2 do guia)
    p.push(`
    <section class="lnb-page" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <div class="lnb-section-banner" style="background:var(--lnb-gold);color:#091926;">
          <div>
            <small style="display:block;font-size:9px;font-weight:800;letter-spacing:0.12em;">NA EDIÇÃO DE HOJE</small>
            <h2 style="color:#091926;">O agro do Estado em 4 blocos visuais</h2>
          </div>
          ${svgIcon("clock", "#091926")}
        </div>
        <p class="lnb-lead">Selecionamos o que realmente mexeu no campo, nos frigoríficos e na balança comercial tocantinense neste ciclo — já traduzido para decisão rápida.</p>
        <div class="lnb-grid-2" style="flex:1 1 auto;align-content:start;">
          <div class="lnb-cream-card">
            ${svgIcon("grain", "#9a6c11")}
            <h3 class="lnb-h3" style="margin:8px 0 4px 0;">Grãos no topo histórico</h3>
            <p class="lnb-body" style="font-size:11.5px;">CONAB confirma <span class="lnb-gold-txt">9,23 mi t</span> com avanço simultâneo de área e produtividade no cerrado.</p>
          </div>
          <div class="lnb-cream-card">
            ${svgIcon("shield", "#0b3948")}
            <h3 class="lnb-h3" style="margin:8px 0 4px 0;">Proteína com ritmo firme</h3>
            <p class="lnb-body" style="font-size:11.5px;">Abate bovino inspecionado e leite industrial estabilizam a oferta regional no 2º semestre.</p>
          </div>
          <div class="lnb-cream-card">
            ${svgIcon("globe", "#0b3948")}
            <h3 class="lnb-h3" style="margin:8px 0 4px 0;">Superávit de divisas</h3>
            <p class="lnb-body" style="font-size:11.5px;">Complexo soja e carne respondem por <span class="lnb-gold-txt">95,2%</span> da pauta exportadora estadual.</p>
          </div>
          <div class="lnb-cream-card">
            ${svgIcon("chart", "#9a6c11")}
            <h3 class="lnb-h3" style="margin:8px 0 4px 0;">Gatilho ForecasTO</h3>
            <p class="lnb-body" style="font-size:11.5px;">No final do boletim: leitura do analista + projeção estatística de preços e embarques.</p>
          </div>
        </div>
        <div class="lnb-explain-box"><strong>Sem esforço cognitivo:</strong> se quiser baixar as planilhas completas em Excel ou RDS, elas continuam organizadas na aba <em>Banco de Dados</em> do portal.</div>
      </div>
      ${renderFooter("FLASH", 2, total)}
    </section>`);

    // Pág 3: Card Escuro Hero + Barras Verticais (Grãos)
    p.push(`
    <section class="lnb-page" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <div class="lnb-section-banner">
          <div><small style="display:block;font-size:8.5px;color:#e5b34c;font-weight:800;letter-spacing:0.12em;">BLOCO 01 · LAVOURAS (CONAB / LSPA)</small><h2>O mercado em 1 minuto</h2></div>
          ${svgIcon("grain", "#e5b34c")}
        </div>
        <div class="lnb-dark-card">
          <div class="lnb-hero-split">
            <div>
              <p class="lnb-kpi-big">9,23 mi</p>
              <div class="lnb-kpi-unit">toneladas de grãos (2025/26)</div>
              <p class="lnb-kpi-sub">Mais que o dobro do volume registrado dez safras atrás no Estado.</p>
            </div>
            <div>
              ${svgDarkBarChart([
                { cat: "21/22", val: 6.4, lbl: "6,4 mi", win: false },
                { cat: "23/24", val: 7.9, lbl: "7,9 mi", win: false },
                { cat: "25/26", val: 9.23, lbl: "9,23 mi", win: true }
              ])}
            </div>
          </div>
        </div>
        <h3 class="lnb-h2" style="font-size:20px;">Soja lidera com 5,08 milhões de toneladas e milho 2ª safra consolida rotação</h3>
        <p class="lnb-body">O ganho de escala vem da conversão de pastagens degradadas (<span class="lnb-gold-txt">2,40 milhões de hectares</span> semeados) aliada a pacotes tecnológicos de ciclo curto. Isso libera a janela da safrinha de milho (2,33 mi t) com menos risco climático.</p>
        <div class="lnb-explain-box"><strong>Na prática:</strong> mais milho disponível no Estado reduz o custo da ração local e melhora a competitividade do confinamento bovino e da avicultura no próprio Tocantins.</div>
      </div>
      ${renderFooter("FLASH", 3, total)}
    </section>`);

    // Pág 4: Foto + Narrativa Proteína Animal (Pecuária & Abate)
    p.push(`
    <section class="lnb-page" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">BLOCO 02 · PECUÁRIA &amp; FRIGORÍFICOS</span>
        <h2 class="lnb-h2">Integração lavoura-pecuária segura o abate bovino na entressafra</h2>
        <div class="lnb-photo-wrap" style="height:215px;">
          <img src="${esc(photoUrl("gado", opts))}" alt="Bovinocultura Tocantins" class="lnb-photo" />
        </div>
        <div class="lnb-photo-credit"><span>Rebanho estadual acima de 11,5 milhões de cabeças</span><span>FONTE: IBGE / ABATE TRIMESTRAL</span></div>
        <p class="lnb-lead">Os frigoríficos sob inspeção sanitária mantiveram ritmo constante de abate ao longo dos últimos trimestres, evitando os vales agudos de oferta típicos do período seco.</p>
        <div class="lnb-grid-2">
          <div class="lnb-light-card">
            <span class="lnb-kicker">LEITE CRU (PTL)</span>
            <strong style="display:block;font-family:var(--lnb-serif);font-size:22px;color:var(--lnb-navy);margin:4px 0;">Captação estável</strong>
            <p class="lnb-body" style="font-size:11px;">Laticínios inspecionados mantêm demanda firme nas bacias centro-norte.</p>
          </div>
          <div class="lnb-light-card">
            <span class="lnb-kicker">OVOS (POG · TAB. 915)</span>
            <strong style="display:block;font-family:var(--lnb-serif);font-size:22px;color:var(--lnb-gold-deep);margin:4px 0;">12,1 mi dúzias/tri</strong>
            <p class="lnb-body" style="font-size:11px;">Plantel ativo de 1,97 milhão de poedeiras amplia diversificação proteica.</p>
          </div>
        </div>
      </div>
      ${renderFooter("FLASH", 4, total)}
    </section>`);

    // Pág 5: Página Escura Comparativa ("Grandes Números de Curto Prazo")
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">PULSO TRIMESTRAL · VISÃO CONSOLIDADA</span>
        <h2 class="lnb-h2">Três motores sustentam a receita rural tocantinense</h2>
        <div class="lnb-dark-card lnb-dark-card--soft">
          <span class="lnb-kicker" style="color:#22d3ee;">COMPOSIÇÃO DA PRODUÇÃO DE GRÃOS (LSPA)</span>
          <div style="margin-top:10px;">
            ${svgHBarChart([
              { label: "Soja em grão", val: 5.08, txt: "5,08 mi t", highlight: true },
              { label: "Milho 2ª safra", val: 2.33, txt: "2,33 mi t", highlight: false },
              { label: "Arroz em casca", val: 0.65, txt: "645 mil t", highlight: false },
              { label: "Outras culturas", val: 1.17, txt: "1,17 mi t", highlight: false }
            ], true)}
          </div>
        </div>
        <div class="lnb-grid-2">
          <div class="lnb-dark-card lnb-dark-card--soft">
            <small class="lnb-kicker">EXPORTAÇÃO AGRO</small>
            <div class="lnb-kpi-big" style="font-size:30px;margin:6px 0 2px 0;">95,2%</div>
            <p class="lnb-kpi-sub">Fatia da agropecuária nos embarques estaduais (Comex Stat).</p>
          </div>
          <div class="lnb-dark-card lnb-dark-card--soft">
            <small class="lnb-kicker" style="color:#22d3ee;">SALDO COMERCIAL</small>
            <div class="lnb-kpi-big" style="font-size:30px;color:#22d3ee;margin:6px 0 2px 0;">Positivo</div>
            <p class="lnb-kpi-sub">Mesmo nos meses de pico de importação de fertilizantes NPK.</p>
          </div>
        </div>
        <div class="lnb-explain-box"><strong>Como ler este quadro:</strong> A pauta tocantinense ganha fôlego quando soja e carne trabalham juntas, reduzindo a dependência de um único preço internacional.</div>
      </div>
      ${renderFooter("FLASH", 5, total)}
    </section>`);

    // Pág 6: Logística, Portos & Escoamento (Foto + Série Temporal)
    p.push(`
    <section class="lnb-page" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">BLOCO 03 · COMEX &amp; CORREDOR NORTE</span>
        <h2 class="lnb-h2">Embarques avançam no Arco Norte, mas custo de frete volta ao radar</h2>
        <div class="lnb-photo-wrap" style="height:175px;">
          <img src="${esc(photoUrl("porto", opts))}" alt="Exportação portuária de grãos" class="lnb-photo" />
        </div>
        <div class="lnb-light-card">
          <span class="lnb-kicker" style="margin-bottom:4px;display:block;">TRAJETÓRIA DE EXPORTAÇÃO ANUAL DO AGRO (US$ BILHÕES)</span>
          ${svgLineChart([
            { cat: "2021", val: 1.72, lbl: "1,72 bi" },
            { cat: "2022", val: 2.15, lbl: "2,15 bi" },
            { cat: "2023", val: 2.48, lbl: "2,48 bi" },
            { cat: "2024", val: 2.74, lbl: "2,74 bi" },
            { cat: "2025", val: 2.91, lbl: "2,91 bi" },
            { cat: "2026*", val: 3.12, lbl: "3,12 bi" }
          ], false)}
        </div>
        <p class="lnb-body">Os corredores ferroviário e rodoviário rumo a Itaqui e Barcarena elevaram a competitividade dos polos do Tocantins frente ao Centro-Oeste tradicional.</p>
      </div>
      ${renderFooter("FLASH", 6, total)}
    </section>`);

    // Pág 7: FINAL FLASH — MOMENTOS DE CONVERSÃO (PARTE 1: COMENTÁRIO DO ANALISTA INLINE)
    p.push(`
    <section class="lnb-page" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">FECHAMENTO ANALÍTICO · SÍNTESE DE MARGEM</span>
        <h2 class="lnb-h2">Câmbio firme segura receita, porém janela de insumos exige cautela</h2>
        <p class="lnb-body">Com a soja consolidada acima de 5 milhões de toneladas e os frigoríficos operando próximos da capacidade regular, o foco do produtor e das instituições de crédito deixa de ser apenas volume e passa a ser <strong>relação de troca entre adubo, frete e preço futuro</strong>.</p>
        <div class="lnb-light-card" style="display:grid;grid-template-columns:1fr 1fr;gap:12px;">
          <div>
            <small class="lnb-kicker">INSUMOS IMPORTADOS</small>
            <strong style="display:block;font-family:var(--lnb-serif);font-size:20px;margin:3px 0;">Adubos NPK</strong>
            <span style="font-size:11px;color:#475569;">Aceleram entrada sazonal antes do plantio da próxima janela.</span>
          </div>
          <div>
            <small class="lnb-kicker">LIQUIDEZ REGIONAL</small>
            <strong style="display:block;font-family:var(--lnb-serif);font-size:20px;color:var(--lnb-gold-deep);margin:3px 0;">Crédito Seletivo</strong>
            <span style="font-size:11px;color:#475569;">Projetos com armazenagem própria ganham vantagem no spread.</span>
          </div>
        </div>
        ${renderAnalystBox({
          serie: "FLASH",
          layoutId: meta.id,
          who: "Tarcisio Iago & Lorenzo Costa",
          hook: "Embora os embarques sigam em ritmo recorde neste fechamento, nossa leitura de custos mostra um ponto de atenção pouco visível nos números agregados: o prêmio portuário e o frete rodoviário de ponta podem comprimir...",
          secretFull: "a margem líquida em até R$ 8,40 por saca nos municípios fora do raio ferroviário no 1º trimestre de 2027, favorecendo apenas produtores que travaram adubo e câmbio abaixo de R$ 5,45."
        }, opts)}
        <div class="lnb-explain-box"><strong>Por que ler o comentário completo?</strong> Economistas destrincham o risco invisível por trás da média estadual antes da tomada de crédito de custeio.</div>
      </div>
      ${renderFooter("FLASH", 7, total)}
    </section>`);

    // Pág 8: FINAL FLASH — MOMENTOS DE CONVERSÃO (PARTE 2: PREVISÃO ESTATÍSTICA ForecasTO)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker" style="color:#22d3ee;">HORIZONTE PREDITIVO · MODELAGEM ForecasTO</span>
        <h2 class="lnb-h2">Para onde caminham as exportações e o valor da safra nos próximos 4 ciclos?</h2>
        <p class="lnb-body">Os números históricos até 2026 já são conhecidos por todo o mercado. A diferença competitiva para quem aprova financiamentos, planeja armazéns ou precifica terras está nas <strong>bandas de probabilidade do próximo ciclo</strong>.</p>
        ${renderForecastoBox({
          serie: "FLASH",
          layoutId: meta.id,
          title: "Exportações Agropecuárias do Tocantins (US$ bilhões)",
          horizon: "2027–2030",
          blurType: "cone",
          hist: [
            { cat: "2022", val: 2.15, lbl: "2,15" },
            { cat: "2023", val: 2.48, lbl: "2,48" },
            { cat: "2024", val: 2.74, lbl: "2,74" },
            { cat: "2025", val: 2.91, lbl: "2,91" },
            { cat: "2026", val: 3.12, lbl: "3,12 bi" }
          ],
          future: [
            { cat: "2027", base: 3.28, hi50: 3.40, lo50: 3.16, hi95: 3.55, lo95: 3.01, lblBase: "3,28" },
            { cat: "2028", base: 3.43, hi50: 3.60, lo50: 3.25, hi95: 3.82, lo95: 3.02, lblBase: "3,43" },
            { cat: "2029", base: 3.56, hi50: 3.79, lo50: 3.32, hi95: 4.04, lo95: 3.05, lblBase: "3,56" },
            { cat: "2030", base: 3.68, hi50: 3.96, lo50: 3.39, hi95: 4.25, lo95: 3.08, lblBase: "3,68 bi", lblOpt: "4,25", lblPess: "3,08" }
          ],
          explain: "Projeção estatística ForecasTO — inclui cenários Base, Otimista e Pessimista."
        }, opts)}
        <div class="lnb-dark-card lnb-dark-card--soft">
          <strong style="display:block;font-size:12px;color:#e5b34c;margin-bottom:4px;">O que você desbloqueia no Boletim FORECAST completo:</strong>
          <span style="font-size:11.2px;color:rgba(255,255,255,0.82);line-height:1.42;display:block;">Séries projetadas para Soja, Milho, Arroz, Bovinos, Abate, Câmbio, CNPJs e Emprego Rural prontas para comitês de crédito e projetos de viabilidade.</span>
        </div>
      </div>
      ${renderFooter("FLASH", 8, total)}
    </section>`);

    // Pág 9: Contracapa
    p.push(renderBackCover({
      serie: "FLASH",
      layoutId: meta.id,
      totalPages: total,
      nextKicker: "EM SEGUIDA NO PORTAL",
      nextText: "Boletim ZOOM: os 139 municípios e a radiografia da PAM, PPM e PEVS."
    }, opts));

    return p.join("\n");
  }

  // ============================================================================
  // PROTÓTIPO COMPLETO ZOOM (18 PÁGINAS · 3 MOMENTOS BORRADOS INLINE: INÍCIO, MEIO, FIM)
  // ============================================================================
  function buildZoomPrototypeHtml(layoutId, opts) {
    const meta = CATALOG_30.find(x => x.id === (layoutId || "Z02")) || CATALOG_30[11];
    const total = 18;
    const p = [];

    // Pág 1: Capa
    p.push(renderCover({
      edicao: "ZOOM · EDIÇÃO PROTÓTIPO 01",
      teaserTag: "RADIOGRAFIA ESTRUTURAL · 139 MUNICÍPIOS",
      hookQuestion: "Como o agro do Tocantins saltou para R$ 15 bi nas lavouras e 11,5 mi de cabeças no rebanho?",
      ctaText: "Explorar radiografia estadual →",
      readTime: "Leitura fluida de 10 min · 18 lâminas",
      title: "Estrutura Produtiva & Interiorização do Agro Tocantinense",
      subtitle: "Análise visual das pesquisas anuais PAM, PPM, PEVS, Comex Municipal, RAIS/CAGED e Demografia Empresarial.",
      focusKicker: "RADIOGRAFIA TERRITORIAL",
      focusHeadline: "Campos Lindos, Porto Nacional, Pedro Afonso e o avanço do Centro-Sul",
      dateStr: "Novembro de 2026 · Palmas — TO",
      photo: "cerrado",
      totalPages: total
    }, meta, opts));

    // Pág 2: Mapa de Navegação em 4 Capítulos
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-inner">
        <div class="lnb-section-banner"><div><small style="color:#e5b34c;font-weight:800;font-size:8.5px;letter-spacing:0.12em;">ROTEIRO DO DOSSIÊ</small><h2>Quatro lentes sobre o território</h2></div>${svgIcon("map", "#e5b34c")}</div>
        <p class="lnb-lead">Organizamos os dados estruturais mais robustos do Estado em capítulos visuais rápidos — conectando terra, rebanho, floresta e renda formal.</p>
        <div class="lnb-grid-2" style="flex:1 1 auto;align-content:start;">
          <div class="lnb-light-card"><span class="lnb-kicker">CAPÍTULO 01</span><h3 class="lnb-h3" style="margin:6px 0;">Lavouras (PAM)</h3><p class="lnb-body" style="font-size:11.2px;">R$ 15,07 bi em valor bruto, ganho de rendimento por hectare e concentração municipal.</p></div>
          <div class="lnb-light-card"><span class="lnb-kicker">CAPÍTULO 02</span><h3 class="lnb-h3" style="margin:6px 0;">Pecuária (PPM)</h3><p class="lnb-body" style="font-size:11.2px;">11,53 mi de cabeças bovinas, avanço genético e bacias leiteira e aquícola.</p></div>
          <div class="lnb-light-card"><span class="lnb-kicker">CAPÍTULO 03</span><h3 class="lnb-h3" style="margin:6px 0;">Silvicultura (PEVS)</h3><p class="lnb-body" style="font-size:11.2px;">Eucalipto industrial e extrativismo tradicional (babaçu e pequi) somam R$ 183 mi.</p></div>
          <div class="lnb-light-card"><span class="lnb-kicker">CAPÍTULO 04</span><h3 class="lnb-h3" style="margin:6px 0;">Trabalho &amp; CNPJs</h3><p class="lnb-body" style="font-size:11.2px;">Profissionalização das fazendas via RAIS/CAGED e abertura de empresas rurais.</p></div>
        </div>
        <div class="lnb-cream-card" style="display:flex;justify-content:space-between;align-items:center;gap:12px;">
          <div><strong style="font-size:12px;display:block;">Acesso ForecasTO integrado</strong><span style="font-size:10.8px;color:#475569;">Ao longo desta edição você encontrará 3 insights exclusivos (Início, Meio e Fim) para assinantes.</span></div>
          <span class="lnb-btn-pill" style="white-space:nowrap;">3 ganchos</span>
        </div>
      </div>
      ${renderFooter("ZOOM", 2, total)}
    </section>`);

    // Pág 3: Visão Territorial Dark (Mapa do Tocantins + Grandes Números)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">PANORAMA GERAL · O ESTADO EM PERSPECTIVA</span>
        <h2 class="lnb-h2">A espinha dorsal da Ferrovia Norte-Sul redesenhou a geografia agrícola</h2>
        <div class="lnb-dark-card lnb-dark-card--soft" style="display:grid;grid-template-columns:1.05fr 0.95fr;gap:10px;align-items:center;">
          ${svgTocantinsMap()}
          <div style="display:flex;flex-direction:column;gap:11px;">
            <div><span class="lnb-kicker">ÁREA COLHIDA</span><div class="lnb-kpi-big" style="font-size:28px;">2,38 mi ha</div></div>
            <div><span class="lnb-kicker" style="color:#22d3ee;">PEVS TOTAL</span><div class="lnb-kpi-big" style="font-size:28px;color:#22d3ee;">R$ 183 mi</div></div>
            <div><span class="lnb-kicker">EMPREGO RURAL</span><div class="lnb-kpi-big" style="font-size:28px;color:#fff;">44,8 mil</div></div>
          </div>
        </div>
        <p class="lnb-body">Os dados municipais revelam um fenômeno claro: municípios antes restritos à pecuária extensiva passaram a combinar integração lavoura-pecuária com infraestrutura logística ferroviária e armazéns regionais.</p>
      </div>
      ${renderFooter("ZOOM", 3, total)}
    </section>`);

    // Pág 4: [MOMENTO BORRADO 1 — INÍCIO] Dinâmica Estrutural + Comentário do Analista Inline!
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 01 · LAVOURAS &amp; USO DA TERRA</span><span class="lnb-chapter-pill">PAM / IBGE</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <h2 class="lnb-h2">Produtividade por hectare superou o avanço horizontal da fronteira</h2>
        <p class="lnb-body">Nos últimos cinco ciclos anuais, a expansão do valor bruto da produção agrícola tocantinense ocorreu com crescimento de rendimento físico mais rápido do que a abertura de novas áreas, sinalizando maturação agronômica.</p>
        <div class="lnb-light-card">
          <span class="lnb-kicker" style="display:block;margin-bottom:6px;">VALOR DA PRODUÇÃO AGRÍCOLA MUNICIPAL (R$ BILHÕES)</span>
          ${svgLineChart([
            { cat: "2020", val: 7.8, lbl: "7,8 bi" },
            { cat: "2021", val: 10.6, lbl: "10,6 bi" },
            { cat: "2022", val: 12.9, lbl: "12,9 bi" },
            { cat: "2023", val: 13.7, lbl: "13,7 bi" },
            { cat: "2024", val: 14.4, lbl: "14,4 bi" },
            { cat: "2025", val: 15.07, lbl: "15,07 bi" }
          ], false)}
        </div>
        ${renderAnalystBox({
          serie: "ZOOM",
          layoutId: meta.id,
          who: "Lorenzo Costa · Economia Agropecuária",
          hook: "Ao cruzar os números da PAM com o estoque de crédito fundiário, identificamos uma mudança silenciosa nos 15 principais municípios: a valorização da terra já exige um segundo ciclo produtivo por ano para...",
          secretFull: "remunerar o capital imobilizado acima de 6,8% ao ano, o que explica a aceleração dos arrendamentos mistos e a concentração de novos armazéns em apenas três microrregiões estratégicas."
        }, opts)}
      </div>
      ${renderFooter("ZOOM", 4, total)}
    </section>`);

    // Pág 5: Soja & Concentração Municipal
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 01 · POLOS DE GRÃOS</span><span class="lnb-chapter-pill">TOP MUNICÍPIOS</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <div class="lnb-photo-wrap" style="height:165px;"><img src="${esc(photoUrl("soja", opts))}" alt="" class="lnb-photo"/></div>
        <h2 class="lnb-h2" style="font-size:20px;">Três municípios respondem por quase um terço da safra estadual</h2>
        ${renderRestrictedRanking({
          serie: "ZOOM",
          layoutId: meta.id,
          kicker: "RANKING MUNICIPAL DA PRODUÇÃO AGRÍCOLA (VBP)",
          colVal: "VBP Est.",
          colShare: "Fatia TO",
          visibleRows: [
            { pos: "1º", name: "Campos Lindos", val: "R$ 1,92 bi", share: "12,7%" },
            { pos: "2º", name: "Porto Nacional", val: "R$ 1,41 bi", share: "9,4%" }
          ],
          secretRows: [
            { pos: "3º", name: "Pedro Afonso", val: "R$ 1,18 bi", share: "7,8%" },
            { pos: "4º", name: "Formoso do Araguaia", val: "R$ 0,89 bi", share: "5,9%" },
            { pos: "5º", name: "Mateiros", val: "R$ 0,74 bi", share: "4,9%" }
          ]
        }, opts)}
        <div class="lnb-explain-box"><strong>Leitura regional:</strong> Enquanto o Leste (Campos Lindos / Mateiros) lidera em escala extensiva de grãos, o Centro-Oeste destaca-se pela irrigação e integração.</div>
      </div>
      ${renderFooter("ZOOM", 5, total)}
    </section>`);

    // Pág 6: Arroz Irrigado & Formoso do Araguaia
    p.push(`
    <section class="lnb-page lnb-page--sand" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 01 · IRRIGAÇÃO ESTRATÉGICA</span><span class="lnb-chapter-pill">CINTURÃO DO ARROZ</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <span class="lnb-kicker">SUBIRRIGAÇÃO &amp; SEGURANÇA HÍDRICA</span>
        <h2 class="lnb-h2">Arroz irrigado posiciona o Sudoeste como polo de alta estabilidade</h2>
        <div class="lnb-grid-2">
          <div class="lnb-dark-card"><span class="lnb-kicker">VOLUME ESTADUAL</span><div class="lnb-kpi-big" style="font-size:29px;margin:4px 0;">645 mil t</div><span class="lnb-kpi-sub">Referência nacional em várzeas sistematizadas</span></div>
          <div class="lnb-light-card"><span class="lnb-kicker">DUPLA SAFRA</span><strong style="display:block;font-family:var(--lnb-serif);font-size:21px;margin:4px 0;">Arroz + Soja</strong><span class="lnb-body" style="font-size:11px;">Rotação na entressafra otimiza pivôs e canais já amortizados.</span></div>
        </div>
        <div class="lnb-quote-card">“A área sistematizada do Vale do Araguaia reduz o risco climático de quebra e atrai agroindústrias beneficiadoras próximas à origem.”</div>
        <p class="lnb-body">Essa estabilidade explica por que produtores do eixo Lagoa da Confusão–Formoso apresentam menor volatilidade de inadimplência histórica no crédito rural de investimento.</p>
      </div>
      ${renderFooter("ZOOM", 6, total)}
    </section>`);

    // Pág 7: Cadeia de Valor (Do Campo ao Porto)
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 01 · ECONOMIA DA CADEIA</span><span class="lnb-chapter-pill">VALOR ADICIONADO</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <h2 class="lnb-h2">Onde fica o valor gerado pela safra tocantinense?</h2>
        <p class="lnb-body">Nem toda riqueza gerada na porteira permanece nos municípios produtores. A presença de armazéns, esmagadoras e terminais ferroviários altera radicalmente o multiplicador de renda local.</p>
        <div class="lnb-chain-flow">
          <div class="lnb-chain-step"><small>Elo 01</small><strong>Campo</strong><span>Produção primária e insumos</span></div>
          <div class="lnb-chain-step"><small>Elo 02</small><strong>Silo</strong><span>Secagem e arbitragem</span></div>
          <div class="lnb-chain-step"><small>Elo 03</small><strong>Fábrica</strong><span>Farelo, óleo e ração</span></div>
          <div class="lnb-chain-step"><small>Elo 04</small><strong>Ferrovia</strong><span>Escoamento ao porto</span></div>
        </div>
        <div class="lnb-photo-wrap" style="height:175px;"><img src="${esc(photoUrl("logistica", opts))}" alt="Logística de grãos" class="lnb-photo"/></div>
        <div class="lnb-explain-box"><strong>Impacto municipal:</strong> Cidades com capacidade estática de armazenagem retêm o ISS dos serviços e adiam a venda da saca para os meses de melhor prêmio.</div>
      </div>
      ${renderFooter("ZOOM", 7, total)}
    </section>`);

    // Pág 8: Capítulo 02 — Pecuária Bovina (PPM)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 02 · PECUÁRIA MUNICIPAL (PPM)</span><span class="lnb-chapter-pill">11,53 MI CABEÇAS</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <div class="lnb-hero-split">
          <div>
            <span class="lnb-kicker">EFETIVO BOVINO</span>
            <p class="lnb-kpi-big" style="font-size:38px;">11,53 mi</p>
            <div class="lnb-kpi-unit">cabeças nos 139 municípios</div>
          </div>
          <div>
            ${svgDarkBarChart([
              { cat: "2019", val: 8.9, lbl: "8,9 mi", win: false },
              { cat: "2022", val: 10.6, lbl: "10,6 mi", win: false },
              { cat: "2025", val: 11.53, lbl: "11,53 mi", win: true }
            ])}
          </div>
        </div>
        <div class="lnb-photo-wrap" style="height:185px;"><img src="${esc(photoUrl("ppm", opts))}" alt="" class="lnb-photo"/></div>
        <p class="lnb-body">Mais relevante que o tamanho do rebanho é a queda da idade média de abate. A suplementação estratégica e o confinamento com grãos locais aceleraram o giro de capital da fazenda.</p>
      </div>
      ${renderFooter("ZOOM", 8, total)}
    </section>`);

    // Pág 9: Proteína Diversificada (Leite, Suínos, Aves, Pescado)
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 02 · OUTRAS CADEIAS ANIMAIS</span><span class="lnb-chapter-pill">DIVERSIFICAÇÃO</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <h2 class="lnb-h2">Lácteos, avicultura e piscicultura formam o cinturão de renda contínua</h2>
        <div class="lnb-photo-wrap" style="height:175px;"><img src="${esc(photoUrl("proteina", opts))}" alt="" class="lnb-photo"/></div>
        <div class="lnb-light-card">
          ${svgHBarChart([
            { label: "Bovinos (rebanho)", val: 100, txt: "11,53 mi cab.", highlight: true },
            { label: "Galináceos", val: 62, txt: "5,42 mi cab.", highlight: false },
            { label: "Leite (produção)", val: 48, txt: "462 mi litros", highlight: false },
            { label: "Suínos", val: 28, txt: "418 mil cab.", highlight: false }
          ], false)}
        </div>
        <p class="lnb-body">A expansão da produção de milho e farelo dentro do Tocantins cria a base de custo para que cadeias intensivas em ração cresçam no entorno das rodovias BR-153 e TO-050.</p>
      </div>
      ${renderFooter("ZOOM", 9, total)}
    </section>`);

    // Pág 10: [MOMENTO BORRADO 2 — MEIO] Previsão Estatística ForecasTO inline sobre Pecuária!
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 02 · CICLO PECUÁRIO &amp; TENDÊNCIA</span><span class="lnb-chapter-pill">ForecasTO INTEGRADO</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <h2 class="lnb-h2">Retenção de fêmeas e giro do rebanho apontam nova fase do ciclo</h2>
        <p class="lnb-body">Quando o preço do bezerro reage, o pecuarista retém matrizes e reduz o abate momentâneo de vacas, enxugando a oferta futura. Nossa série histórica mostra o patamar atual até 2026 — abaixo está a projeção para os próximos 4 anos.</p>
        ${renderForecastoBox({
          serie: "ZOOM",
          layoutId: meta.id,
          title: "Efetivo Bovino Projetado no Tocantins (milhões de cabeças)",
          horizon: "2027–2030",
          blurType: "bars",
          hist: [
            { cat: "2022", val: 10.6, lbl: "10,6" },
            { cat: "2023", val: 10.9, lbl: "10,9" },
            { cat: "2024", val: 11.2, lbl: "11,2" },
            { cat: "2025", val: 11.4, lbl: "11,4" },
            { cat: "2026", val: 11.53, lbl: "11,5 mi" }
          ],
          future: [
            { cat: "2027", base: 11.85, hi50: 12.05, lo50: 11.65, hi95: 12.30, lo95: 11.40, lblBase: "11,9" },
            { cat: "2028", base: 12.18, hi50: 12.42, lo50: 11.90, hi95: 12.75, lo95: 11.55, lblBase: "12,2" },
            { cat: "2029", base: 12.50, hi50: 12.80, lo50: 12.18, hi95: 13.20, lo95: 11.78, lblBase: "12,5" },
            { cat: "2030", base: 12.80, hi50: 13.15, lo50: 12.42, hi95: 13.65, lo95: 12.00, lblBase: "12,8 mi", lblOpt: "13,7", lblPess: "12,0" }
          ],
          explain: "Exclusivo assinantes: projeção de rebanho e taxa de desfrute para frigoríficos e crédito."
        }, opts)}
      </div>
      ${renderFooter("ZOOM", 10, total)}
    </section>`);

    // Pág 11: Capítulo 03 — Silvicultura & Extrativismo (PEVS)
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 03 · SILVICULTURA &amp; EXTRATIVISMO</span><span class="lnb-chapter-pill">PEVS / IBGE</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <div class="lnb-photo-wrap" style="height:175px;"><img src="${esc(photoUrl("silvi", opts))}" alt="" class="lnb-photo"/></div>
        <h2 class="lnb-h2">Florestas plantadas de eucalipto puxam R$ 183 milhões na PEVS</h2>
        <p class="lnb-body">A demanda por biomassa energética (secagem de grãos e indústrias) e madeira tratada elevou os plantios comerciais no Bico do Papagaio e no Centro-Norte, convivendo com o extrativismo de babaçu e pequi.</p>
        <div class="lnb-compare-cols">
          <div class="lnb-compare-col"><span class="lnb-kicker">SILVICULTURA</span><strong style="display:block;font-family:var(--lnb-serif);font-size:21px;margin:4px 0;">R$ 149 mi</strong><span class="lnb-body" style="font-size:10.8px;">Madeira em tora, lenha energética e carvão vegetal de origem plantada.</span></div>
          <div class="lnb-compare-col"><span class="lnb-kicker">EXTRATIVISMO</span><strong style="display:block;font-family:var(--lnb-serif);font-size:21px;color:var(--lnb-gold-deep);margin:4px 0;">R$ 34 mi</strong><span class="lnb-body" style="font-size:10.8px;">Amêndoa de babaçu, pequi e frutos nativos geram renda comunitária.</span></div>
        </div>
      </div>
      ${renderFooter("ZOOM", 11, total)}
    </section>`);

    // Pág 12: Comércio Exterior Estrutural
    p.push(`
    <section class="lnb-page lnb-page--sand" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 03 · INSERÇÃO GLOBAL</span><span class="lnb-chapter-pill">COMEX ANUAL</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <div class="lnb-photo-wrap" style="height:170px;"><img src="${esc(photoUrl("comex", opts))}" alt="" class="lnb-photo"/></div>
        <h2 class="lnb-h2">Complexo soja e carne bovina dominam o fluxo externo estadual</h2>
        <div class="lnb-light-card">
          ${svgHBarChart([
            { label: "Soja em grão", val: 72, txt: "72,1%", highlight: true },
            { label: "Carnes bovinas", val: 16, txt: "16,4%", highlight: false },
            { label: "Milho & farelo", val: 6.7, txt: "6,7%", highlight: false },
            { label: "Demais setores", val: 4.8, txt: "4,8%", highlight: false }
          ], false)}
        </div>
        <div class="lnb-explain-box"><strong>Vulnerabilidade monitorada:</strong> Alta concentração em dois complexos exige atenção constante aos mercados da Ásia e Oriente Médio e à taxa de câmbio.</div>
      </div>
      ${renderFooter("ZOOM", 12, total)}
    </section>`);

    // Pág 13: Capítulo 04 — Mercado de Trabalho Formal (RAIS/CAGED)
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 04 · TRABALHO &amp; CAPITAL HUMANO</span><span class="lnb-chapter-pill">RAIS / CAGED AGRO</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <div class="lnb-photo-wrap" style="height:185px;"><img src="${esc(photoUrl("emprego", opts))}" alt="" class="lnb-photo"/></div>
        <h2 class="lnb-h2">Mecanização troca braçal por operador qualificado com carteira assinada</h2>
        <p class="lnb-lead">O estoque de vínculos formais na agropecuária avança com remuneração média crescente nas funções de agricultura de precisão, manutenção de frotas e gestão de confinamento.</p>
        <div class="lnb-grid-2">
          <div class="lnb-cream-card"><span class="lnb-kicker">ESTOQUE FORMAL</span><strong style="display:block;font-family:var(--lnb-serif);font-size:22px;">44,8 mil</strong><span style="font-size:10.5px;color:#475569;">Vínculos ativos na Seção A (CNAE)</span></div>
          <div class="lnb-cream-card"><span class="lnb-kicker">FORMALIZAÇÃO</span><strong style="display:block;font-family:var(--lnb-serif);font-size:22px;color:var(--lnb-gold-deep);">+18,4%</strong><span style="font-size:10.5px;color:#475569;">Crescimento acumulado em 5 anos</span></div>
        </div>
      </div>
      ${renderFooter("ZOOM", 13, total)}
    </section>`);

    // Pág 14: Demografia Empresarial Rural (CNPJs Agro)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-chapter-strip"><span>CAP. 04 · EMPRESARIALIZAÇÃO DO CAMPO</span><span class="lnb-chapter-pill">CNPJs RURAIS</span></div>
      <div class="lnb-inner" style="padding-top:16px;">
        <div class="lnb-photo-wrap" style="height:175px;"><img src="${esc(photoUrl("empresas", opts))}" alt="" class="lnb-photo"/></div>
        <h2 class="lnb-h2">Abertura líquida de CNPJs de serviços agropecuários dispara</h2>
        <p class="lnb-body">Além das fazendas constituídas como pessoa jurídica para governança sucessória e acesso a crédito corporativo, crescem rapidamente empresas de drones agrícolas, assistência técnica, transporte especializado e consultoria ambiental.</p>
        <div class="lnb-dark-card lnb-dark-card--soft" style="display:flex;justify-content:space-between;align-items:center;">
          <div><span class="lnb-kicker" style="color:#22d3ee;">DINÂMICA EMPRESARIAL</span><strong style="display:block;font-family:var(--lnb-serif);font-size:22px;margin-top:3px;">Serviços &amp; Holdings Rurais</strong></div>
          <span style="font-family:var(--lnb-serif);font-size:26px;font-weight:800;color:#e5b34c;">+24%</span>
        </div>
      </div>
      ${renderFooter("ZOOM", 14, total)}
    </section>`);

    // Pág 15: Síntese Comparativa da Década
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">BALANÇO ESTRUTURAL · 2016 VS. 2026</span>
        <h2 class="lnb-h2">Em dez anos, o Tocantins mudou de patamar produtivo</h2>
        <div class="lnb-compare-cols">
          <div class="lnb-compare-col">
            <span class="lnb-kicker">HÁ UMA DÉCADA (2016)</span>
            <p style="font-family:var(--lnb-serif);font-size:23px;font-weight:800;margin:6px 0;color:#64748b;">4,34 mi t</p>
            <p class="lnb-body" style="font-size:11px;">Safra estadual de grãos com forte peso extensivo e logística incipiente.</p>
          </div>
          <div class="lnb-compare-col" style="border-color:var(--lnb-gold);background:#faf6ed;">
            <span class="lnb-kicker">HOJE (2026)</span>
            <p style="font-family:var(--lnb-serif);font-size:23px;font-weight:800;margin:6px 0;color:var(--lnb-navy);">9,23 mi t</p>
            <p class="lnb-body" style="font-size:11px;">Mais de 2× a escala, com ferrovia, safrinha consolidada e 95% de pauta agroexportadora.</p>
          </div>
        </div>
        <div class="lnb-light-card">
          <span class="lnb-kicker">LIÇÃO PARA INVESTIDORES</span>
          <p class="lnb-body" style="margin-top:5px;">Os ganhos fáceis de abertura de área já passaram; a próxima onda de rentabilidade virá de armazenagem, irrigação, genética bovina e gestão financeira profissional.</p>
        </div>
      </div>
      ${renderFooter("ZOOM", 15, total)}
    </section>`);

    // Pág 16: [MOMENTO BORRADO 3 — FINAL] Combo Analista + ForecasTO no Fechamento!
    p.push(`
    <section class="lnb-page" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-inner" style="gap:11px;">
        <span class="lnb-kicker">FECHAMENTO ESTRATÉGICO · PRÓXIMA DÉCADA</span>
        <h2 class="lnb-h2" style="font-size:20px;">Onde estarão os próximos R$ 4 bilhões de valor rural até 2030?</h2>
        ${renderAnalystBox({
          serie: "ZOOM",
          layoutId: meta.id,
          who: "Tarcisio Iago · Análise Regional",
          hook: "Ao consolidar os 139 municípios, fica claro que a fronteira não cresce mais de forma uniforme. Três microrregiões concentram a maior elasticidade de retorno para novos projetos agroindustriais...",
          secretFull: "com destaque para o entorno imediato dos terminais ferroviários de Porto Nacional e Colinas, onde o ganho logístico compensa o preço mais alto da terra."
        }, opts)}
        ${renderForecastoBox({
          serie: "ZOOM",
          layoutId: meta.id,
          title: "Safra Combinada (Soja + Milho + Arroz) — Tocantins (mi t)",
          horizon: "2027–2030",
          blurType: "cone",
          hist: [
            { cat: "2022", val: 6.4, lbl: "6,4" },
            { cat: "2023", val: 7.2, lbl: "7,2" },
            { cat: "2024", val: 7.9, lbl: "7,9" },
            { cat: "2025", val: 8.6, lbl: "8,6" },
            { cat: "2026", val: 9.23, lbl: "9,2 mi t" }
          ],
          future: [
            { cat: "2027", base: 9.75, hi50: 10.1, lo50: 9.4, hi95: 10.6, lo95: 8.9, lblBase: "9,8" },
            { cat: "2028", base: 10.30, hi50: 10.8, lo50: 9.8, hi95: 11.4, lo95: 9.2, lblBase: "10,3" },
            { cat: "2029", base: 10.85, hi50: 11.4, lo50: 10.2, hi95: 12.1, lo95: 9.5, lblBase: "10,9" },
            { cat: "2030", base: 11.40, hi50: 12.1, lo50: 10.6, hi95: 12.9, lo95: 9.8, lblBase: "11,4 mi", lblOpt: "12,9", lblPess: "9,8" }
          ],
          explain: "Previsão estatística ForecasTO disponível integralmente no Boletim FORECAST."
        }, opts)}
      </div>
      ${renderFooter("ZOOM", 16, total)}
    </section>`);

    // Pág 17: Grandes Números + Metodologia Limpa (igual pág 12 do guia)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="ZOOM" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">SÍNTESE NUMÉRICA &amp; FONTES</span>
        <h2 class="lnb-h2">O retrato do Tocantins em 6 marcos</h2>
        <div class="lnb-grid-2">
          <div class="lnb-dark-card lnb-dark-card--soft"><div class="lnb-kpi-big" style="font-size:26px;">R$ 15,07 bi</div><div class="lnb-kpi-sub">Valor bruto das lavouras (PAM)</div></div>
          <div class="lnb-dark-card lnb-dark-card--soft"><div class="lnb-kpi-big" style="font-size:26px;color:#22d3ee;">11,53 mi</div><div class="lnb-kpi-sub">Efetivo bovino estadual (PPM)</div></div>
          <div class="lnb-dark-card lnb-dark-card--soft"><div class="lnb-kpi-big" style="font-size:26px;color:#fff;">R$ 183 mi</div><div class="lnb-kpi-sub">Silvicultura e extrativismo (PEVS)</div></div>
          <div class="lnb-dark-card lnb-dark-card--soft"><div class="lnb-kpi-big" style="font-size:26px;">95,2%</div><div class="lnb-kpi-sub">Participação agro nas exportações</div></div>
          <div class="lnb-dark-card lnb-dark-card--soft"><div class="lnb-kpi-big" style="font-size:26px;color:#fff;">44,8 mil</div><div class="lnb-kpi-sub">Empregos formais rurais (RAIS)</div></div>
          <div class="lnb-dark-card lnb-dark-card--soft"><div class="lnb-kpi-big" style="font-size:26px;color:#22d3ee;">139</div><div class="lnb-kpi-sub">Municípios monitorados</div></div>
        </div>
        <div class="lnb-explain-box"><strong>Como lemos o território:</strong> Cruzamos exclusivamente estatísticas oficiais (IBGE, MDIC, MTE e Receita Federal), padronizando séries em reais correntes e toneladas métricas.</div>
      </div>
      ${renderFooter("ZOOM", 17, total)}
    </section>`);

    // Pág 18: Contracapa
    p.push(renderBackCover({
      serie: "ZOOM",
      layoutId: meta.id,
      totalPages: total,
      nextKicker: "PRÓXIMO PASSO PARA ANALISTAS",
      nextText: "Boletim FORECAST (ForecasTO): todas as projeções 2027–2030 abertas para assinantes."
    }, opts));

    return p.join("\n");
  }

  // ============================================================================
  // PROTÓTIPO COMPLETO FORECAST — ForecasTO (14 PÁGINAS · 100% ASSINANTES · ZERO BORRÕES)
  // ============================================================================
  function buildForecastPrototypeHtml(layoutId, opts) {
    const meta = CATALOG_30.find(x => x.id === (layoutId || "FC01")) || CATALOG_30[20];
    const total = 14;
    const p = [];

    // Pág 1: Capa Executiva ForecasTO
    p.push(renderCover({
      title: "ForecasTO · Cenários & Projeções 2027–2030",
      subtitle: "Boletim exclusivo para assinantes: todas as projeções estatísticas, bandas de incerteza (50%/80%/95%) e leitura prática para analistas de financiamento e projetistas.",
      totalPages: total
    }, meta, opts));

    // Pág 2: Matriz Executiva Consolidada (100% aberta!)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="FORECAST" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker" style="color:#22d3ee;">PAINEL CONSOLIDADO · EDIÇÃO INTEGRAL ASSINANTE</span>
        <h2 class="lnb-h2">Todas as projeções ForecasTO em uma página-chave (2026 → 2030)</h2>
        <p class="lnb-body">Nenhum borrão, nenhuma omissão: esta edição reúne os modelos preditivos completos do Lastro Norte para apoiar pareceres de crédito, viabilidade agrícola e alocação de capital.</p>
        <div class="lnb-dark-card lnb-dark-card--soft">
          <table class="lnb-mini-table">
            <thead><tr><th>Variável ForecasTO</th><th class="num">2026</th><th class="num">Base 2030</th><th class="num">Otimista</th><th class="num">Pessimista</th></tr></thead>
            <tbody>
              <tr><td>Exportações Agro (US$ bi)</td><td class="num">3,12</td><td class="num" style="color:#e5b34c;">3,68</td><td class="num" style="color:#4ade80;">4,25</td><td class="num" style="color:#f87171;">3,08</td></tr>
              <tr><td>Safra de Soja (mi t)</td><td class="num">5,09</td><td class="num" style="color:#e5b34c;">6,45</td><td class="num" style="color:#4ade80;">7,20</td><td class="num" style="color:#f87171;">5,52</td></tr>
              <tr><td>Milho 2ª Safra (mi t)</td><td class="num">2,33</td><td class="num" style="color:#e5b34c;">3,52</td><td class="num" style="color:#4ade80;">4,08</td><td class="num" style="color:#f87171;">2,84</td></tr>
              <tr><td>Arroz em Casca (mil t)</td><td class="num">645</td><td class="num" style="color:#e5b34c;">790</td><td class="num" style="color:#4ade80;">860</td><td class="num" style="color:#f87171;">690</td></tr>
              <tr><td>Rebanho Bovino (mi cab.)</td><td class="num">11,5</td><td class="num" style="color:#e5b34c;">12,8</td><td class="num" style="color:#4ade80;">13,7</td><td class="num" style="color:#f87171;">12,0</td></tr>
              <tr><td>Empregos Formais (mil)</td><td class="num">44,8</td><td class="num" style="color:#e5b34c;">54,2</td><td class="num" style="color:#4ade80;">59,0</td><td class="num" style="color:#f87171;">47,5</td></tr>
            </tbody>
          </table>
        </div>
        <div class="lnb-explain-box"><strong>Como ler os cenários:</strong> A coluna <em>Base</em> reflete a trajetória mediana (CAGR histórico + elasticidade de preços); as faixas extremas delimitam o intervalo de 95% de confiança.</div>
      </div>
      ${renderFooter("FORECAST · ForecasTO", 2, total)}
    </section>`);

    // Helper para gerar páginas ricas ForecasTO (sem censura!)
    function forecastVarPage(pageNum, numBadge, title, kicker, lead, hist, fut, scenarios, creditNote) {
      return `
      <section class="lnb-page ${pageNum % 2 === 1 ? "" : "lnb-page--dark"}" data-serie="FORECAST" data-layout="${meta.id}">
        <div class="lnb-chapter-strip"><span>ForecasTO · MODELO ${numBadge}</span><span class="lnb-chapter-pill">✓ ACESSO ASSINANTE</span></div>
        <div class="lnb-inner" style="padding-top:16px;">
          <span class="lnb-kicker">${esc(kicker)}</span>
          <h2 class="lnb-h2" style="font-size:20.5px;">${esc(title)}</h2>
          <p class="lnb-body">${esc(lead)}</p>
          <div class="lnb-dark-card ${pageNum % 2 === 0 ? "lnb-dark-card--soft" : ""}" style="padding:14px 16px;">
            ${svgForecastoFanChart(hist, fut, { height: 162 })}
          </div>
          <div class="lnb-scenario-pills">
            <div class="lnb-scenario-card lnb-scenario-card--pess" style="${pageNum % 2 === 1 ? "background:#fef2f2;color:#0f2537;border-color:#fca5a5;" : ""}"><small>Pessimista</small><strong style="color:#dc2626;">${esc(scenarios.pess.v)}</strong><span>${esc(scenarios.pess.d)}</span></div>
            <div class="lnb-scenario-card lnb-scenario-card--base" style="${pageNum % 2 === 1 ? "background:#eff6ff;color:#0f2537;border-color:#93c5fd;" : ""}"><small>Referência</small><strong style="color:${pageNum % 2 === 1 ? "#0f2537" : "#e5b34c"};">${esc(scenarios.base.v)}</strong><span>${esc(scenarios.base.d)}</span></div>
            <div class="lnb-scenario-card lnb-scenario-card--opt" style="${pageNum % 2 === 1 ? "background:#f0fdf4;color:#0f2537;border-color:#86efac;" : ""}"><small>Otimista</small><strong style="color:#16a34a;">${esc(scenarios.opt.v)}</strong><span>${esc(scenarios.opt.d)}</span></div>
          </div>
          <div class="lnb-explain-box"><strong>Implicação para Crédito &amp; Projetos:</strong> ${esc(creditNote)}</div>
        </div>
        ${renderFooter("FORECAST · ForecasTO", pageNum, total)}
      </section>`;
    }

    // Páginas 3 a 10: 8 Variáveis Principais ForecasTO!
    p.push(forecastVarPage(3, "01", "Exportações agropecuárias caminham para US$ 3,68 bilhões em 2030", "COMÉRCIO EXTERIOR · DIVISAS",
      "A expansão do escoamento pelo Arco Norte e a consolidação da carne bovina sustentam ritmo médio de 6,2% ao ano no cenário base.",
      [{ cat: "2023", val: 2.48, lbl: "2,48" }, { cat: "2024", val: 2.74, lbl: "2,74" }, { cat: "2025", val: 2.91, lbl: "2,91" }, { cat: "2026", val: 3.12, lbl: "3,12 bi" }],
      [
        { cat: "2027", base: 3.28, hi50: 3.40, lo50: 3.16, hi95: 3.55, lo95: 3.01, lblBase: "3,28" },
        { cat: "2028", base: 3.43, hi50: 3.60, lo50: 3.25, hi95: 3.82, lo95: 3.02, lblBase: "3,43" },
        { cat: "2029", base: 3.56, hi50: 3.79, lo50: 3.32, hi95: 4.04, lo95: 3.05, lblBase: "3,56" },
        { cat: "2030", base: 3.68, hi50: 3.96, lo50: 3.39, hi95: 4.25, lo95: 3.08, lblBase: "3,68 bi", lblOpt: "4,25", lblPess: "3,08" }
      ],
      { pess: { v: "US$ 3,08 bi", d: "Queda em CBOT + dólar baixo" }, base: { v: "US$ 3,68 bi", d: "Tendência base ARIMA/ETS" }, opt: { v: "US$ 4,25 bi", d: "Prêmio portuário favorável" } },
      "Projetos atrelados a dólar mantêm folga cambial, mas fluxos de caixa devem ser estressados ao cenário de US$ 3,08 bi para evitar alavancagem excessiva."
    ));

    p.push(forecastVarPage(4, "02", "Soja tocantinense projeta atingir 6,45 milhões de toneladas até 2030", "LAVOURAS · CARRO-CHEFE",
      "A conversão gradual de pastagens de baixa lotação continua adicionando área limpa, acompanhada de ganho médio anual de produtividade.",
      [{ cat: "2023", val: 4.35, lbl: "4,35" }, { cat: "2024", val: 4.65, lbl: "4,65" }, { cat: "2025", val: 4.88, lbl: "4,88" }, { cat: "2026", val: 5.09, lbl: "5,09 mi" }],
      [
        { cat: "2027", base: 5.42, hi50: 5.60, lo50: 5.24, hi95: 5.82, lo95: 5.02, lblBase: "5,42" },
        { cat: "2028", base: 5.76, hi50: 6.00, lo50: 5.50, hi95: 6.28, lo95: 5.18, lblBase: "5,76" },
        { cat: "2029", base: 6.10, hi50: 6.38, lo50: 5.78, hi95: 6.72, lo95: 5.36, lblBase: "6,10" },
        { cat: "2030", base: 6.45, hi50: 6.80, lo50: 6.08, hi95: 7.20, lo95: 5.52, lblBase: "6,45 mi", lblOpt: "7,20", lblPess: "5,52" }
      ],
      { pess: { v: "5,52 mi t", d: "Veranico prolongado (El Niño)" }, base: { v: "6,45 mi t", d: "61 sc/ha médios até 2030" }, opt: { v: "7,20 mi t", d: "Adoção plena de biotecnologia" } },
      "Para análise de investimento em armazéns, o déficit estático se agrava acima de 5,8 mi t, tornando projetos de silos de alta prioridade."
    ));

    p.push(forecastVarPage(5, "03", "Milho 2ª safra acelera mais rápido que a soja e mira 3,52 milhões de t", "ROTAÇÃO & RAÇÃO",
      "A maior precisão de plantio após soja precoce impulsiona a safrinha e reduz o custo interno de proteína animal e etanol de milho.",
      [{ cat: "2023", val: 1.75, lbl: "1,75" }, { cat: "2024", val: 1.96, lbl: "1,96" }, { cat: "2025", val: 2.18, lbl: "2,18" }, { cat: "2026", val: 2.33, lbl: "2,33 mi" }],
      [
        { cat: "2027", base: 2.62, hi50: 2.75, lo50: 2.48, hi95: 2.90, lo95: 2.30, lblBase: "2,62" },
        { cat: "2028", base: 2.92, hi50: 3.09, lo50: 2.74, hi95: 3.30, lo95: 2.48, lblBase: "2,92" },
        { cat: "2029", base: 3.22, hi50: 3.44, lo50: 2.98, hi95: 3.68, lo95: 2.66, lblBase: "3,22" },
        { cat: "2030", base: 3.52, hi50: 3.78, lo50: 3.22, hi95: 4.08, lo95: 2.84, lblBase: "3,52 mi", lblOpt: "4,08", lblPess: "2,84" }
      ],
      { pess: { v: "2,84 mi t", d: "Atraso na janela de plantio" }, base: { v: "3,52 mi t", d: "Crescimento +10,8% a.a." }, opt: { v: "4,08 mi t", d: "Expansão agroindustrial" } },
      "Projetistas de granjas e confinamentos podem contar com oferta estrutural crescente de milho no eixo central do Estado."
    ));

    p.push(forecastVarPage(6, "04", "Arroz irrigado mantém estabilidade estrutural em torno de 790 mil t", "VÁRZEAS SISTEMATIZADAS",
      "Com restrição física a novas várzeas, o avanço do arroz ocorre via genética e eficiência de bombeamento no Sudoeste.",
      [{ cat: "2023", val: 615, lbl: "615" }, { cat: "2024", val: 628, lbl: "628" }, { cat: "2025", val: 636, lbl: "636" }, { cat: "2026", val: 645, lbl: "645 mil" }],
      [
        { cat: "2027", base: 682, hi50: 702, lo50: 662, hi95: 725, lo95: 640, lblBase: "682" },
        { cat: "2028", base: 718, hi50: 745, lo50: 690, hi95: 775, lo95: 658, lblBase: "718" },
        { cat: "2029", base: 754, hi50: 786, lo50: 720, hi95: 820, lo95: 675, lblBase: "754" },
        { cat: "2030", base: 790, hi50: 825, lo50: 748, hi95: 860, lo95: 690, lblBase: "790 mil", lblOpt: "860", lblPess: "690" }
      ],
      { pess: { v: "690 mil t", d: "Custo elétrico elevado" }, base: { v: "790 mil t", d: "Baixa variância produtiva" }, opt: { v: "860 mil t", d: "Reforma de canais + energia solar" } },
      "Menor banda de incerteza entre todas as lavouras: excelente perfil de risco para garantias em operações bancárias de longo prazo."
    ));

    p.push(forecastVarPage(7, "05", "Rebanho bovino projeta 12,8 milhões de cabeças com maior taxa de desfrute", "PECUÁRIA DE CORTE",
      "Melhoria genética e intensificação a pasto elevam simultaneamente o estoque e o peso médio de carcaça abatida.",
      [{ cat: "2023", val: 10.9, lbl: "10,9" }, { cat: "2024", val: 11.2, lbl: "11,2" }, { cat: "2025", val: 11.4, lbl: "11,4" }, { cat: "2026", val: 11.53, lbl: "11,5 mi" }],
      [
        { cat: "2027", base: 11.85, hi50: 12.05, lo50: 11.65, hi95: 12.30, lo95: 11.40, lblBase: "11,9" },
        { cat: "2028", base: 12.18, hi50: 12.42, lo50: 11.90, hi95: 12.75, lo95: 11.55, lblBase: "12,2" },
        { cat: "2029", base: 12.50, hi50: 12.80, lo50: 12.18, hi95: 13.20, lo95: 11.78, lblBase: "12,5" },
        { cat: "2030", base: 12.80, hi50: 13.15, lo50: 12.42, hi95: 13.65, lo95: 12.00, lblBase: "12,8 mi", lblOpt: "13,7", lblPess: "12,0" }
      ],
      { pess: { v: "12,0 mi cab.", d: "Descarte intenso de matrizes" }, base: { v: "12,8 mi cab.", d: "Crescimento +2,6% a.a." }, opt: { v: "13,7 mi cab.", d: "Novas plantas habilitadas China/UE" } },
      "Projetos de pecuária intensiva em pasto adubado mostram retorno superior à expansão puramente extensiva de terras."
    ));

    p.push(forecastVarPage(8, "06", "Relação de troca Fertilizante/Soja e Câmbio para 2027–2030", "CÂMBIO & MARGEM",
      "A trajetória projetada da taxa de câmbio mantém competitividade ao exportador, mas exige trava parcial de insumos dolarizados.",
      [{ cat: "2023", val: 5.00, lbl: "5,00" }, { cat: "2024", val: 5.39, lbl: "5,39" }, { cat: "2025", val: 5.65, lbl: "5,65" }, { cat: "2026", val: 5.58, lbl: "R$ 5,58" }],
      [
        { cat: "2027", base: 5.62, hi50: 5.78, lo50: 5.45, hi95: 5.98, lo95: 5.20, lblBase: "5,62" },
        { cat: "2028", base: 5.68, hi50: 5.88, lo50: 5.48, hi95: 6.12, lo95: 5.18, lblBase: "5,68" },
        { cat: "2029", base: 5.74, hi50: 5.96, lo50: 5.50, hi95: 6.24, lo95: 5.15, lblBase: "5,74" },
        { cat: "2030", base: 5.80, hi50: 6.04, lo50: 5.54, hi95: 6.35, lo95: 5.15, lblBase: "R$ 5,80", lblOpt: "6,35", lblPess: "5,15" }
      ],
      { pess: { v: "R$ 5,15", d: "Apreciação do Real com fluxo" }, base: { v: "R$ 5,80", d: "Trajetória suave de paridade" }, opt: { v: "R$ 6,35", d: "Prêmio de receita em R$" } },
      "Não financie 100% em reais com receita descasada sem travar pelo menos 40% da compra de fertilizantes em janela favorável."
    ));

    p.push(forecastVarPage(9, "07", "Empregos formais e CNPJs rurais aceleram com a agroindustrialização", "EMPREGO & EMPRESAS",
      "Formalização no campo acompanha o ganho de complexidade gerencial e abertura de prestadores tecnológicos especializados.",
      [{ cat: "2023", val: 38.4, lbl: "38,4" }, { cat: "2024", val: 40.9, lbl: "40,9" }, { cat: "2025", val: 43.1, lbl: "43,1" }, { cat: "2026", val: 44.8, lbl: "44,8 mil" }],
      [
        { cat: "2027", base: 47.1, hi50: 48.2, lo50: 46.0, hi95: 49.5, lo95: 44.8, lblBase: "47,1" },
        { cat: "2028", base: 49.4, hi50: 50.8, lo50: 48.0, hi95: 52.6, lo95: 45.6, lblBase: "49,4" },
        { cat: "2029", base: 51.8, hi50: 53.5, lo50: 50.0, hi95: 55.8, lo95: 46.5, lblBase: "51,8" },
        { cat: "2030", base: 54.2, hi50: 56.2, lo50: 51.8, hi95: 59.0, lo95: 47.5, lblBase: "54,2 mil", lblOpt: "59,0", lblPess: "47,5" }
      ],
      { pess: { v: "47,5 mil", d: "Estagnação de investimentos" }, base: { v: "54,2 mil", d: "+9,4 mil novas vagas formais" }, opt: { v: "59,0 mil", d: "Novas plantas esmagadoras" } },
      "Escassez de mão de obra técnica é o gargalo operacional nº 1: projetos devem orçar habitação e treinamento rural."
    ));

    p.push(forecastVarPage(10, "08", "Consolidação Grãos (Soja + Milho + Arroz) ultrapassa 11,4 milhões de t", "SAFRA TOTAL PROJETADA",
      "O volume combinado reforça o papel estratégico do Tocantins como polo de originação rápida para exportação no MATOPIBA.",
      [{ cat: "2023", val: 7.2, lbl: "7,2" }, { cat: "2024", val: 7.9, lbl: "7,9" }, { cat: "2025", val: 8.6, lbl: "8,6" }, { cat: "2026", val: 9.23, lbl: "9,2 mi" }],
      [
        { cat: "2027", base: 9.75, hi50: 10.1, lo50: 9.4, hi95: 10.6, lo95: 8.9, lblBase: "9,8" },
        { cat: "2028", base: 10.3, hi50: 10.8, lo50: 9.8, hi95: 11.4, lo95: 9.2, lblBase: "10,3" },
        { cat: "2029", base: 10.85, hi50: 11.4, lo50: 10.2, hi95: 12.1, lo95: 9.5, lblBase: "10,9" },
        { cat: "2030", base: 11.4, hi50: 12.1, lo50: 10.6, hi95: 12.9, lo95: 9.8, lblBase: "11,4 mi", lblOpt: "12,9", lblPess: "9,8" }
      ],
      { pess: { v: "9,8 mi t", d: "Choque climático severo" }, base: { v: "11,4 mi t", d: "+2,17 mi t adicionadas" }, opt: { v: "12,9 mi t", d: "Expansão plena em pastagens" } },
      "Infraestrutura de escoamento e armazenagem precisará crescer ao menos 24% nos próximos quatro anos para acompanhar o volume."
    ));

    // Pág 11: Bússola de Sensibilidade (Fatores de Risco)
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="FORECAST" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker" style="color:#22d3ee;">BÚSSOLA DE SENSIBILIDADE ForecasTO</span>
        <h2 class="lnb-h2">O que mais altera nossas projeções até 2030?</h2>
        <p class="lnb-body">Ranqueamos os cinco choques externos com maior capacidade de deslocar a receita agropecuária estadual da trajetória Base para as bordas Otimista ou Pessimista.</p>
        <div class="lnb-dark-card lnb-dark-card--soft" style="display:flex;flex-direction:column;gap:13px;">
          <div class="lnb-sens-row"><span>Preço CBOT Soja</span><div class="lnb-sens-track"><div class="lnb-sens-fill" style="width:92%;"></div></div><span style="text-align:right;color:#e5b34c;">Crítico</span></div>
          <div class="lnb-sens-row"><span>Regime de Chuvas</span><div class="lnb-sens-track"><div class="lnb-sens-fill" style="width:85%;"></div></div><span style="text-align:right;color:#e5b34c;">Muito Alto</span></div>
          <div class="lnb-sens-row"><span>Taxa de Câmbio R$/US$</span><div class="lnb-sens-track"><div class="lnb-sens-fill" style="width:76%;"></div></div><span style="text-align:right;color:#22d3ee;">Alto</span></div>
          <div class="lnb-sens-row"><span>Frete Ferrovia/Porto</span><div class="lnb-sens-track"><div class="lnb-sens-fill" style="width:64%;"></div></div><span style="text-align:right;color:#22d3ee;">Moderado</span></div>
          <div class="lnb-sens-row"><span>Custo Fertilizantes</span><div class="lnb-sens-track"><div class="lnb-sens-fill" style="width:58%;"></div></div><span style="text-align:right;color:#cbd5e1;">Moderado</span></div>
        </div>
        <div class="lnb-explain-box"><strong>Dica de stress-test:</strong> Se você estrutura um projeto de investimento de 5 a 8 anos, teste sempre a capacidade de pagamento combinando <em>Soja -12% + Real valorizado</em>.</div>
      </div>
      ${renderFooter("FORECAST · ForecasTO", 11, total)}
    </section>`);

    // Pág 12: Linha do Tempo Executiva 2026 -> 2030
    p.push(`
    <section class="lnb-page lnb-page--dark" data-serie="FORECAST" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">CRONOGRAMA ESTRATÉGICO ForecasTO</span>
        <h2 class="lnb-h2">Marcos esperados ano a ano até 2030</h2>
        <div class="lnb-timeline" style="margin-top:6px;">
          <div class="lnb-timeline-node"><small class="lnb-kicker" style="color:#22d3ee;">2027 · CONSOLIDAÇÃO</small><p class="lnb-body" style="font-size:11.5px;margin-top:3px;">Exportações superam US$ 3,28 bi com maior capilaridade de armazenagem regional.</p></div>
          <div class="lnb-timeline-node"><small class="lnb-kicker" style="color:#e5b34c;">2028 · VIRADA NA SAFRINHA</small><p class="lnb-body" style="font-size:11.5px;margin-top:3px;">Milho 2ª safra aproxima-se de 3 mi t e impulsiona processamento local de proteína.</p></div>
          <div class="lnb-timeline-node"><small class="lnb-kicker" style="color:#22d3ee;">2029 · INTEGRAÇÃO PLENA</small><p class="lnb-body" style="font-size:11.5px;margin-top:3px;">Rebanho bovino atinge 12,5 mi de cabeças com abate mais precoce.</p></div>
          <div class="lnb-timeline-node"><small class="lnb-kicker" style="color:#4ade80;">2030 · NOVO PATAMAR</small><p class="lnb-body" style="font-size:11.5px;margin-top:3px;">Safra combinada alcança 11,4 mi t e formalização rural passa de 54 mil postos.</p></div>
        </div>
      </div>
      ${renderFooter("FORECAST · ForecasTO", 12, total)}
    </section>`);

    // Pág 13: Guia de Uso para Analistas de Financiamento & Projetistas
    p.push(`
    <section class="lnb-page" data-serie="FORECAST" data-layout="${meta.id}">
      <div class="lnb-inner">
        <span class="lnb-kicker">APLICAÇÃO PRÁTICA · BANCOS, COOPERATIVAS &amp; PROJETISTAS</span>
        <h2 class="lnb-h2">Como transformar os cenários ForecasTO em pareceres mais seguros</h2>
        <div class="lnb-light-card">
          <strong style="display:block;font-family:var(--lnb-serif);font-size:16px;color:var(--lnb-navy);margin-bottom:4px;">1. Para Analistas de Crédito Rural</strong>
          <p class="lnb-body" style="font-size:11.5px;">Utilize o limite inferior da banda de 80%/95% (Cenário Pessimista) para dimensionar a folga de fluxo de caixa e evitar renegociações em anos de El Niño.</p>
        </div>
        <div class="lnb-light-card">
          <strong style="display:block;font-family:var(--lnb-serif);font-size:16px;color:var(--lnb-navy);margin-bottom:4px;">2. Para Projetistas &amp; Consultorias</strong>
          <p class="lnb-body" style="font-size:11.5px;">Apoie a taxa interna de retorno (TIR) do projeto no Cenário de Referência, fundamentando premissas de produtividade com metodologia estatística auditável.</p>
        </div>
        <div class="lnb-cream-card">
          <strong style="display:block;font-family:var(--lnb-serif);font-size:16px;color:var(--lnb-gold-deep);margin-bottom:4px;">3. Nota Metodológica Resumida</strong>
          <p class="lnb-body" style="font-size:11px;">Combinação de séries temporais ARIMA/ETS ajustadas por choques externos de commodities (CBOT/CME), câmbio real e dinâmica histórica municipal do Tocantins.</p>
        </div>
      </div>
      ${renderFooter("FORECAST · ForecasTO", 13, total)}
    </section>`);

    // Pág 14: Contracapa Assinante
    p.push(renderBackCover({
      serie: "FORECAST",
      layoutId: meta.id,
      totalPages: total,
      nextKicker: "EXCLUSIVO PARA ASSINANTES LASTRO NORTE",
      nextText: "Atualização trimestral ForecasTO a cada nova revisão de safra e balança comercial."
    }, Object.assign({}, opts, { mode: "full" })));

    return p.join("\n");
  }

  // ============================================================================
  // GERADOR DE LÂMINAS SIGNATURE PARA O CATÁLOGO DOS 30 LAYOUTS (4 PÁGS POR LAYOUT)
  // Garante variação visual real entre F01..F10, Z01..Z10 e FC01..FC10!
  // ============================================================================
  function renderCatalogLayoutPages(layoutId, opts) {
    const meta = CATALOG_30.find(x => x.id === layoutId);
    if (!meta) return "";
    const serie = meta.serie;
    const total = 4;
    const pages = [];

    // Pág 1: Capa exclusiva de acordo com meta.coverType
    pages.push(renderCover({
      edicao: `${meta.id} · ${serie}`,
      teaserTag: `${serie} · LAYOUT ${meta.id} — ${meta.nome.toUpperCase()}`,
      hookQuestion: serie === "FLASH"
        ? "Como condensar safra, abate e câmbio em 4 minutos sem fatigar o leitor?"
        : "Como transformar dados dos 139 municípios em história clara e visual?",
      ctaText: "Ver prévia da página →",
      readTime: serie === "FLASH" ? "Edição curta (7–9 págs)" : "Dossiê (16–22 págs)",
      title: meta.nome,
      subtitle: meta.sub,
      focusKicker: `PERSONALIDADE VISUAL · ${meta.tag.toUpperCase()}`,
      focusHeadline: serie === "FORECAST"
        ? "100% Assinantes · Cones ForecasTO completos"
        : (serie === "ZOOM" ? "Inclui 3 ganchos borrados (Início · Meio · Fim)" : "Inclui Analista + ForecasTO borrados no final"),
      dateStr: "Sistema Editorial Lastro Norte",
      photo: serie === "ZOOM" ? "silvi" : "soja",
      totalPages: total
    }, meta, opts));

    // Pág 2: Composição Visual Distinta por Arquitetura de Layout!
    const photoKey = {
      F02: "soja", F06: "gado", F09: "empresas",
      Z01: "cerrado", Z03: "logistica", Z05: "silvi", Z07: "emprego",
      FC05: "comex", FC09: "porto"
    }[layoutId] || "logistica";

    let bodyP2 = "";
    if (meta.coverType === "thermo" || meta.coverType === "pocket") {
      bodyP2 = `
        <div class="lnb-thermo-bar">
          <div class="lnb-thermo-item"><small>Soja</small><strong>▲ 5,08 mi t</strong></div>
          <div class="lnb-thermo-item warn"><small>Arroba</small><strong>● Firme</strong></div>
          <div class="lnb-thermo-item"><small>Export</small><strong>▲ +8,1%</strong></div>
        </div>
        <div class="lnb-pocket-card">
          <span class="lnb-kicker">CARD DE BOLSO · LEITURA EM 20 SEGUNDOS</span>
          <h3 class="lnb-h3" style="margin:5px 0;">Produção sobe sem pressionar desmatamento</h3>
          <p class="lnb-body">Uso de pastagens degradadas eleva a eficiência do solo e reduz a volatilidade de custos.</p>
        </div>
        <div class="lnb-explain-box"><strong>Diferencial do layout ${meta.id}:</strong> blocos curtos, zero parágrafos longos, foco em leitura por celular.</div>`;
    } else if (meta.coverType === "showcase" || meta.coverType === "compare") {
      bodyP2 = `
        <div class="lnb-showcase-pair">
          <div class="lnb-photo-wrap" style="height:175px;"><img src="${esc(photoUrl(photoKey, opts))}" alt="" class="lnb-photo"/></div>
          <div class="lnb-dark-card" style="display:flex;flex-direction:column;justify-content:center;">
            <span class="lnb-kicker">DESTAQUE</span>
            <div class="lnb-kpi-big" style="font-size:32px;margin:4px 0;">+12,4%</div>
            <div class="lnb-kpi-sub">Crescimento anual composto nos polos exportadores</div>
          </div>
        </div>
        <div class="lnb-compare-cols">
          <div class="lnb-compare-col"><small class="lnb-kicker">POLO LESTE</small><strong>Campos Lindos</strong><p class="lnb-body" style="font-size:10.5px;">Escala graneleira extensiva</p></div>
          <div class="lnb-compare-col"><small class="lnb-kicker">POLO CENTRO</small><strong>Porto Nacional</strong><p class="lnb-body" style="font-size:10.5px;">Hub ferroviário + armazéns</p></div>
        </div>`;
    } else if (meta.coverType === "chain") {
      bodyP2 = `
        <div class="lnb-chain-flow">
          <div class="lnb-chain-step"><small>01</small><strong>Campo</strong><span>Grão</span></div>
          <div class="lnb-chain-step"><small>02</small><strong>Silo</strong><span>Armazém</span></div>
          <div class="lnb-chain-step"><small>03</small><strong>Indústria</strong><span>Farelo</span></div>
          <div class="lnb-chain-step"><small>04</small><strong>Porto</strong><span>Divisas</span></div>
        </div>
        <div class="lnb-photo-wrap" style="height:190px;"><img src="${esc(photoUrl("porto", opts))}" alt="" class="lnb-photo"/></div>
        <div class="lnb-explain-box"><strong>Fluxo visual ${meta.id}:</strong> o leitor compreende a cadeia inteira antes de olhar qualquer número detalhado.</div>`;
    } else if (meta.coverType === "editorial") {
      bodyP2 = `
        <div class="lnb-quote-card">“Mais do que colher recordes, a grande mudança estrutural do Tocantins está na retenção de margem via armazenagem e proteína animal.”</div>
        <div class="lnb-light-card">
          <span class="lnb-kicker">LEITURA DA REDAÇÃO</span>
          <p class="lnb-body" style="margin-top:5px;">Este layout valoriza a assinatura dos economistas do Lastro Norte e prepara organicamente o clique na caixa do Analista.</p>
        </div>`;
    } else if (serie === "FORECAST") {
      bodyP2 = `
        <div class="lnb-dark-card lnb-dark-card--soft">
          <span class="lnb-kicker" style="color:#22d3ee;">VISUALIZAÇÃO ForecasTO (100% ABERTA)</span>
          ${svgForecastoFanChart(
            [{ cat: "2024", val: 4.65, lbl: "4,65" }, { cat: "2025", val: 4.88, lbl: "4,88" }, { cat: "2026", val: 5.09, lbl: "5,09" }],
            [
              { cat: "2027", base: 5.42, hi50: 5.60, lo50: 5.24, hi95: 5.82, lo95: 5.02, lblBase: "5,42" },
              { cat: "2028", base: 5.76, hi50: 6.00, lo50: 5.50, hi95: 6.28, lo95: 5.18, lblBase: "5,76" },
              { cat: "2030", base: 6.45, hi50: 6.80, lo50: 6.08, hi95: 7.20, lo95: 5.52, lblBase: "6,45 mi", lblOpt: "7,20", lblPess: "5,52" }
            ],
            { height: 155 }
          )}
        </div>
        <div class="lnb-sens-row" style="color:var(--lnb-navy);"><span>Elasticidade CBOT</span><div class="lnb-sens-track" style="background:#cbd5e1;"><div class="lnb-sens-fill" style="width:88%;"></div></div><span>Alta</span></div>`;
    } else {
      bodyP2 = `
        <div class="lnb-dark-card">
          <div class="lnb-hero-split">
            <div><p class="lnb-kpi-big" style="font-size:34px;">95,2%</p><div class="lnb-kpi-unit">Agro na pauta exportadora</div></div>
            <div>${svgDarkBarChart([{ cat: "2024", val: 2.74, lbl: "2,74", win: false }, { cat: "2025", val: 2.91, lbl: "2,91", win: false }, { cat: "2026", val: 3.12, lbl: "3,12", win: true }], { height: 128 })}</div>
          </div>
        </div>
        <div class="lnb-photo-wrap" style="height:175px;"><img src="${esc(photoUrl(photoKey, opts))}" alt="" class="lnb-photo"/></div>`;
    }

    const isDarkP2 = (meta.coverType === "scorecard" || meta.coverType === "darklux" || meta.coverType === "compass" || meta.coverType === "timeline");
    pages.push(`
    <section class="lnb-page ${isDarkP2 ? "lnb-page--dark" : ""}" data-serie="${serie}" data-layout="${meta.id}">
      ${meta.coverType === "tabs" ? `<div class="lnb-tabs-bar"><span class="lnb-tab-chip active">01 Lavouras</span><span class="lnb-tab-chip">02 Pecuária</span><span class="lnb-tab-chip">03 PEVS</span><span class="lnb-tab-chip">04 Emprego</span></div>` : ""}
      <div class="lnb-inner" style="${meta.coverType === "tabs" ? "padding-top:16px;" : ""}">
        <span class="lnb-kicker">${esc(meta.id)} · LÂMINA PRINCIPAL DE CONTEÚDO</span>
        <h2 class="lnb-h2" style="font-size:20px;">${esc(meta.nome)}</h2>
        ${bodyP2}
      </div>
      ${renderFooter(serie, 2, total)}
    </section>`);

    // Pág 3: Demonstração do recurso de Assinantes específico da série!
    if (serie === "FORECAST") {
      pages.push(`
      <section class="lnb-page lnb-page--dark" data-serie="FORECAST" data-layout="${meta.id}">
        <div class="lnb-inner">
          <span class="lnb-kicker" style="color:#22d3ee;">PRODUTO ASSINANTES · ZERO BORRÕES</span>
          <h2 class="lnb-h2">Tríade de Cenários &amp; Aplicação para Crédito Rural</h2>
          <div class="lnb-scenario-pills">
            <div class="lnb-scenario-card lnb-scenario-card--pess"><small>Pessimista</small><strong style="color:#f87171;">US$ 3,08 bi</strong><span>Estresse de margem</span></div>
            <div class="lnb-scenario-card lnb-scenario-card--base"><small>Base</small><strong style="color:#e5b34c;">US$ 3,68 bi</strong><span>Referência central</span></div>
            <div class="lnb-scenario-card lnb-scenario-card--opt"><small>Otimista</small><strong style="color:#4ade80;">US$ 4,25 bi</strong><span>Upside de demanda</span></div>
          </div>
          <div class="lnb-dark-card lnb-dark-card--soft">
            <span class="lnb-kicker">LEITURA PARA PROJETISTAS</span>
            <p class="lnb-body" style="margin-top:6px;">No boletim FORECAST completo, todas as previsões <strong>ForecasTO</strong> vêm desbloqueadas para embasar análises de financiamento e investimentos plurianuais.</p>
          </div>
          <div class="lnb-explain-box"><strong>Sem censura interna:</strong> como este produto só é entregue a assinantes, não há borrões — foco integral em precisão e clareza.</div>
        </div>
        ${renderFooter(serie, 3, total)}
      </section>`);
    } else {
      pages.push(`
      <section class="lnb-page" data-serie="${serie}" data-layout="${meta.id}">
        <div class="lnb-inner" style="gap:10px;">
          <span class="lnb-kicker">${serie === "ZOOM" ? "RECURSO INLINE (INÍCIO · MEIO · FIM)" : "FECHAMENTO COM DUPLA CONVERSÃO"}</span>
          <h2 class="lnb-h2" style="font-size:19px;">Continuidade editorial que desperta desejo de assinatura</h2>
          ${renderAnalystBox({
            serie: serie,
            layoutId: meta.id,
            who: "Lorenzo Costa & Tarcisio Iago",
            hook: "Os números agregados mostram avanço sólido, porém os indicadores municipais revelam uma mudança de margem que exige atenção imediata...",
            secretFull: "nos polos sem armazenagem própria, onde a compressão do frete já altera o ponto de equilíbrio da próxima safra."
          }, opts)}
          ${renderForecastoBox({
            serie: serie,
            layoutId: meta.id,
            title: "Projeção ForecasTO vinculada ao tema da página",
            blurType: (parseInt(meta.id.replace(/\D/g, ""), 10) % 2 === 0) ? "bars" : "cone",
            hist: [
              { cat: "2023", val: 2.48, lbl: "2,48" },
              { cat: "2024", val: 2.74, lbl: "2,74" },
              { cat: "2025", val: 2.91, lbl: "2,91" },
              { cat: "2026", val: 3.12, lbl: "3,12 bi" }
            ],
            future: [
              { cat: "2027", base: 3.28, hi50: 3.40, lo50: 3.16, hi95: 3.55, lo95: 3.01, lblBase: "3,28" },
              { cat: "2028", base: 3.43, hi50: 3.60, lo50: 3.25, hi95: 3.82, lo95: 3.02, lblBase: "3,43" },
              { cat: "2030", base: 3.68, hi50: 3.96, lo50: 3.39, hi95: 4.25, lo95: 3.08, lblBase: "3,68 bi", lblOpt: "4,25", lblPess: "3,08" }
            ],
            explain: (opts && opts.mode === "full")
              ? "Bandas probabilísticas de 50% e 95% totalmente liberadas na edição assinante."
              : "Clique leva diretamente à área de assinantes Lastro Norte."
          }, opts)}
        </div>
        ${renderFooter(serie, 3, total)}
      </section>`);
    }

    // Pág 4: Contracapa
    pages.push(renderBackCover({
      serie: serie,
      layoutId: meta.id,
      totalPages: total,
      nextKicker: `LAYOUT ${meta.id} PRONTO PARA ALTERNÂNCIA`,
      nextText: `${meta.nome} — preparado para compilar versões Gratuita e Assinante.`
    }, opts));

    return pages.join("\n");
  }

  // ============================================================================
  // NOVOS GRÁFICOS SVG DE ALTA PRECISÃO PARA DADOS REAIS DOS 7 BOLETINS FLASH
  // ============================================================================

  // 1. LSPA: Curva Mensal Ano Vigente (sólida) vs Ano-Safra Anterior (tracejada)
  function svgDualYearChart(serieObj, dark, heightPx) {
    const curr = (serieObj && serieObj.curr) || [];
    const prev = (serieObj && serieObj.prev) || [];
    const w = 466, h = heightPx || 175;
    const padL = 8, padR = 54, padT = 16, padB = 18;
    const allV = curr.map(x => x.val).concat(prev.map(x => x.val)).filter(v => v !== null && v !== undefined && !isNaN(v));
    if (allV.length === 0) return `<div style="font-size:11px;color:#64748b;padding:24px;text-align:center;">Sem série mensal disponível.</div>`;
    let minV = Math.min.apply(null, allV), maxV = Math.max.apply(null, allV);
    if (minV === maxV) { minV *= 0.92; maxV *= 1.08; } else { const d = (maxV - minV) * 0.16; minV = Math.max(0, minV - d); maxV += d; }
    const span = Math.max(maxV - minV, 0.001);
    const nSlots = Math.max(12, curr.length, prev.length);
    const toX = mIdx => padL + (mIdx / Math.max(1, nSlots - 1)) * (w - padL - padR);
    const toY = val => h - padB - ((val - minV) / span) * (h - padT - padB);

    const prevC = prev.map(p => ({ x: toX((p.mes || 1) - 1), y: toY(p.val), lbl: p.lbl, cat: p.cat }));
    const currC = curr.map(p => ({ x: toX((p.mes || 1) - 1), y: toY(p.val), lbl: p.lbl, cat: p.cat }));

    const prevD = prevC.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const currD = currC.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const areaD = currC.length > 1
      ? `${currD} L${currC[currC.length - 1].x.toFixed(1)} ${h - padB} L${currC[0].x.toFixed(1)} ${h - padB} Z`
      : "";

    const colCurr = dark ? "#22d3ee" : "#0b3948";
    const colPrev = dark ? "rgba(255,255,255,0.42)" : "#94a3b8";
    const colTxt  = dark ? "#cbd5e1" : "#475569";
    const lastC = currC[currC.length - 1];
    const lastP = prevC[prevC.length - 1];

    const mLabels = ["jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez"];
    let xTicks = "";
    for (let i = 0; i < 12; i++) {
      if (i % 2 === 0 || i === 11) {
        xTicks += `<text x="${toX(i).toFixed(1)}" y="${h - 5}" text-anchor="middle" fill="${colTxt}" font-size="8.2" font-weight="700">${mLabels[i]}</text>`;
      }
    }

    return `
      <svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">
        <line x1="${padL}" y1="${h - padB}" x2="${w - padR}" y2="${h - padB}" stroke="${dark ? "rgba(255,255,255,0.18)" : "#cbd5e1"}" stroke-width="1"/>
        <line x1="${padL}" y1="${padT + 14}" x2="${w - padR}" y2="${padT + 14}" stroke="${dark ? "rgba(255,255,255,0.08)" : "#edf0f4"}" stroke-dasharray="3 3"/>
        <rect x="${padL}" y="2" width="12" height="3" rx="1.5" fill="${colCurr}"/>
        <text x="${padL + 16}" y="7" fill="${colCurr}" font-size="8.2" font-weight="800">Safra ${esc(serieObj.currYear)}</text>
        <line x1="${padL + 78}" y1="3.5" x2="${padL + 92}" y2="3.5" stroke="${colPrev}" stroke-width="2" stroke-dasharray="3 2"/>
        <text x="${padL + 96}" y="7" fill="${colTxt}" font-size="8.2" font-weight="700">Safra ${esc(serieObj.prevYear)} (anterior)</text>
        ${areaD ? `<path d="${areaD}" fill="${dark ? "rgba(34,211,238,0.12)" : "rgba(11,57,72,0.08)"}"/>` : ""}
        ${prevD ? `<path d="${prevD}" fill="none" stroke="${colPrev}" stroke-width="1.9" stroke-dasharray="4 3"/>` : ""}
        ${currD ? `<path d="${currD}" fill="none" stroke="${colCurr}" stroke-width="2.6" stroke-linecap="round"/>` : ""}
        ${currC.map(c => `<circle cx="${c.x.toFixed(1)}" cy="${c.y.toFixed(1)}" r="2.5" fill="${colCurr}"/>`).join("")}
        ${lastP ? `<text x="${(lastP.x + 5).toFixed(1)}" y="${(lastP.y + 3).toFixed(1)}" fill="${colTxt}" font-size="8.2" font-weight="700">${esc(lastP.lbl)}</text>` : ""}
        ${lastC ? `<circle cx="${lastC.x.toFixed(1)}" cy="${lastC.y.toFixed(1)}" r="4.5" fill="#e5b34c" stroke="#091926" stroke-width="1.3"/>
                   <text x="${(lastC.x + 6).toFixed(1)}" y="${(lastC.y - 4).toFixed(1)}" fill="${dark ? "#e5b34c" : "#0f2537"}" font-size="9.6" font-weight="800">${esc(lastC.lbl)}</text>` : ""}
        ${xTicks}
      </svg>`;
  }

  // 2. Série de 8 Trimestres ou 12 Meses (com suporte opcional a 2ª série val2, legenda topo, negativos e rótulos duplos sem sobreposição)
  function svgSeriesCleanChart(pts, dark, opts) {
    const h = (opts && opts.height) || 175;
    const isDual = pts.some(p => p.val2 !== undefined && p.val2 !== null);
    const showBothLabels = isDual && Boolean(opts && opts.showBothLabels);
    const hasLegend = isDual && opts && (opts.legend1 || opts.legend2);
    const w = 466, padL = 16, padR = showBothLabels ? 46 : 40, padT = hasLegend ? 26 : 22, padB = 22;
    const vals = [];
    pts.forEach(p => {
      if (p.val !== null && p.val !== undefined && !isNaN(p.val)) vals.push(p.val);
      if (isDual && p.val2 !== null && p.val2 !== undefined && !isNaN(p.val2)) vals.push(p.val2);
    });
    if (vals.length === 0) return `<div style="font-size:10.5px;color:#64748b;padding:24px;text-align:center;">Série sob sigilo estatístico ('X') neste recorte.</div>`;
    let minV = Math.min.apply(null, vals), maxV = Math.max.apply(null, vals);
    if (minV === maxV) {
      const pad = Math.max(Math.abs(minV) * 0.12, 1);
      minV -= pad; maxV += pad;
    } else {
      const d = (maxV - minV) * (showBothLabels ? 0.28 : 0.22);
      minV = (minV >= 0) ? Math.max(0, minV - d) : (minV - d);
      maxV += d;
    }
    const span = Math.max(maxV - minV, 0.001);
    const toX = i => padL + (i / Math.max(1, pts.length - 1)) * (w - padL - padR);
    const toY = v => h - padB - ((v - minV) / span) * (h - padT - padB);

    const col1 = dark ? "#22d3ee" : "#0b3948";
    const col2 = dark ? "rgba(229,179,76,0.75)" : "#c8942b";
    const colTxt = dark ? "#cbd5e1" : "#475569";
    const colLblSub = dark ? "#94a3b8" : "#475569";
    const colLblSub2 = dark ? "#fbbf24" : "#8b6412";
    const shortVal = s => String(s || "").replace(/\s+(milh[õo]es(?:\s+\w+)?|mil|mi\s*[tL]?|mi\s*dz|dúzias|cabeças|emp\.)$/i, "");
    const minTopY = hasLegend ? 18 : 11;

    let legendHtml = "";
    if (hasLegend) {
      const l1 = String(opts.legend1 || "Série 1");
      const l2 = String(opts.legend2 || "Série 2");
      const x2 = Math.max(padL + 100, padL + 26 + l1.length * 4.9);
      legendHtml = `
        <rect x="${padL}" y="2.5" width="13" height="3.2" rx="1.6" fill="${col1}"/>
        <text x="${padL + 17}" y="7.2" fill="${dark ? "#f8fafc" : "#0f2537"}" font-size="8.2" font-weight="800">${esc(l1)}</text>
        <line x1="${x2}" y1="4.1" x2="${x2 + 15}" y2="4.1" stroke="${col2}" stroke-width="2.1" stroke-dasharray="4 3"/>
        <text x="${x2 + 19}" y="7.2" fill="${colTxt}" font-size="8.1" font-weight="700">${esc(l2)}</text>`;
    }

    // Segmentos contínuos para lidar com lacunas X (null)
    let path1 = "", area1 = "", seg = [];
    pts.forEach((p, i) => {
      if (p.val !== null && p.val !== undefined && !isNaN(p.val)) {
        seg.push({ x: toX(i), y: toY(p.val), lbl: p.lbl, cat: p.cat });
      } else {
        if (seg.length > 0) {
          path1 += seg.map((c, j) => `${j === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ") + " ";
          seg = [];
        }
      }
    });
    if (seg.length > 0) {
      path1 += seg.map((c, j) => `${j === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
      if (seg.length > 1 && !isDual) {
        area1 = `${seg.map((c, j) => `${j === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ")} L${seg[seg.length - 1].x.toFixed(1)} ${h - padB} L${seg[0].x.toFixed(1)} ${h - padB} Z`;
      }
    }

    let path2 = "";
    const validPts2 = [];
    if (isDual) {
      const c2 = pts.map((p, i) => ({ i, x: toX(i), v: p.val2, lbl: p.lbl2 || String(p.val2 || "").replace(".", ",") }))
        .filter(c => c.v !== null && c.v !== undefined && !isNaN(c.v));
      c2.forEach(c => {
        const y = toY(c.v);
        validPts2.push({ i: c.i, x: c.x, y, lbl: c.lbl });
      });
      path2 = validPts2.map((c, j) => `${j === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    }

    let dots = "", xTicks = "", ptLabels = "";
    const validPts = [];
    const tickFontSz = pts.length > 9 ? "6.8" : "7.6";
    pts.forEach((p, i) => {
      const x = toX(i);
      xTicks += `<text x="${x.toFixed(1)}" y="${h - 5}" text-anchor="middle" fill="${colTxt}" font-size="${tickFontSz}" font-weight="700">${esc(p.cat)}</text>`;
      if (p.val !== null && p.val !== undefined && !isNaN(p.val)) {
        const y = toY(p.val);
        validPts.push({ i, x, y, lbl: p.lbl });
        dots += `<circle cx="${x.toFixed(1)}" cy="${y.toFixed(1)}" r="2.6" fill="${col1}"/>`;
      } else {
        dots += `<text x="${x.toFixed(1)}" y="${h - padB - 6}" text-anchor="middle" fill="#94a3b8" font-size="8" font-weight="800">X</text>`;
      }
    });
    if (showBothLabels) {
      validPts2.forEach((c) => {
        dots += `<circle cx="${c.x.toFixed(1)}" cy="${c.y.toFixed(1)}" r="2.4" fill="${col2}" stroke="#ffffff" stroke-width="0.6"/>`;
      });
    }

    const lastValid = validPts.length ? validPts[validPts.length - 1] : null;
    const lastValid2 = validPts2.length ? validPts2[validPts2.length - 1] : null;
    const haloCol = (opts && opts.haloCol) || (dark ? "#091926" : "#faf8f4");

    if (showBothLabels) {
      // Coloca rótulos das duas séries evitando colisões com linhas, pontos e outros rótulos + halo sutil do fundo
      const allSegs = [];
      for (let s = 1; s < validPts.length; s++) {
        if (validPts[s].i === validPts[s - 1].i + 1) {
          allSegs.push({ x1: validPts[s - 1].x, y1: validPts[s - 1].y, x2: validPts[s].x, y2: validPts[s].y });
        }
      }
      for (let s = 1; s < validPts2.length; s++) {
        if (validPts2[s].i === validPts2[s - 1].i + 1) {
          allSegs.push({ x1: validPts2[s - 1].x, y1: validPts2[s - 1].y, x2: validPts2[s].x, y2: validPts2[s].y });
        }
      }
      const ptSegDist = (px, py, sx1, sy1, sx2, sy2) => {
        const dx = sx2 - sx1, dy = sy2 - sy1;
        const len2 = dx * dx + dy * dy;
        const t = len2 > 0 ? Math.max(0, Math.min(1, ((px - sx1) * dx + (py - sy1) * dy) / len2)) : 0;
        const cx = sx1 + t * dx, cy = sy1 + t * dy;
        return Math.hypot(px - cx, py - cy);
      };
      const placed = [];
      const estW = (txt) => Math.max(16, String(txt || "").length * 3.8);
      const tryPlace = (xDot, baseY, preferAbove, txt, yOther, color, anchorPref) => {
        const txtW = estW(txt);
        const yOffs = preferAbove
          ? [-7.5, -13.5, 11.0, 16.5, -18.5]
          : [11.0, 16.5, -7.5, -13.5, 21.5];
        const xOffs = (anchorPref === "start") ? [2, 8] : [0, -7, 7];
        let best = { cx: xDot, cy: baseY + yOffs[0], anchor: anchorPref || "middle", x1: xDot, x2: xDot + txtW, pen: 1e9 };
        for (const xo of xOffs) {
          for (const yo of yOffs) {
            const cx = Math.max(padL + 2, Math.min(w - padR - 4, xDot + xo));
            const anchor = (anchorPref === "start") ? "start" : (xo < 0 ? "end" : (xo > 0 ? "start" : "middle"));
            const x1 = anchor === "start" ? cx : (anchor === "end" ? cx - txtW : cx - txtW / 2);
            const x2 = x1 + txtW;
            const cyRaw = baseY + yo;
            const cy = Math.max(minTopY, Math.min(h - padB - 3, cyRaw));
            const midY = cy - 2.6;
            let pen = Math.abs(xo) * 1.2;
            if (cy !== cyRaw) pen += 30;
            if (Math.abs(cy - baseY) < 5.0) pen += 80;
            if (yOther !== null && Math.abs(cy - yOther) < 9.5) pen += 120;
            // Distância mínima aos segmentos das duas curvas ao longo da largura do rótulo
            const sampleXs = [x1 + 1, (x1 + x2) / 2, x2 - 1];
            let minSegD = 999;
            for (const sx of sampleXs) {
              for (const sg of allSegs) {
                const d = ptSegDist(sx, midY, sg.x1, sg.y1, sg.x2, sg.y2);
                if (d < minSegD) minSegD = d;
              }
            }
            if (minSegD < 5.2) pen += (5.2 - minSegD) * 42;
            for (const bx of placed) {
              if (!(x2 + 2 < bx.x1 || x1 - 2 > bx.x2) && Math.abs(cy - bx.y) < 9.2) {
                pen += 220;
              }
            }
            if (pen < best.pen) {
              best = { cx, cy, anchor, x1, x2, pen };
            }
            if (pen === 0) break;
          }
          if (best.pen === 0) break;
        }
        placed.push({ x1: best.x1, x2: best.x2, y: best.cy });
        ptLabels += `<text x="${best.cx.toFixed(1)}" y="${best.cy.toFixed(1)}" text-anchor="${best.anchor}" fill="${color}" font-size="6.7" font-weight="700" style="paint-order:stroke;stroke:${haloCol};stroke-width:3.2px;stroke-linejoin:round;">${esc(txt)}</text>`;
      };

      const nPts = pts.length;
      for (let i = 0; i < nPts - 1; i++) {
        const p1 = validPts.find(v => v.i === i);
        const p2 = validPts2.find(v => v.i === i);
        const anchor = (i === 0) ? "start" : "middle";
        if (p1 && p2) {
          const p1Above = p1.y <= p2.y;
          if (p1Above) {
            tryPlace(p1.x, p1.y, true, shortVal(p1.lbl), p2.y, colLblSub, anchor);
            tryPlace(p2.x, p2.y, false, shortVal(p2.lbl), p1.y, colLblSub2, anchor);
          } else {
            tryPlace(p2.x, p2.y, true, shortVal(p2.lbl), p1.y, colLblSub2, anchor);
            tryPlace(p1.x, p1.y, false, shortVal(p1.lbl), p2.y, colLblSub, anchor);
          }
        } else if (p1) {
          tryPlace(p1.x, p1.y, true, shortVal(p1.lbl), null, colLblSub, anchor);
        } else if (p2) {
          tryPlace(p2.x, p2.y, false, shortVal(p2.lbl), null, colLblSub2, anchor);
        }
      }
    } else {
      for (let k = 0; k < validPts.length - 1; k++) {
        const p = validPts[k];
        const prev = k > 0 ? validPts[k - 1] : null;
        const next = validPts[k + 1];
        let anchor = (k === 0 && p.i === 0) ? "start" : "middle";
        let lx = p.x;
        let ly = Math.max(minTopY, p.y - 7);
        if (!prev && next) {
          if (next.y < p.y - 2 && p.y + 11.5 <= h - padB - 2) {
            anchor = "start"; lx = p.x + 3; ly = p.y + 11.5;
          } else {
            anchor = "start"; lx = p.x + 3; ly = Math.max(minTopY, p.y - 7);
          }
        } else if (prev && next) {
          const isPeak = (p.y <= prev.y && p.y <= next.y);
          const isValley = (p.y >= prev.y && p.y >= next.y);
          const isMonoFall = (prev.y < p.y - 1 && next.y > p.y - 1);
          const isMonoRise = (prev.y > p.y + 1 && next.y < p.y + 1);
          if (isPeak) {
            ly = Math.max(minTopY, p.y - 7.5); anchor = "middle";
          } else if (isValley && (p.y + 11.5 <= h - padB - 2)) {
            ly = p.y + 11.5; anchor = "middle";
          } else if (isMonoFall) {
            if (p.y + 11.5 <= h - padB - 2) {
              lx = p.x - 4; ly = p.y + 11; anchor = "end";
            } else {
              lx = p.x + 4; ly = Math.max(minTopY, p.y - 6.5); anchor = "start";
            }
          } else if (isMonoRise) {
            lx = p.x - 4; ly = Math.max(minTopY, p.y - 6.5); anchor = "end";
          }
        }
        if (isDual) {
          const ptObj = pts[p.i];
          const y2 = (ptObj && ptObj.val2 !== null && ptObj.val2 !== undefined && !isNaN(ptObj.val2)) ? toY(ptObj.val2) : null;
          if (y2 !== null && Math.abs(ly - y2) < 12.5) {
            if (p.y >= y2 && p.y + 11.5 <= h - padB - 2) {
              ly = p.y + 11.5;
            } else if (p.y < y2 && p.y - 9 >= minTopY) {
              ly = p.y - 8.5;
            }
          }
        }
        ptLabels += `<text x="${lx.toFixed(1)}" y="${ly.toFixed(1)}" text-anchor="${anchor}" fill="${colLblSub}" font-size="7.0" font-weight="600" style="paint-order:stroke;stroke:${haloCol};stroke-width:3px;stroke-linejoin:round;">${esc(shortVal(p.lbl))}</text>`;
      }
    }

    const zeroLineY = (minV < 0 && maxV > 0) ? toY(0) : null;
    let endBadge2 = "";
    let endY1 = lastValid ? lastValid.y + 3 : 0;
    if (showBothLabels && lastValid && lastValid2) {
      let endY2 = lastValid2.y + 3;
      if (Math.abs(endY1 - endY2) < 11) {
        if (lastValid.y <= lastValid2.y) {
          endY1 = Math.max(minTopY, lastValid.y - 2);
          endY2 = Math.min(h - padB - 3, endY1 + 11);
        } else {
          endY2 = Math.max(minTopY, lastValid2.y - 2);
          endY1 = Math.min(h - padB - 3, endY2 + 11);
        }
      }
      endBadge2 = `<circle cx="${lastValid2.x.toFixed(1)}" cy="${lastValid2.y.toFixed(1)}" r="3.4" fill="${col2}" stroke="#ffffff" stroke-width="1"/>
                   <text x="${(lastValid2.x + 6).toFixed(1)}" y="${endY2.toFixed(1)}" fill="${colLblSub2}" font-size="8.4" font-weight="800">${esc(shortVal(lastValid2.lbl))}</text>`;
    }

    return `
      <svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">
        ${legendHtml}
        <line x1="${padL}" y1="${h - padB}" x2="${w - padR}" y2="${h - padB}" stroke="${dark ? "rgba(255,255,255,0.18)" : "#cbd5e1"}" stroke-width="1"/>
        ${zeroLineY !== null ? `<line x1="${padL}" y1="${zeroLineY.toFixed(1)}" x2="${w - padR}" y2="${zeroLineY.toFixed(1)}" stroke="#94a3b8" stroke-width="0.9" stroke-dasharray="3 3"/>` : ""}
        ${area1 ? `<path d="${area1}" fill="${dark ? "rgba(34,211,238,0.12)" : "rgba(11,57,72,0.09)"}"/>` : ""}
        ${path2 ? `<path d="${path2}" fill="none" stroke="${col2}" stroke-width="2" stroke-dasharray="4 3"/>` : ""}
        ${path1 ? `<path d="${path1}" fill="none" stroke="${col1}" stroke-width="2.6" stroke-linecap="round"/>` : ""}
        ${dots}
        ${ptLabels}
        ${endBadge2}
        ${lastValid ? `<circle cx="${lastValid.x.toFixed(1)}" cy="${lastValid.y.toFixed(1)}" r="4.6" fill="#e5b34c" stroke="#091926" stroke-width="1.3"/>
                       <text x="${(lastValid.x + 6).toFixed(1)}" y="${endY1.toFixed(1)}" fill="${dark ? "#e5b34c" : "#0f2537"}" font-size="9.2" font-weight="800">${esc(shortVal(lastValid.lbl))}</text>` : ""}
        ${xTicks}
      </svg>`;
  }

  // 3. CONAB: Progresso Semanal de Safra (Atual vs Safra Passada vs Média 5 Anos)
  function svgProgressoBarras(bars, dark, heightPx) {
    const h = heightPx || 170;
    const w = 456, rowH = Math.floor((h - 24) / Math.max(1, bars.length));
    const tall = h > 205;
    const lblW = 78, barMaxW = 265;
    const colTxt = dark ? "#f8fafc" : "#0f2537";
    const colSub = dark ? "#cbd5e1" : "#64748b";
    let inner = `
      <rect x="${lblW}" y="2" width="10" height="7" rx="2" fill="#0b3948"/>
      <text x="${lblW + 14}" y="9" fill="${colTxt}" font-size="8" font-weight="700">Atual</text>
      <rect x="${lblW + 58}" y="2" width="10" height="7" rx="2" fill="#c8942b"/>
      <text x="${lblW + 72}" y="9" fill="${colTxt}" font-size="8" font-weight="700">Safra Passada</text>
      <rect x="${lblW + 148}" y="2" width="10" height="7" rx="2" fill="#94a3b8"/>
      <text x="${lblW + 162}" y="9" fill="${colTxt}" font-size="8" font-weight="700">Média 5 anos</text>`;

    bars.forEach((b, i) => {
      const y = 24 + i * rowH;
      const wA = Math.max(3, (b.atual / 100) * barMaxW);
      const wP = Math.max(3, (b.pass / 100) * barMaxW);
      const wM = Math.max(3, (b.med5 / 100) * barMaxW);
      const desCol = b.desvio >= 0 ? "#1d6b42" : "#b42b20";
      const desTxt = `${b.desvio > 0 ? "+" : ""}${String(b.desvio).replace(".", ",")} p.p. vs 5a`;
      const b1H = tall ? 11.5 : 9;
      const b2H = tall ? 9 : 7;
      const yP = y + (tall ? 17 : 14);
      const yM = y + (tall ? 28.5 : 23);
      inner += `
        <text x="0" y="${y + (tall ? 22 : 18)}" fill="${colTxt}" font-size="10.2" font-weight="800">${esc(b.label)}</text>
        <rect x="${lblW}" y="${y + 2}" width="${wA.toFixed(1)}" height="${b1H}" rx="3" fill="${dark ? "#22d3ee" : "#0b3948"}"/>
        <text x="${(lblW + wA + 5).toFixed(1)}" y="${y + (tall ? 11.5 : 10)}" fill="${colTxt}" font-size="8.8" font-weight="800">${String(b.atual).replace(".", ",")}%</text>
        <rect x="${lblW}" y="${yP}" width="${wP.toFixed(1)}" height="${b2H}" rx="2.5" fill="#c8942b"/>
        <rect x="${lblW}" y="${yM}" width="${wM.toFixed(1)}" height="${b2H}" rx="2.5" fill="#94a3b8"/>
        <text x="${w - 2}" y="${y + (tall ? 27 : 24)}" text-anchor="end" fill="${desCol}" font-size="8.6" font-weight="800">${esc(desTxt)}</text>`;
    });
    return `<svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">${inner}</svg>`;
  }

  // 4. CONAB: Série de Produtividade + Tendência Linear de Rendimento (LN)
  function svgTrendLineChart(pts, dark, heightPx, opts) {
    const h = heightPx || 170;
    const w = 466, padL = 8, padR = 72, padT = 22, padB = 18;
    const vals = pts.map(p => p.val).concat(pts.map(p => p.trend));
    const minV = Math.min.apply(null, vals) * 0.90;
    const maxV = Math.max.apply(null, vals) * 1.08;
    const span = Math.max(maxV - minV, 1);
    const toX = i => padL + (i / Math.max(1, pts.length - 1)) * (w - padL - padR);
    const toY = v => h - padB - ((v - minV) / span) * (h - padT - padB);
    const cR = pts.map((p, i) => ({ x: toX(i), y: toY(p.val), cat: p.cat, lbl: p.lbl }));
    const cT = pts.map((p, i) => ({ x: toX(i), y: toY(p.trend) }));
    const dR = cR.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const dT = cT.map((c, i) => `${i === 0 ? "M" : "L"}${c.x.toFixed(1)} ${c.y.toFixed(1)}`).join(" ");
    const last = cR[cR.length - 1];
    const colTxt = dark ? "#cbd5e1" : "#475569";
    const l1 = (opts && opts.legend1) || "Observado (kg/ha)";
    const l2 = (opts && opts.legend2) || "Tendência Linear de Rendimento (LN)";
    const x2 = Math.max(padL + 115, padL + 28 + l1.length * 4.8);
    let ticks = "";
    cR.forEach((c, i) => {
      if (i === 0 || i === cR.length - 1 || i === Math.floor(cR.length / 2)) {
        ticks += `<text x="${c.x.toFixed(1)}" y="${h - 5}" text-anchor="middle" fill="${colTxt}" font-size="8.2" font-weight="700">${esc(c.cat)}</text>`;
      }
    });
    return `
      <svg viewBox="0 0 ${w} ${h}" width="100%" height="${h}" style="display:block;">
        <rect x="${padL}" y="2.5" width="13" height="3.2" rx="1.6" fill="${dark ? "#22d3ee" : "#0b3948"}"/>
        <text x="${padL + 17}" y="7.2" fill="${dark ? "#f8fafc" : "#0f2537"}" font-size="8.1" font-weight="800">${esc(l1)}</text>
        <line x1="${x2}" y1="4.1" x2="${x2 + 15}" y2="4.1" stroke="#c8942b" stroke-width="2" stroke-dasharray="4 3"/>
        <text x="${x2 + 19}" y="7.2" fill="#9a6c11" font-size="8.1" font-weight="800">${esc(l2)}</text>
        <path d="${dT}" fill="none" stroke="#c8942b" stroke-width="2.1" stroke-dasharray="5 3"/>
        <path d="${dR}" fill="none" stroke="${dark ? "#22d3ee" : "#0b3948"}" stroke-width="2.6" stroke-linecap="round"/>
        ${cR.map(c => `<circle cx="${c.x.toFixed(1)}" cy="${c.y.toFixed(1)}" r="2.7" fill="${dark ? "#22d3ee" : "#0b3948"}"/>`).join("")}
        <circle cx="${last.x.toFixed(1)}" cy="${last.y.toFixed(1)}" r="4.5" fill="#e5b34c"/>
        <text x="${(last.x + 6).toFixed(1)}" y="${(last.y + 3).toFixed(1)}" fill="${dark ? "#e5b34c" : "#0f2537"}" font-size="9.5" font-weight="800">${esc(last.lbl)} kg/ha</text>
        ${ticks}
      </svg>`;
  }

  // Renderizador despachante de qualquer gráfico do FlashEditionPayload
  function renderFlashChart(ch, dark, heightPx) {
    let svgHtml = "";
    if (ch.serie && ch.serie.curr) {
      svgHtml = svgDualYearChart(ch.serie, dark, heightPx);
    } else if (ch.tipo === "progresso" && ch.bars) {
      svgHtml = svgProgressoBarras(ch.bars, dark, heightPx);
    } else if (ch.tipo === "trend_line" && ch.pts) {
      svgHtml = svgTrendLineChart(ch.pts, dark, heightPx, { legend1: ch.legend1, legend2: ch.legend2 });
    } else if (ch.tipo === "hbar" && ch.items) {
      svgHtml = svgHBarChart(ch.items, dark);
    } else if (ch.pts) {
      svgHtml = svgSeriesCleanChart(ch.pts, dark, { height: heightPx, legend1: ch.legend1, legend2: ch.legend2, showBothLabels: Boolean(ch.showBothLabels) });
    }
    return `
      <div class="lnb-chart-card">
        <h3 class="lnb-chart-title">${esc(ch.titulo)}</h3>
        <div style="flex:1 1 auto;display:flex;align-items:center;">${svgHtml}</div>
        <div class="lnb-source-micro">${esc(ch.source || "")}</div>
      </div>`;
  }

  // Renderizador de Tabela Compacta de Dados
  function renderFlashTable(tbl) {
    if (!tbl || !tbl.rows || tbl.rows.length === 0) return "";
    const cols = tbl.cols || [];
    const thead = `<tr>${cols.map((c, idx) => `<th class="${idx > 0 ? "num" : ""}">${esc(c)}</th>`).join("")}</tr>`;
    const tbody = tbl.rows.map(r => {
      if (r.grupo === "subhead") {
        return `<tr class="grp-subhead"><td colspan="${cols.length}">${esc(r.titulo)}</td></tr>`;
      }
      const grp = r.grupo ? `grp-${r.grupo}` : "";
      const vals = Object.keys(r).filter(k => k !== "grupo").map(k => r[k]).filter(v => v !== null && v !== undefined);
      return `<tr class="${esc(grp)}">${vals.map((v, idx) => `<td class="${idx > 0 ? "num" : ""}">${esc(v)}</td>`).join("")}</tr>`;
    }).join("");
    return `
      <div class="lnb-table-card">
        <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:5px;">
          <h3 class="lnb-chart-title" style="margin:0;">${esc(tbl.titulo)}</h3>
        </div>
        <table class="lnb-data-table">
          <thead>${thead}</thead>
          <tbody>${tbody}</tbody>
        </table>
        <div class="lnb-source-micro">${esc(tbl.source || "")}</div>
      </div>`;
  }

  // Renderizador de KPI Card (com suporte a QoQ/MoM Dessazonalizado vs Bruto)
  function renderFlashKpiCard(k, layoutMeta) {
    const clsExtra = layoutMeta.coverType === "thermo" ? "lnb-kpi-card--thermo" : (layoutMeta.coverType === "pocket" ? "lnb-kpi-card--pocket" : "");
    const deltaHtml = k.delta ? `<span class="lnb-delta-pill ${esc(k.deltaDir || "neutral")}">${esc(k.delta)}</span>` : "";
    let qoqHtml = "";
    if (k.qoqPair) {
      const qp = k.qoqPair;
      const saColor = qp.saDir === "up" ? "#1d6b42" : (qp.saDir === "down" ? "#b42b20" : "#64748b");
      qoqHtml = `
        <div class="lnb-qoq-box">
          <div class="lnb-qoq-sa-row">
            <span class="lnb-qoq-sa-lbl">${esc(qp.saLbl)}</span>
            <span style="color:${saColor};">${esc(qp.saVal)}</span>
          </div>
          <div class="lnb-qoq-raw-row">
            <span>Bruto (sem ajuste — não focar):</span>
            <strong>${esc(qp.rawVal)}</strong>
          </div>
        </div>`;
    }
    return `
      <div class="lnb-kpi-card ${clsExtra}">
        <div>
          <div class="lnb-kpi-lbl">${esc(k.label)}</div>
          <div class="lnb-kpi-val-row">
            <span class="lnb-kpi-val">${esc(k.val)}</span>
            ${deltaHtml}
          </div>
          ${k.sub ? `<div class="lnb-kpi-subtxt">${esc(k.sub)}</div>` : ""}
          ${qoqHtml}
        </div>
        <div class="lnb-source-micro">${esc(k.source || "")}</div>
      </div>`;
  }

  // Renderizador da Página Final Metodológica da Fonte (4 blocos + CTA)
  function renderFlashSourcePage(payload, meta, pageNum, totalPages, opts) {
    const sp = payload.sourcePage || {};
    const mode = (opts && opts.mode) || "free";
    const isFree = (mode === "free");
    const link = subLink(opts, "FLASH", meta.id, "fonte_final_" + payload.id);
    return `
    <section class="lnb-page lnb-page--sand" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lnb-inner lnb-inner--compact">
        <div class="lnb-section-banner">
          <div>
            <small style="display:block;font-size:8.2px;color:#e5b34c;font-weight:800;letter-spacing:0.12em;">METODOLOGIA &amp; TRANSPARÊNCIA</small>
            <h2 style="font-size:18px;">${esc(sp.sigla || payload.edicaoBadge)}</h2>
          </div>
          ${svgIcon("shield", "#e5b34c")}
        </div>
        <div style="font-family:var(--lnb-serif);font-size:14px;font-weight:800;color:var(--lnb-navy);">
          ${esc(sp.nomeCompleto || payload.title)}
        </div>
        <div class="lnb-photo-wrap" style="height:152px;">
          <img src="${esc(photoUrl(payload.photo || "soja", opts))}" alt="" class="lnb-photo" />
        </div>
        <div class="lnb-method-grid">
          <div class="lnb-method-card">
            <span class="lnb-kicker">01 · O QUE É</span>
            <h4>Natureza da Pesquisa</h4>
            <p>${esc(sp.oQueE || "")}</p>
          </div>
          <div class="lnb-method-card">
            <span class="lnb-kicker">02 · PARA QUE SERVE</span>
            <h4>Aplicação Prática</h4>
            <p>${esc(sp.paraQueServe || "")}</p>
          </div>
          <div class="lnb-method-card">
            <span class="lnb-kicker">03 · COMO É COLETADA</span>
            <h4>Metodologia de Campo</h4>
            <p>${esc(sp.comoColetada || "")}</p>
          </div>
          <div class="lnb-method-card" style="border-left:3.5px solid var(--lnb-gold);">
            <span class="lnb-kicker">04 · DIFERENCIAL TÉCNICO</span>
            <h4>Por que se destaca</h4>
            <p>${esc(sp.diferencial || "")}</p>
          </div>
        </div>
        <div class="lnb-meta-strip">
          <div><small>Recorte Geográfico</small><strong>Estado do Tocantins (UF 17)</strong></div>
          <div><small>Referência Atual</small><strong>${esc(payload.dateStr || "")}</strong></div>
          <div><small>Curadoria &amp; Ajuste</small><strong>Lastro Norte · Inteligência</strong></div>
        </div>
        <a href="${esc(link)}" target="_blank" rel="noopener" class="lnb-gate-link" style="background:var(--lnb-navy);color:#fff !important;padding:12px 14px;border-radius:11px;display:flex;align-items:center;justify-content:space-between;gap:10px;">
          <div>
            <strong style="display:block;font-family:var(--lnb-serif);font-size:13.5px;color:#fff;">${isFree ? "Desbloquear Comentário Completo & ForecasTO" : "Edição Assinante Lastro Norte Completa"}</strong>
            <span style="font-size:9.5px;color:rgba(255,255,255,0.75);">${isFree ? "Toque para conhecer os planos e séries históricas do Banco de Dados." : "Acesse planilhas XLSX, PDFs e séries RDS no portal Lastro Norte."}</span>
          </div>
          <span class="lnb-btn-pill lnb-btn-pill--gold" style="white-space:nowrap;">${isFree ? "🔒 Assinantes →" : "Portal LN →"}</span>
        </a>
      </div>
      ${renderFooter("FLASH · " + payload.id, pageNum, totalPages)}
    </section>`;
  }

  // ============================================================================
  // SISTEMA EDITORIAL HUMANO FLASH (.lne-*) — 7 LAYOUTS PERMANENTES (1 POR PESQUISA)
  // Estética The Economist / FT / Itaú BBA Agro: papel quente, filetes finos,
  // tipografia leve e precisa, fotografia preservada e zero espaços ociosos.
  // ============================================================================

  function renderLneFooter(label, pageNum, totalPages, dark) {
    return `
      <footer class="lne-footer ${dark ? "lne-footer--dark" : ""}">
        <span>Lastro Norte – Inteligência Agropecuária e Econômica</span>
        <span>${pageNum} / ${totalPages}</span>
      </footer>`;
  }

  function renderLneRunningHead(payload, meta, customRef, customTitle) {
    const rt = customTitle || ((payload && payload.runningTitle)
      ? payload.runningTitle
      : `BOLETIM FLASH Nº ${(payload && payload.editionNumber) || 1} · ${meta.id}`);
    const ref = customRef || (payload && payload.refTag) || "";
    return `
      <div class="lne-running-head">
        <span><b>${esc(rt)}</b></span>
        ${ref ? `<span class="lne-ref-tag">${esc(ref)}</span>` : ""}
      </div>`;
  }

  function renderLneBrandHeader(edicaoBadge, dark) {
    const colTxt = dark ? "#ffffff" : "#0f2537";
    const colSub = dark ? "rgba(255,255,255,0.72)" : "#64748b";
    const longBadge = String(edicaoBadge || "").length > 36;
    return `
      <div style="display:flex;justify-content:space-between;align-items:flex-end;gap:10px;">
        <div style="display:flex;align-items:center;gap:9px;flex-shrink:0;">
          <span style="width:28px;height:28px;border-radius:3px;background:#0f2537;color:#e5b34c;display:inline-flex;align-items:center;justify-content:center;font-family:var(--lnb-serif);font-weight:700;font-size:13px;">LN</span>
          <div>
            <div style="font-family:var(--lnb-serif);font-size:13.5px;font-weight:700;line-height:1.05;color:${colTxt};">Lastro Norte</div>
            <div style="font-size:7.6px;letter-spacing:0.11em;text-transform:uppercase;color:${colSub};font-weight:600;">Inteligência Agropecuária &amp; Econômica</div>
          </div>
        </div>
        <div style="text-align:right;border-bottom:1.5px solid #c8942b;padding-bottom:3px;max-width:60%;">
          <span style="font-size:${longBadge ? "7.4px" : "8.4px"};font-weight:700;letter-spacing:${longBadge ? "0.055em" : "0.09em"};text-transform:uppercase;color:${dark ? "#e5b34c" : "#0f2537"};white-space:nowrap;">${esc(edicaoBadge)}</span>
        </div>
      </div>`;
  }

  function renderLneCover(payload, meta, totalPages, opts) {
    const imgUrl = photoUrl(payload.photo || "soja", opts);
    const titleStr = String(payload.title || "");
    const h1Size = titleStr.length > 74 ? "27.5px" : "30.5px";
    return `
      <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
        <div style="flex:1 1 auto;min-height:530px;position:relative;overflow:hidden;">
          <img src="${esc(imgUrl)}" alt="" style="width:100%;height:100%;object-fit:cover;display:block;" />
          <div style="position:absolute;inset:0;background:linear-gradient(180deg,rgba(15,37,55,0.80) 0%,rgba(15,37,55,0.10) 46%,rgba(15,37,55,0.90) 100%);"></div>
          <div style="position:absolute;top:20px;left:26px;right:26px;">${renderLneBrandHeader(payload.edicaoBadge, true)}</div>
          <div style="position:absolute;left:26px;right:26px;bottom:20px;color:#fff;">
            <span style="font-size:8.5px;font-weight:700;letter-spacing:0.12em;text-transform:uppercase;color:#e5b34c;">${esc(payload.kicker)}</span>
            <h1 class="lne-h1" style="color:#fff;font-size:${h1Size};margin-top:5px;">${esc(payload.title)}</h1>
          </div>
        </div>
        <div class="lne-body-wrap" style="flex:0 0 auto;padding-top:15px;gap:11px;">
          <p class="lne-prose" style="font-size:11.6px;color:#1e293b;"><strong>Dados:</strong> ${esc(payload.subtitle)}</p>
          <div style="padding:11px 13px;border-left:3px solid #c8942b;background:#f2eee4;">
            <span class="lne-kicker">DESTAQUE</span>
            <div style="font-family:var(--lnb-serif);font-size:14.2px;font-weight:600;color:#0f2537;margin-top:2px;line-height:1.3;">${esc(payload.focusHeadline)}</div>
          </div>
          ${payload.hookQuestion ? `
          <div style="border-top:1px solid #d9d3c7;border-bottom:1px solid #d9d3c7;padding:9px 2px;">
            <span class="lne-kicker" style="color:#0b3948;">QUESTÃO-CHAVE DESTA EDIÇÃO</span>
            <div style="font-family:var(--lnb-serif);font-size:13px;font-weight:600;color:#0f2537;margin-top:2px;line-height:1.32;">${esc(payload.hookQuestion)}</div>
          </div>` : ""}
          <div style="display:flex;justify-content:space-between;gap:14px;font-size:8.7px;color:#64748b;">
            <span>${esc(payload.dateStr)}</span>
            <span style="text-align:right;">${esc(payload.coverSourceFoot || "Dados extraídos do IBGE")}</span>
          </div>
        </div>
        ${renderLneFooter("FLASH · " + meta.id, 1, totalPages, false)}
      </section>`;
  }

  function renderLneKpiCell(k, fullSpan, hideSource) {
    const deltaHtml = k.delta
      ? `<span class="lne-kpi-delta ${esc(k.deltaDir || "neutral")}">${esc(k.delta)}${k.deltaRef ? `<small style="font-weight:500;color:#64748b;"> ${esc(k.deltaRef)}</small>` : ""}</span>`
      : "";
    let qoqHtml = "";
    if (k.qoqPair) {
      const qp = k.qoqPair;
      const saColor = qp.saDir === "up" ? "#1b6b40" : (qp.saDir === "down" ? "#b42b20" : "#64748b");
      const rawRef = qp.saLbl ? qp.saLbl.replace(/\s*\(ajuste sazonal\)/i, "") : "vs. período ant.";
      const saRow = qp.saOk
        ? `<div style="display:flex;justify-content:space-between;align-items:baseline;gap:6px;">
             <span style="font-size:8.0px;color:#334155;">${esc(qp.saLbl)}:</span>
             <strong style="color:${saColor};font-size:8.6px;">${esc(qp.saVal)}</strong>
           </div>`
        : "";
      const secRow = qp.saOk
        ? `<div style="display:flex;justify-content:space-between;align-items:baseline;font-size:7.5px;color:#64748b;">
             <span>Sem ajuste:</span>
             <span>${esc(qp.rawVal)}</span>
           </div>`
        : `<div style="display:flex;justify-content:space-between;align-items:baseline;font-size:7.7px;color:#475569;">
             <span>${esc(rawRef)} (sem ajuste):</span>
             <strong style="font-size:8.2px;">${esc(qp.rawVal)}</strong>
           </div>`;
      qoqHtml = `
        <div class="lne-qoq-line" style="flex-direction:column;align-items:stretch;gap:2px;">
          ${saRow}
          ${secRow}
        </div>`;
    }
    return `
      <div class="lne-kpi-cell ${fullSpan ? "lne-kpi-cell--full" : ""}">
        <div>
          <div class="lne-kpi-lbl">${esc(k.label)}</div>
          <div class="lne-kpi-num-row">
            <span class="lne-kpi-num">${esc(k.val)}</span>
            ${deltaHtml}
          </div>
          ${k.sub ? `<div class="lne-kpi-sub">${esc(k.sub)}</div>` : ""}
          ${qoqHtml}
        </div>
        ${(!hideSource && k.source) ? `<div class="lne-source">${esc(k.source)}</div>` : ""}
      </div>`;
  }

  function renderLneHighlightCol(k) {
    const deltaHtml = k.delta
      ? `<div style="font-size:8.3px;font-weight:700;color:${k.deltaDir === "down" ? "#b42b20" : (k.deltaDir === "up" ? "#1b6b40" : "#64748b")};">${esc(k.delta)}${k.deltaRef ? `<span style="font-weight:500;color:#64748b;"> ${esc(k.deltaRef)}</span>` : ""}</div>`
      : "";
    let qoqHtml = "";
    if (k.qoqPair) {
      const qp = k.qoqPair;
      const saColor = qp.saDir === "up" ? "#1b6b40" : (qp.saDir === "down" ? "#b42b20" : "#64748b");
      const rawRef = qp.saLbl ? qp.saLbl.replace(/\s*\(ajuste sazonal\)/i, "") : "vs. período ant.";
      const shortSaLbl = (qp.saLbl || "Ajuste sazonal").replace(/vs\.\s+/i, "vs. ");
      const saRow = qp.saOk
        ? `<div class="lne-col-qoq">
             <div class="lne-col-qoq-row"><span>${esc(shortSaLbl)}:</span><strong style="color:${saColor};font-size:8.3px;">${esc(qp.saVal)}</strong></div>
             <div class="lne-col-qoq-raw">Sem ajuste: ${esc(qp.rawVal)}</div>
           </div>`
        : `<div class="lne-col-qoq">
             <div class="lne-col-qoq-row"><span>${esc(rawRef)}:</span><strong>${esc(qp.rawVal)}</strong></div>
             <div class="lne-col-qoq-raw">Sem ajuste sazonal</div>
           </div>`;
      qoqHtml = saRow;
    }
    return `
      <div class="lne-kpi-col">
        <div>
          <div class="lne-kpi-lbl">${esc(k.label)}</div>
          <div style="font-family:var(--lnb-serif);font-size:15px;font-weight:700;color:#0f2537;line-height:1.1;margin-top:1px;white-space:nowrap;">${esc(k.val)}</div>
          ${deltaHtml}
          ${k.sub ? `<div style="font-size:8.1px;color:#475569;margin-top:1px;line-height:1.28;">${esc(k.sub)}</div>` : ""}
        </div>
        ${qoqHtml}
      </div>`;
  }

  function renderLneChart(ch, heightPx, hideSource, haloCol) {
    let svgHtml = "";
    if (ch.serie && ch.serie.curr) {
      svgHtml = svgDualYearChart(ch.serie, false, heightPx);
    } else if (ch.tipo === "progresso" && ch.bars) {
      svgHtml = svgProgressoBarras(ch.bars, false, heightPx);
    } else if (ch.tipo === "trend_line" && ch.pts) {
      svgHtml = svgTrendLineChart(ch.pts, false, heightPx, { legend1: ch.legend1, legend2: ch.legend2 });
    } else if (ch.tipo === "hbar" && ch.items) {
      svgHtml = svgHBarChart(ch.items, false, heightPx);
    } else if (ch.pts) {
      svgHtml = svgSeriesCleanChart(ch.pts, false, { height: heightPx, legend1: ch.legend1, legend2: ch.legend2, showBothLabels: Boolean(ch.showBothLabels), haloCol: haloCol });
    }
    return `
      <div class="lne-chart-block">
        <h3 class="lne-h3" style="margin-bottom:3px;">${esc(ch.titulo)}</h3>
        <div>${svgHtml}</div>
        ${ch.note ? `<div class="lne-chart-note">${esc(ch.note)}</div>` : ""}
        ${(!hideSource && ch.source) ? `<div class="lne-source">${esc(ch.source)}</div>` : ""}
      </div>`;
  }

  function renderLneTable(tbl, hideSource, tableClass) {
    if (!tbl || !tbl.rows || tbl.rows.length === 0) return "";
    const cols = tbl.cols || [];
    const thead = `<tr>${cols.map((c, idx) => `<th class="${idx > 0 ? "num" : ""}">${esc(c)}</th>`).join("")}</tr>`;
    const tbody = tbl.rows.map(r => {
      if (r.grupo === "subhead") {
        return `<tr class="grp-subhead"><td colspan="${cols.length}">${esc(r.titulo)}</td></tr>`;
      }
      const grp = r.grupo ? `grp-${r.grupo}` : "";
      const keys = Object.keys(r).filter(k => k !== "grupo" && k !== "prodSup");
      const vals = keys.map(k => r[k]).filter(v => v !== null && v !== undefined);
      return `<tr class="${esc(grp)}">${vals.map((v, idx) => {
        const supHtml = (idx === 0 && r.prodSup) ? `<sup class="lne-sup">${esc(r.prodSup)}</sup>` : "";
        return `<td class="${idx > 0 ? "num" : ""}">${esc(v)}${supHtml}</td>`;
      }).join("")}</tr>`;
    }).join("");
    const sh4NotesArr = Array.isArray(tbl.sh4Notes) ? tbl.sh4Notes : [];
    const sh4LegendHtml = sh4NotesArr.length
      ? `<div class="lne-sh4-legend">${sh4NotesArr.map(s => `<div>${esc(s)}</div>`).join("")}</div>`
      : "";
    const noteHtml = tbl.note ? `<div class="lne-chart-note" style="margin-top:0;">${esc(tbl.note)}</div>` : "";
    return `
      <div class="lne-table-wrap">
        <div style="display:flex;justify-content:space-between;align-items:baseline;margin-bottom:4px;">
          <h3 class="lne-h3" style="margin:0;">${esc(tbl.titulo)}</h3>
        </div>
        <table class="lne-table ${tableClass ? esc(tableClass) : ""}">
          <thead>${thead}</thead>
          <tbody>${tbody}</tbody>
        </table>
        ${(sh4LegendHtml || noteHtml) ? `<div class="lne-table-notes">${sh4LegendHtml}${noteHtml}</div>` : ""}
        ${(!hideSource && tbl.source) ? `<div class="lne-source">${esc(tbl.source)}</div>` : ""}
      </div>`;
  }

  function renderLnePorteBar(porte, hideSource) {
    if (!porte || !porte.items || !porte.items.length) return "";
    const cols = ["#94a3b8", "#0b3948", "#c8942b", "#0f2537"];
    const segs = porte.items.map((it, i) =>
      `<div style="width:${it.pct}%;background:${cols[i % cols.length]};" title="${esc(it.label)}: ${it.pct}%"></div>`).join("");
    const leg = porte.items.map((it, i) =>
      `<span style="display:inline-flex;align-items:center;gap:4px;"><span style="width:7px;height:7px;border-radius:1px;background:${cols[i % cols.length]};display:inline-block;"></span><strong>${esc(it.label)}:</strong> ${String(it.pct).replace(".", ",")}%</span>`).join("");
    return `
      <div class="lne-porte-wrap">
        <div class="lne-kicker" style="color:#0f2537;">${esc(porte.titulo)}</div>
        <div class="lne-porte-bar">${segs}</div>
        <div class="lne-porte-leg">${leg}</div>
        ${(!hideSource && porte.source) ? `<div class="lne-source">${esc(porte.source)}</div>` : ""}
      </div>`;
  }

  function renderLneAnalystBlock(cfg, opts) {
    const mode = (opts && opts.mode) || "free";
    const isFree = (mode === "free");
    const link = subLink(opts, "FLASH", cfg.layoutId, cfg.recurso || "comentario_analista");
    const bCls = cfg.blockClass || "lne-analyst-block";
    const kickerTitle = cfg.title || "COMENTÁRIO DO ANALISTA";
    const metaRight = cfg.who || "Equipe Lastro Norte";
    if (!isFree) {
      const sBullets = (cfg.secretBullets && cfg.secretBullets.length)
        ? `<ul class="lne-bullets" style="margin-top:4px;">${cfg.secretBullets.map(b =>
            `<li class="lne-bullet"><strong>${esc(b.tag)}:</strong> ${esc(b.txt)}</li>`).join("")}</ul>`
        : `<p class="lne-analyst-text">${esc(cfg.secretFull || "")}</p>`;
      return `
        <div class="${esc(bCls)}">
          <div class="lne-analyst-meta">
            <span class="lne-kicker" style="${cfg.kickerColor ? "color:" + cfg.kickerColor + ";" : ""}">${esc(kickerTitle)}</span>
            <span style="font-size:8.6px;color:#64748b;font-weight:600;">${esc(metaRight)}</span>
          </div>
          <p class="lne-analyst-text" style="font-size:11px;margin-bottom:3px;">${esc(cfg.hook)}</p>
          ${sBullets}
          ${cfg.hideSource ? "" : `<div class="lne-source" style="margin-top:5px;">Elaboração: Lastro Norte sobre dados oficiais da pesquisa.</div>`}
        </div>`;
    }
    const blurImg = blurUrl("blur_analyst_light.png", opts);
    return `
      <a href="${esc(link)}" target="_blank" rel="noopener" class="lnb-gate-link">
        <div class="${esc(bCls)}">
          <div class="lne-analyst-meta">
            <span class="lne-kicker" style="${cfg.kickerColor ? "color:" + cfg.kickerColor + ";" : ""}">${esc(kickerTitle)}</span>
            <span style="font-size:8.6px;color:#64748b;font-weight:600;">${esc(metaRight)}</span>
          </div>
          <p class="lne-analyst-text">${esc(cfg.hook)}</p>
          <div class="lnb-blur-zone">
            <img src="${esc(blurImg)}" alt="Conteúdo exclusivo para assinantes" class="lnb-blur-raster" />
            <span class="lnb-lock-pill lnb-lock-overlay">${svgIcon("lock")} Exclusivo para assinantes</span>
          </div>
        </div>
      </a>`;
  }

  function renderLneSourcePage(payload, meta, pageNum, totalPages, opts) {
    const sp = payload.sourcePage || {};
    const rg = payload.readingGuide;
    const mode = (opts && opts.mode) || "free";
    const isFree = (mode === "free");
    const link = subLink(opts, "FLASH", meta.id, "fonte_final_" + payload.id);

    if (rg) {
      const hasComp = Array.isArray(rg.comparaRows) && rg.comparaRows.length > 0;
      const guideTxtLen = String(rg.sobreTexto || "").length
        + (rg.glossario || []).reduce((acc, g) => acc + String(g.desc || "").length, 0);
      const denseGuide = hasComp && guideTxtLen > 900;
      const cmpRows = hasComp ? rg.comparaRows.map(r => `
        <tr>
          <td>${esc(r.criterio)}</td>
          <td>${esc(r.flash)}</td>
          <td>${esc(r.zoom)}</td>
        </tr>`).join("") : "";
      const glosHtml = (rg.glossario || []).map(g =>
        `<div><strong>${esc(g.termo)}:</strong> ${esc(g.desc)}</div>`).join("");
      const comparaBlock = hasComp ? `
          <div style="padding:${denseGuide ? "6px 0 2px 0" : "12px 0 4px 0"};">
            <span class="lne-kicker">${esc(rg.comparaKicker || "NÃO CONFUNDA")}</span>
            <h3 class="lne-h3" style="font-size:${denseGuide ? "14.5px" : "15.5px"};margin-top:2px;">${esc(rg.comparaTitulo || "")}</h3>
            <table class="lne-compare-table ${denseGuide ? "lne-compare-table--dense" : ""}">
              <thead><tr><th>Critério</th><th>${esc(rg.colFlash || "ABATE")}</th><th>${esc(rg.colZoom || "PPM")}</th></tr></thead>
              <tbody>${cmpRows}</tbody>
            </table>
            ${rg.comparaNota ? `<p style="font-size:8.8px;line-height:1.42;color:#475569;margin:8px 0 0 0;">${esc(rg.comparaNota)}</p>` : ""}
          </div>` : "";
      const pageColorCls = (pageNum % 2 === 1) ? "lne-page--white" : "";
      return `
      <section class="lne-page ${pageColorCls}" data-serie="FLASH" data-layout="${meta.id}">
        <div class="lne-body-wrap" style="gap:${denseGuide ? "8.5px" : (hasComp ? "12px" : "18px")};">
          ${renderLneRunningHead(payload, meta, null, payload.runningTitleGuide || payload.runningTitle)}
          <div>
            <span class="lne-kicker">${esc(rg.kicker || "GUIA DE LEITURA EDITORIAL")}</span>
            <h2 class="lne-h2" style="font-size:${denseGuide ? "20.5px" : "23px"};margin-top:3px;">${esc(rg.titulo || sp.nomeCompleto || payload.title)}</h2>
          </div>
          <div class="lne-guide-section lne-guide-section--top" style="${denseGuide ? "padding:11px 0;" : ""}">
            <span class="lne-kicker" style="color:#0b3948;">${esc(rg.sobreTitulo || "SOBRE A PESQUISA")}</span>
            <p class="lne-guide-prose" style="${denseGuide ? "font-size:10.5px;line-height:1.48;" : ""}">${esc(rg.sobreTexto || "")}</p>
          </div>
          <div class="lne-guide-section" style="${hasComp ? (denseGuide ? "padding:11px 0;" : "") : "border-bottom:none;padding-top:4px;"}">
            ${hasComp ? "" : `<span class="lne-kicker" style="color:#0b3948;display:block;margin-bottom:8px;">CONCEITOS &amp; NOTAS METODOLÓGICAS</span>`}
            <div class="lne-glossary" style="${denseGuide ? "gap:6.5px;font-size:9.7px;line-height:1.42;" : (hasComp ? "" : "gap:11px;font-size:10.5px;line-height:1.52;")}">${glosHtml}</div>
          </div>
          ${comparaBlock}
          <div style="margin-top:auto;border-left:3px solid #c8942b;padding:${denseGuide ? "10px 12px" : "12px 14px"};background:#f2eee4;display:flex;align-items:center;justify-content:space-between;gap:12px;">
            <div>
              <strong style="display:block;font-family:var(--lnb-serif);font-size:13.5px;color:#0f2537;">${isFree ? "Acesso completo à análise e projeções ForecasTO" : "Séries históricas e planilhas oficiais"}</strong>
              <span style="font-size:9.3px;color:#475569;">${isFree ? "Assine o Lastro Norte para desbloquear análises e séries em XLSX e RDS." : "Consulte as séries completas na aba Banco de Dados do portal Lastro Norte."}</span>
            </div>
            <a href="${esc(link)}" target="_blank" rel="noopener" style="font-size:9.5px;font-weight:700;color:#0f2537;text-decoration:none;border-bottom:1.5px solid #c8942b;padding-bottom:2px;white-space:nowrap;">${isFree ? "Assinantes →" : "Banco de Dados →"}</a>
          </div>
        </div>
        ${renderLneFooter("FLASH · " + meta.id, pageNum, totalPages, false)}
      </section>`;
    }

    const pageColorCls = (pageNum % 2 === 1) ? "lne-page--white" : "";
    return `
    <section class="lne-page ${pageColorCls}" data-serie="FLASH" data-layout="${meta.id}">
      <div class="lne-body-wrap" style="gap:16px;">
        ${renderLneRunningHead(payload, meta, null, payload.runningTitleGuide || payload.runningTitle)}
        <div>
          <span class="lne-kicker">ORIGEM &amp; METODOLOGIA OFICIAL</span>
          <h2 class="lne-h2" style="font-size:22px;margin-top:4px;">${esc(sp.nomeCompleto || payload.title)}</h2>
          <p class="lne-prose" style="margin-top:6px;font-size:10.6px;color:#475569;">Entenda a base oficial, os critérios de coleta no Tocantins e a aplicação prática desta pesquisa na leitura conjuntural do Lastro Norte.</p>
        </div>
        <div class="lne-method-cols lne-method-cols--airy">
          <div class="lne-method-item">
            <span class="lne-kicker">01 · O QUE É</span>
            <h4>Natureza da Pesquisa</h4>
            <p>${esc(sp.oQueE || "")}</p>
          </div>
          <div class="lne-method-item">
            <span class="lne-kicker">02 · PARA QUE SERVE</span>
            <h4>Aplicação Prática</h4>
            <p>${esc(sp.paraQueServe || "")}</p>
          </div>
          <div class="lne-method-item">
            <span class="lne-kicker">03 · COMO É COLETADA</span>
            <h4>Processo de Campo</h4>
            <p>${esc(sp.comoColetada || "")}</p>
          </div>
          <div class="lne-method-item">
            <span class="lne-kicker">04 · DIFERENCIAL TÉCNICO</span>
            <h4>Por que se destaca</h4>
            <p>${esc(sp.diferencial || "")}</p>
          </div>
        </div>
        <div style="display:flex;justify-content:space-between;font-size:9px;color:#475569;border-bottom:1px solid #d9d3c7;padding-bottom:10px;">
          <span><strong>Recorte:</strong> Estado do Tocantins (UF 17)</span>
          <span><strong>Referência:</strong> ${esc(payload.dateStr || "")}</span>
          <span><strong>Curadoria:</strong> Lastro Norte</span>
        </div>
        <div style="margin-top:auto;border-left:3px solid #c8942b;padding:12px 14px;background:#f2eee4;display:flex;align-items:center;justify-content:space-between;gap:12px;">
          <div>
            <strong style="display:block;font-family:var(--lnb-serif);font-size:13.5px;color:#0f2537;">${isFree ? "Acesso completo à análise e projeções ForecasTO" : "Séries históricas e planilhas oficiais"}</strong>
            <span style="font-size:9.3px;color:#475569;">${isFree ? "Assine o Lastro Norte para desbloquear análises e séries em XLSX e RDS." : "Consulte as séries completas na aba Banco de Dados do portal Lastro Norte."}</span>
          </div>
          <a href="${esc(link)}" target="_blank" rel="noopener" style="font-size:9.5px;font-weight:700;color:#0f2537;text-decoration:none;border-bottom:1.5px solid #c8942b;padding-bottom:2px;white-space:nowrap;">${isFree ? "Assinantes →" : "Banco de Dados →"}</a>
        </div>
      </div>
      ${renderLneFooter("FLASH · " + meta.id, pageNum, totalPages, false)}
    </section>`;
  }

  function buildFlashFromPayload(payload, layoutId, opts) {
    const rid = (payload && payload.id) || layoutId || "LSPA";
    const meta = CATALOG_30.find(x => x.id === rid && x.serie === "FLASH")
      || CATALOG_30.find(x => x.id === layoutId)
      || CATALOG_30[0];
    if (!payload) return buildFlashPrototypeHtml(layoutId, opts);

    const pageFactories = [];

    // PÁGINA 1: CAPA EDITORIAL PERMANENTE DA PESQUISA
    pageFactories.push((tot) => renderLneCover(payload, meta, tot, opts));

    // PÁGINA 2: PAINEL MINIMALISTA + LEITURA DIRETA (1-2 LINHAS) + DESTAQUES (LSPA) + GRÁFICO 1 DIRETO
    const allCharts = (payload.charts || []).slice();
    const firstChart = allCharts.length ? allCharts[0] : null;
    const remCharts = allCharts.slice(1);

    const footFonte = (p) => {
      const sp = (p && p.sourcePage) || {};
      return sp.fonteSemTabela || sp.sigla || p.edicaoBadge || "";
    };

    pageFactories.push((tot) => {
      const kpis = payload.kpis || [];
      const fonteTxt = footFonte(payload);

      if (rid === "ABATE") {
        const main3 = kpis.slice(0, 3);
        const cmp = payload.abateComposicao;
        let compHtml = "";
        if (cmp) {
          const jovensLine = cmp.sigiloJovens
            ? `<span><strong>Novilhos e Novilhas:</strong> Parcela jovem (machos + fêmeas) sob sigilo IBGE (X) neste trimestre (${esc(cmp.sigiloJovensPct)}% do total; ${esc(cmp.sigiloJovensQoqPp)} vs. ${esc(cmp.triAntLbl)}). ${esc(cmp.yoyRefNov || "")}</span>`
            : `<span><strong>Novilhos (machos):</strong> ${esc(cmp.novilhosPct)} (${esc(cmp.novilhosQoq)} vs. ${esc(cmp.triAntLbl)} · ${esc(cmp.novilhosYoy)} vs. ${esc(cmp.triYoyLbl)})</span>
               <span><strong>Novilhas (fêmeas):</strong> ${esc(cmp.novilhasPct)} (${esc(cmp.novilhasQoq)} vs. ${esc(cmp.triAntLbl)} · ${esc(cmp.novilhasYoy)} vs. ${esc(cmp.triYoyLbl)})</span>`;
          compHtml = `
            <div class="lne-comp-wrap">
              <div class="lne-comp-row">
                <span><strong style="color:#0f2537;">Composição do abate bovino:</strong> ${esc(cmp.femeasPct)}% Fêmeas (${esc(cmp.femeasYoy)} vs. ${esc(cmp.triYoyLbl)} | ${esc(cmp.femeasQoq)} vs. ${esc(cmp.triAntLbl)}) · ${esc(cmp.machosPct)}% Machos (${esc(cmp.machosYoy)} vs. ${esc(cmp.triYoyLbl)} | ${esc(cmp.machosQoq)} vs. ${esc(cmp.triAntLbl)})</span>
              </div>
              <div class="lne-comp-row" style="color:#475569;font-size:8.0px;">${jovensLine}</div>
            </div>`;
        }
        const firstQoq = main3.find(k => k.qoqPair && k.qoqPair.x13Note);
        const ch0Html = firstChart ? renderLneChart(firstChart, 260, true) : "";
        const analystHtml = payload.analystBox ? renderLneAnalystBlock({
          layoutId: meta.id,
          who: payload.analystBox.who,
          hook: payload.analystBox.hook,
          secretFull: payload.analystBox.secretFull,
          secretBullets: payload.analystBox.secretBullets,
          hideSource: true
        }, opts) : "";
        return `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:9px;">
            ${renderLneRunningHead(payload, meta)}
            <div class="lne-kpi-strip-3">${main3.map(renderLneHighlightCol).join("")}</div>
            ${compHtml}
            <div class="lne-prose-block">
              <p class="lne-prose" style="font-size:10.5px;line-height:1.40;">${esc(payload.analisePadrao.texto)}</p>
            </div>
            ${ch0Html}
            ${analystHtml}
            <div class="lne-page-foot-source">
              ${firstQoq ? `<div>*${esc(firstQoq.qoqPair.x13Note)}</div>` : ""}
              <div><strong>Fonte:</strong> ${esc(fonteTxt)}.</div>
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 2, tot, false)}
        </section>`;
      }

      if (rid === "PTL") {
        const kAdq = kpis[0], kInd = kpis[1], kPrc = kpis[2], kCap = kpis[3];
        const infValTxt = payload.informantesTotal ? esc(payload.informantesTotal + " ativos") : "Sigilo";
        const sideRows = [
          kPrc ? `<div class="lne-ptl-side-row"><div><div style="font-size:7.2px;font-weight:700;text-transform:uppercase;letter-spacing:0.06em;color:#475569;">${esc(kPrc.label)}</div><div style="font-size:7.6px;color:#64748b;">${esc(kPrc.delta || "")} ${esc(kPrc.deltaRef || "")}</div></div><strong style="font-family:var(--lnb-serif);font-size:14.2px;color:#0b3948;white-space:nowrap;">${esc(kPrc.val)}</strong></div>` : "",
          kCap ? `<div class="lne-ptl-side-row"><div><div style="font-size:7.2px;font-weight:700;text-transform:uppercase;letter-spacing:0.06em;color:#475569;">${esc(kCap.label)}</div><div style="font-size:7.6px;color:#64748b;">${esc(kCap.sub || "Adquirido menos ind.")}</div></div><strong style="font-family:var(--lnb-serif);font-size:13.2px;color:#0f2537;white-space:nowrap;">${esc(kCap.val)}</strong></div>` : "",
          `<div class="lne-ptl-side-row"><div><div style="font-size:7.2px;font-weight:700;text-transform:uppercase;letter-spacing:0.06em;color:#475569;">INFORMANTES</div></div><strong style="font-family:var(--lnb-serif);font-size:13.2px;color:#0f2537;white-space:nowrap;">${infValTxt}</strong></div>`
        ].join("");
        const firstQoq = kpis.find(k => k.qoqPair && k.qoqPair.x13Note);
        const chAdq = allCharts[0] ? renderLneChart(allCharts[0], 270, true) : "";
        const chInd = allCharts[1] ? renderLneChart(allCharts[1], 270, true) : "";
        return `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:9px;">
            ${renderLneRunningHead(payload, meta)}
            <div class="lne-ptl-hero">
              <div class="lne-ptl-main2">${[kAdq, kInd].filter(Boolean).map(renderLneHighlightCol).join("")}</div>
              <div class="lne-ptl-side">${sideRows}</div>
            </div>
            <div class="lne-prose-block" style="border-left-color:#0b3948;">
              <p class="lne-prose" style="font-size:10.5px;line-height:1.40;">${esc(payload.analisePadrao.texto)}</p>
            </div>
            ${chAdq}
            ${chInd}
            <div class="lne-page-foot-source">
              ${firstQoq ? `<div>*${esc(firstQoq.qoqPair.x13Note)}</div>` : ""}
              <div><strong>Fonte:</strong> ${esc(fonteTxt)}.</div>
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 2, tot, false)}
        </section>`;
      }

      if (rid === "POG") {
        const kPoed = kpis[0], kOvos = kpis[1], kPost = kpis[2], kInf = kpis[3];
        const infHtml = !payload.temInformantes
          ? `<div class="lne-sigilo-alert"><span><strong>Sigilo estatístico IBGE ('X'):</strong> menos de 3 granjas informantes permitem divulgar este recorte sem identificar estabelecimentos.</span></div>`
          : (kInf ? `<div class="lne-inf-discreto">Informantes no trimestre: <strong>${esc(kInf.val)}</strong>${payload.posturaNota ? ` · ${esc(payload.posturaNota)}` : ""}</div>` : (payload.posturaNota ? `<div class="lne-inf-discreto">${esc(payload.posturaNota)}</div>` : ""));
        const firstQoq = kpis.find(k => k.qoqPair && k.qoqPair.x13Note);
        const ch0Html = firstChart ? renderLneChart(firstChart, 312, true) : "";
        const analystHtml = payload.analystBox ? renderLneAnalystBlock({
          layoutId: meta.id,
          who: payload.analystBox.who,
          hook: payload.analystBox.hook,
          secretFull: payload.analystBox.secretFull,
          secretBullets: payload.analystBox.secretBullets,
          hideSource: true
        }, opts) : "";
        return `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:9px;">
            ${renderLneRunningHead(payload, meta)}
            <div class="lne-kpi-strip-3">${[kPoed, kOvos, kPost].filter(Boolean).map(renderLneHighlightCol).join("")}</div>
            ${infHtml}
            <div class="lne-prose-block">
              <p class="lne-prose" style="font-size:10.5px;line-height:1.40;">${esc(payload.analisePadrao.texto)}</p>
            </div>
            ${analystHtml}
            ${ch0Html}
            <div class="lne-page-foot-source">
              ${firstQoq ? `<div>*${esc(firstQoq.qoqPair.x13Note)}</div>` : ""}
              <div><strong>Fonte:</strong> ${esc(fonteTxt)}.</div>
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 2, tot, false)}
        </section>`;
      }

      if (rid === "CNPJ" && payload.cagedSection) {
        const firstQoq = kpis.find(k => k.qoqPair && k.qoqPair.x13Note);
        const chAb = allCharts[0] ? renderLneChart(allCharts[0], 192, true) : "";
        const chEst = allCharts[1] ? renderLneChart(allCharts[1], 192, true) : "";
        const porteGridHtml = (payload.porteTotal || payload.porteAgro)
          ? `<div class="lne-porte-grid-2">
               ${payload.porteTotal ? renderLnePorteBar(payload.porteTotal, true) : ""}
               ${payload.porteAgro ? renderLnePorteBar(payload.porteAgro, true) : ""}
             </div>`
          : "";
        const porteNotaHtml = payload.porteCompNota
          ? `<div class="lne-prose-block" style="margin-top:2px;">
               <p class="lne-prose" style="font-size:10.0px;line-height:1.36;">${esc(payload.porteCompNota)}</p>
             </div>`
          : "";
        return `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:7px;">
            ${renderLneRunningHead(payload, meta, payload.cnpjRefTag)}
            <div class="lne-kpi-strip-3">${kpis.slice(0, 3).map(renderLneHighlightCol).join("")}</div>
            <div class="lne-prose-block">
              <p class="lne-prose" style="font-size:10.1px;line-height:1.36;">${esc(payload.analisePadrao.texto)}</p>
            </div>
            ${chAb}
            ${chEst}
            ${porteGridHtml}
            ${porteNotaHtml}
            <div class="lne-page-foot-source">
              ${firstQoq ? `<div>*${esc(firstQoq.qoqPair.x13Note)}</div>` : ""}
              ${payload.cnpjFootNote ? `<div>${esc(payload.cnpjFootNote)}</div>` : ""}
              <div><strong>Fonte:</strong> Receita Federal e MDIC (Mapa de Empresas).</div>
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 2, tot, false)}
        </section>`;
      }

      if (rid === "IPAR_TO") {
        const ch1 = allCharts[0] ? renderLneChart(allCharts[0], 266, true, "#faf8f4") : "";
        const ch2 = allCharts[1] ? renderLneChart(allCharts[1], 266, true, "#faf8f4") : "";
        return `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:7.5px;">
            ${renderLneRunningHead(payload, meta)}
            <div class="lne-kpi-strip-3">${kpis.slice(0, 3).map(renderLneHighlightCol).join("")}</div>
            <div class="lne-prose-block">
              <p class="lne-prose" style="font-size:10.3px;line-height:1.38;">${esc(payload.analisePadrao.texto)}</p>
            </div>
            ${ch1}
            ${ch2}
            <div class="lne-page-foot-source">
              <div><strong>Fonte:</strong> ${esc(fonteTxt)}.</div>
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 2, tot, false)}
        </section>`;
      }

      const kpiHtml = kpis.map((k, idx) => renderLneKpiCell(k, kpis.length === 3 && idx === 2, true)).join("");

      let destaquesHtml = "";
      if (payload.destaques) {
        const altos = (payload.destaques.altas || []).map(a =>
          `<div class="lne-hl-row"><span>${esc(a.nome)} <small style="color:#64748b;">(${esc(a.val)})</small></span><strong style="color:#1b6b40;">${esc(a.pct)}</strong></div>`).join("");
        const baixos = (payload.destaques.quedas || []).map(q => {
          const neg = (q.isNeg === true) || (String(q.pct || "").indexOf("-") === 0);
          return `<div class="lne-hl-row"><span>${esc(q.nome)} <small style="color:#64748b;">(${esc(q.val)})</small></span><strong style="color:${neg ? "#b42b20" : "#475569"};">${esc(q.pct)}</strong></div>`;
        }).join("");
        destaquesHtml = `
          <div>
            <div class="lne-kicker" style="margin-bottom:3px;">${esc(payload.destaques.kicker)}</div>
            <div class="lne-hl-strip">
              <div><div style="font-size:7.4px;font-weight:700;color:#1b6b40;margin-bottom:2px;">▲ MAIORES ALTAS VS. MÊS ANTERIOR</div>${altos}</div>
              <div><div style="font-size:7.4px;font-weight:700;color:#b42b20;margin-bottom:2px;">▼ QUEDAS E MENORES VARIAÇÕES</div>${baixos}</div>
            </div>
            ${payload.destaques.note ? `<div class="lne-kpi-foot-note" style="margin-top:3px;">${esc(payload.destaques.note)}</div>` : ""}
          </div>`;
      }

      const firstQoq = kpis.find(k => k.qoqPair && k.qoqPair.x13Note);
      const kpiFootHtml = payload.kpiFootNote
        ? `<div class="lne-kpi-foot-note">${esc(payload.kpiFootNote)}</div>`
        : "";
      const hasSecondOnP2 = (rid === "LSPA" || rid === "CONAB" || rid === "COMEX" || rid === "ARRECADACAO") && Boolean(allCharts[1]);
      const chartH2 = hasSecondOnP2
        ? (rid === "LSPA" ? 218 : (rid === "CONAB" ? 212 : (rid === "ARRECADACAO" ? 216 : 254)))
        : (rid === "CONAB" ? 242 : (rid === "COMEX" ? 390 : (payload.destaques ? 320 : 390)));
      const chartH2b = hasSecondOnP2
        ? (rid === "LSPA" ? 218 : (rid === "CONAB" ? 242 : (rid === "ARRECADACAO" ? 216 : 254)))
        : 0;
      const ch0Html = firstChart ? renderLneChart(firstChart, chartH2, true, "#faf8f4") : "";
      const ch1Html = hasSecondOnP2 ? renderLneChart(allCharts[1], chartH2b, true, "#faf8f4") : "";

      return `
      <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
        <div class="lne-body-wrap" style="gap:${hasSecondOnP2 ? "7px" : "8.5px"};">
          ${renderLneRunningHead(payload, meta)}
          <div class="lne-kpi-strip">${kpiHtml}</div>
          ${kpiFootHtml}
          <div class="lne-prose-block">
            <p class="lne-prose" style="font-size:10.3px;line-height:1.38;">${esc(payload.analisePadrao.texto)}</p>
          </div>
          ${destaquesHtml}
          ${ch0Html}
          ${ch1Html}
          <div class="lne-page-foot-source">
            ${firstQoq ? `<div>*${esc(firstQoq.qoqPair.x13Note)}</div>` : ""}
            <div><strong>Fonte:</strong> ${esc(fonteTxt)}.</div>
          </div>
        </div>
        ${renderLneFooter("FLASH · " + meta.id, 2, tot, false)}
      </section>`;
    });

    // PÁGINA 3+ : GRÁFICOS RESTANTES, TABELAS E SEÇÕES ESPECÍFICAS POR BOLETIM
    if (rid === "LSPA") {
      // LSPA Pág 3: Milho Total + Arroz em Casca + Sorgo Granífero ampliados (Soja em Grão subiu para Pág 2)
      const lspaCharts3 = allCharts.slice(2, 5);
      const lspaH3 = lspaCharts3.length === 3 ? 232 : 166;
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="justify-content:space-between;gap:8px;">
            ${renderLneRunningHead(payload, meta)}
            ${lspaCharts3.map(c => renderLneChart(c, lspaH3, true)).join("")}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(footFonte(payload))}.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 3, tot, false)}
        </section>`);

      // LSPA Pág 4: Quadro Produtivo Completo + Prognóstico Oficial (ou ForecasTO) + Comentário do Analista (sem foto!)
      const hasProg = Boolean(payload.prognostico);
      const progTbl = hasProg ? {
        titulo: payload.prognostico.titulo,
        note: payload.prognostico.nota,
        cols: ["CULTURA", "PROGNÓSTICO (Mil Ton)", "VAR. VS. SAFRA ATUAL"],
        rows: payload.prognostico.rows.map(r => ({ grupo: r.grupo, produto: r.produto, proj: r.projTon, var: r.varPct }))
      } : null;
      pageFactories.push((tot) => `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:7px;">
            ${renderLneRunningHead(payload, meta)}
            ${renderLneTable(payload.table, true, "lne-table--compact")}
            ${progTbl ? renderLneTable(progTbl, true, "lne-table--compact") : (payload.forecastoBox ? renderForecastoBox(Object.assign({}, payload.forecastoBox, { serie: "FLASH", layoutId: meta.id, chartHeight: 168 }), opts) : "")}
            ${renderLneAnalystBlock({
              layoutId: meta.id,
              who: payload.analystBox.who,
              hook: payload.analystBox.hook,
              secretFull: payload.analystBox.secretFull,
              secretBullets: payload.analystBox.secretBullets,
              hideSource: true
            }, opts)}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(footFonte(payload))}. Séries históricas completas disponíveis no Banco de Dados.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 4, tot, false)}
        </section>`);
    } else if (rid === "PTL") {
      // PTL Pág 3: Leite Cru Adquirido Mensal + Preço Médio Trimestral + Tabela 3 Meses + Comentário do Analista
      const cM12 = allCharts[2];
      const cPrc = allCharts[3];
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:7px;">
            ${renderLneRunningHead(payload, meta)}
            ${cM12 ? renderLneChart(cM12, 160, true) : ""}
            ${cPrc ? renderLneChart(cPrc, 160, true) : ""}
            ${renderLneTable(payload.table, true, "lne-table--teal lne-table--compact")}
            ${renderLneAnalystBlock({
              layoutId: meta.id,
              blockClass: "lne-analyst-block lne-analyst-block--teal",
              kickerColor: "#0b3948",
              who: payload.analystBox.who,
              hook: payload.analystBox.hook,
              secretFull: payload.analystBox.secretFull,
              secretBullets: payload.analystBox.secretBullets,
              hideSource: true
            }, opts)}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(footFonte(payload))}.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 3, tot, false)}
        </section>`);
    } else if (rid === "CONAB") {
      // CONAB Pág 3: Participação do TO na Área Nacional (topo) + Tabela de Culturas + Comentário do Analista
      const cPart = allCharts[2];
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="justify-content:space-between;gap:8px;">
            ${renderLneRunningHead(payload, meta)}
            ${cPart ? renderLneChart(cPart, 232, true) : ""}
            ${renderLneTable(payload.table, true, "lne-table--compact")}
            ${payload.analystBox ? renderLneAnalystBlock({
              layoutId: meta.id,
              who: payload.analystBox.who,
              hook: payload.analystBox.hook,
              secretFull: payload.analystBox.secretFull,
              secretBullets: payload.analystBox.secretBullets,
              hideSource: true
            }, opts) : ""}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(footFonte(payload))}.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 3, tot, false)}
        </section>`);
    } else if (rid === "ARRECADACAO") {
      // ARRECADACAO Pág 3 (Branca): Participação do Agro (%) + Principais Setores ICMS (hbar) + Tabela + Analista
      const cSh = allCharts[2];
      const cSet = allCharts[3];
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="justify-content:space-between;gap:5.5px;">
            ${renderLneRunningHead(payload, meta)}
            ${cSh ? renderLneChart(cSh, 146, true, "#ffffff") : ""}
            ${cSet ? renderLneChart(cSet, 128, true, "#ffffff") : ""}
            ${renderLneTable(payload.table, true, "lne-table--compact")}
            ${payload.analystBox ? renderLneAnalystBlock({
              layoutId: meta.id,
              who: payload.analystBox.who,
              hook: payload.analystBox.hook,
              secretFull: payload.analystBox.secretFull,
              secretBullets: payload.analystBox.secretBullets,
              hideSource: true
            }, opts) : ""}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(footFonte(payload))}.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 3, tot, false)}
        </section>`);
    } else if (rid === "IPAR_TO") {
      const clamp01 = x => Math.max(0, Math.min(1, x));
      const lerpRgb = (a, b, t) => {
        const u = clamp01(t);
        const r = Math.round(a[0] + (b[0] - a[0]) * u);
        const g = Math.round(a[1] + (b[1] - a[1]) * u);
        const bl = Math.round(a[2] + (b[2] - a[2]) * u);
        return `rgb(${r},${g},${bl})`;
      };
      const iparMapColor = (v) => {
        const c0 = [242, 238, 228]; // #F2EEE4 neutro
        if (v === null || v === undefined || isNaN(v)) return "#F2EEE4";
        if (v >= 0) {
          const p2 = [188, 230, 210], p5 = [56, 165, 123], p10 = [11, 93, 69];
          if (v <= 2) return lerpRgb(c0, p2, v / 2);
          if (v <= 5) return lerpRgb(p2, p5, (v - 2) / 3);
          return lerpRgb(p5, p10, (Math.min(v, 10) - 5) / 5);
        } else {
          const a = Math.abs(v);
          const n2 = [242, 198, 191], n5 = [214, 104, 94], n10 = [143, 29, 36];
          if (a <= 2) return lerpRgb(c0, n2, a / 2);
          if (a <= 5) return lerpRgb(n2, n5, (a - 2) / 3);
          return lerpRgb(n5, n10, (Math.min(a, 10) - 5) / 5);
        }
      };
      const isDarkFill = (v) => Math.abs(Number(v) || 0) >= 4.4;

      // IPAR-TO Pág 3 (Branca): Ranking das 8 Microrregiões + Tabela Regional + Comentário do Analista
      const cRk = allCharts[2];
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="justify-content:space-between;gap:7.5px;">
            ${renderLneRunningHead(payload, meta)}
            ${cRk ? renderLneChart(cRk, 218, true, "#ffffff") : ""}
            ${renderLneTable(payload.table, true, "lne-table--compact")}
            ${payload.analystBox ? renderLneAnalystBlock({
              layoutId: meta.id,
              blockClass: "lne-analyst-block lne-analyst-block--teal",
              kickerColor: "#0b3948",
              who: payload.analystBox.who,
              hook: payload.analystBox.hook,
              secretFull: payload.analystBox.secretFull,
              secretBullets: payload.analystBox.secretBullets,
              hideSource: true
            }, opts) : ""}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(footFonte(payload))}.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 3, tot, false)}
        </section>`);

      // IPAR-TO Pág 4 (Creme): Mapa Regional das 8 Microrregiões (IBGE) em tela cheia editorial
      const mr = payload.mapRegional;
      if (mr && Array.isArray(mr.regions)) {
        // Coordenadas calibradas dentro da câmara mais ampla de cada microrregião (sem cruzar divisas)
        const regAnchor = {
          "Bico do Papagaio": [176, 67],
          "Araguaína": [147, 136],
          "Miracema do Tocantins": [108, 229],
          "Jalapão": [211, 263],
          "Porto Nacional": [149, 316],
          "Rio Formoso": [56, 362],
          "Gurupi": [123, 399],
          "Dianópolis": [204, 413]
        };
        const regPathsSvg = mr.regions.map((rg) => {
          const fillCol = iparMapColor(rg.varMom);
          return `<path d="${rg.d}" fill="${fillCol}" stroke="#faf8f4" stroke-width="1.45" stroke-linejoin="round"/>`;
        }).join("");
        const regLabelsSvg = mr.regions.map((rg) => {
          const darkTxt = isDarkFill(rg.varMom);
          const tCol = darkTxt ? "#ffffff" : "#0f2537";
          const halo = darkTxt ? "none" : "paint-order:stroke;stroke:rgba(255,255,255,0.72);stroke-width:2.0px;stroke-linejoin:round;";
          const pt = regAnchor[rg.name] || [Number(rg.cx), Number(rg.cy)];
          const lx = Number(pt[0]).toFixed(1);
          const ly = Number(pt[1]);
          const lines = (rg.name === "Bico do Papagaio")
            ? ["Bico do", "Papagaio"]
            : (rg.name === "Porto Nacional")
              ? ["Porto", "Nacional"]
              : (rg.name === "Rio Formoso")
                ? ["Rio", "Formoso"]
                : [rg.shortName || rg.name];
          const isSlender = (rg.name === "Porto Nacional" || rg.name === "Bico do Papagaio");
          const nmFontSz = isSlender ? "6.1" : "6.8";
          const valFontSz = isSlender ? "8.6" : "9.4";
          const nmDy = lines.length > 1 ? -9.5 : -4.5;
          const lineStep = isSlender ? 7.2 : 7.8;
          const nmTspans = lines.map((ln, idx) =>
            `<tspan x="${lx}" dy="${idx === 0 ? 0 : lineStep}">${esc(ln)}</tspan>`
          ).join("");
          const valDy = lines.length > 1 ? 8.2 : 6.2;
          return `
            <text x="${lx}" y="${ly + nmDy}" text-anchor="middle" fill="${tCol}" font-size="${nmFontSz}" font-weight="600" style="${halo}">${nmTspans}</text>
            <text x="${lx}" y="${ly + valDy}" text-anchor="middle" fill="${tCol}" font-size="${valFontSz}" font-weight="800" style="${halo}">${esc(rg.varMomLbl)}</text>`;
        }).join("");

        pageFactories.push((tot) => `
          <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
            <div class="lne-body-wrap" style="justify-content:space-between;gap:8px;">
              ${renderLneRunningHead(payload, meta)}
              <div>
                <span class="lne-kicker" style="color:#0b3948;">MICRORREGIÕES DO IBGE</span>
                <h2 class="lne-h2" style="font-size:18px;margin-top:2px;">${esc(mr.titulo)}</h2>
                <div style="font-size:9px;color:#475569;margin-top:1.5px;">${esc(mr.subtitulo)}</div>
              </div>
              <div class="lne-map-legend-wrap">
                <div class="lne-map-legend-top">
                  <span style="color:#8f1d24;">◀ Queda mensal</span>
                  <span style="color:#64748b;font-weight:600;">Estável (0%)</span>
                  <span style="color:#0b5d45;">Alta mensal ▶</span>
                </div>
                <svg viewBox="0 0 488 22" style="width:100%;height:22px;display:block;" aria-hidden="true">
                  <defs>
                    <linearGradient id="iparMapLegendGrad" x1="0%" y1="0%" x2="100%" y2="0%">
                      <stop offset="0%" stop-color="#8f1d24"/>
                      <stop offset="24%" stop-color="#d6685e"/>
                      <stop offset="40%" stop-color="#f2c6bf"/>
                      <stop offset="50%" stop-color="#f2eee4"/>
                      <stop offset="60%" stop-color="#bce6d2"/>
                      <stop offset="76%" stop-color="#38a57b"/>
                      <stop offset="100%" stop-color="#0b5d45"/>
                    </linearGradient>
                  </defs>
                  <rect x="0" y="1" width="488" height="8.5" rx="2" fill="url(#iparMapLegendGrad)" stroke="#d9d3c7" stroke-width="0.6"/>
                  <line x1="244" y1="0" x2="244" y2="11" stroke="#64748b" stroke-width="0.8"/>
                  <text x="1" y="20" font-size="7.2" font-weight="700" fill="#8f1d24" text-anchor="start">≤-10%</text>
                  <text x="117" y="20" font-size="7.2" font-weight="600" fill="#475569" text-anchor="middle">-5%</text>
                  <text x="195" y="20" font-size="7.0" font-weight="600" fill="#64748b" text-anchor="middle">-2%</text>
                  <text x="244" y="20" font-size="7.4" font-weight="700" fill="#0f2537" text-anchor="middle">0%</text>
                  <text x="293" y="20" font-size="7.0" font-weight="600" fill="#64748b" text-anchor="middle">+2%</text>
                  <text x="371" y="20" font-size="7.2" font-weight="600" fill="#475569" text-anchor="middle">+5%</text>
                  <text x="487" y="20" font-size="7.2" font-weight="700" fill="#0b5d45" text-anchor="end">≥+10%</text>
                </svg>
              </div>
              <div class="lne-map-stage">
                <svg viewBox="-14 6 338 484" role="img" aria-label="Mapa do IPAR-TO por microrregião do IBGE">
                  ${regPathsSvg}
                  ${regLabelsSvg}
                </svg>
              </div>
              <div class="lne-map-note">
                <strong>Nota:</strong> ${esc(mr.notaEscala)}
              </div>
              <div class="lne-page-foot-source">
                <strong>Fonte:</strong> ${esc(footFonte(payload))}; divisão oficial de microrregiões IBGE.
              </div>
            </div>
            ${renderLneFooter("FLASH · " + meta.id, 4, tot, false)}
          </section>`);
      }
    } else if (rid === "CNPJ" && payload.cagedSection) {
      // Mercado de Trabalho Pág 3 (Branca): Top 5 Ativos + Top 5 Saldo Mensal + Divisões Agropecuária + Analista CNPJs
      const chMunAtiv = allCharts[2];
      const chMunSaldo = allCharts[3];
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="justify-content:space-between;gap:7px;">
            ${renderLneRunningHead(payload, meta, payload.cnpjRefTag)}
            ${chMunAtiv ? renderLneChart(chMunAtiv, 164, true) : ""}
            ${chMunSaldo ? renderLneChart(chMunSaldo, 164, true) : ""}
            ${renderLneTable(payload.table, true, "lne-table--compact")}
            ${renderLneAnalystBlock({
              layoutId: meta.id,
              who: payload.analystBox.who,
              hook: payload.analystBox.hook,
              secretFull: payload.analystBox.secretFull,
              secretBullets: payload.analystBox.secretBullets,
              hideSource: true
            }, opts)}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> Receita Federal &amp; MDIC · Cadastro CNPJ e Mapa de Empresas.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 3, tot, false)}
        </section>`);

      // Mercado de Trabalho Pág 4 (Creme): ForecasTO CNPJs Agro + Análise da Previsão
      pageFactories.push((tot) => `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:11px;">
            ${renderLneRunningHead(payload, meta, payload.cnpjRefTag)}
            ${payload.forecastoBox ? renderForecastoBox(Object.assign({}, payload.forecastoBox, {
              serie: "FLASH", layoutId: meta.id, chartHeight: 372, blurType: "cone"
            }), opts) : ""}
            <div style="border-left:2.5px solid #0b3948;padding:3px 0 3px 10px;font-size:9.3px;line-height:1.42;color:#334155;">
              <strong style="color:#0f2537;">Como ler a projeção:</strong> a linha pontilhada amarela indica a trajetória central esperada; a faixa interna concentra 50% dos cenários mais prováveis e a faixa externa delimita 95% de confiança estatística.
            </div>
            ${payload.forecastAnalysis ? renderLneAnalystBlock({
              layoutId: meta.id, title: "ANÁLISE DA PREVISÃO", kickerColor: "#0b3948",
              blockClass: "lne-forecast-analysis-block", recurso: "analise_previsao",
              who: payload.forecastAnalysis.who, hook: payload.forecastAnalysis.hook,
              secretFull: payload.forecastAnalysis.secretFull, secretBullets: payload.forecastAnalysis.secretBullets,
              hideSource: true
            }, opts) : ""}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> Receita Federal · Cadastro CNPJ (Cálculos preditivos ForecasTO).
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 4, tot, false)}
        </section>`);

      // Mercado de Trabalho Pág 5 (Branca): Novo CAGED (Emprego Formal Geral + Agropecuária) + Comentário Analista Emprego
      const cg = payload.cagedSection;
      pageFactories.push((tot) => `
        <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:7.5px;">
            ${renderLneRunningHead(payload, meta, cg.refTag, payload.runningTitleCaged)}
            <div class="lne-kpi-strip-3">${(cg.kpis || []).map(renderLneHighlightCol).join("")}</div>
            <div class="lne-prose-block">
              <p class="lne-prose" style="font-size:10.1px;line-height:1.38;">${esc(cg.padraoTexto)}</p>
            </div>
            ${cg.chartAdmDesl ? renderLneChart(cg.chartAdmDesl, 220, true, "#ffffff") : ""}
            ${cg.tableSetores ? renderLneTable(cg.tableSetores, true, "lne-table--compact") : ""}
            ${cg.analystBox ? renderLneAnalystBlock({
              layoutId: meta.id,
              recurso: "comentario_caged",
              who: cg.analystBox.who,
              hook: cg.analystBox.hook,
              secretFull: cg.analystBox.secretFull,
              secretBullets: cg.analystBox.secretBullets,
              hideSource: true
            }, opts) : ""}
            <div class="lne-page-foot-source">
              ${cg.x13NotaCurta ? `<div>*${esc(cg.x13NotaCurta)}</div>` : ""}
              <div><strong>Fonte:</strong> MTE · Novo CAGED.</div>
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 5, tot, false)}
        </section>`);

      // Mercado de Trabalho Pág 6 (Creme): ForecasTO Emprego Formal na Agropecuária + Análise da Previsão
      pageFactories.push((tot) => `
        <section class="lne-page" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:11px;">
            ${renderLneRunningHead(payload, meta, cg.refTag, payload.runningTitleCaged)}
            ${payload.forecastoTrabalhoBox ? renderForecastoBox(Object.assign({}, payload.forecastoTrabalhoBox, {
              serie: "FLASH", layoutId: meta.id, chartHeight: 372, blurType: "cone", recurso: "forecasto_trabalho"
            }), opts) : ""}
            <div style="border-left:2.5px solid #0b3948;padding:3px 0 3px 10px;font-size:9.3px;line-height:1.42;color:#334155;">
              <strong style="color:#0f2537;">Como ler a projeção:</strong> série mensal de vínculos formais na Agropecuária via Novo CAGED; a linha amarela e os cones indicam o intervalo estatístico esperado para os próximos meses.
            </div>
            ${payload.forecastoTrabalhoAnalysis ? renderLneAnalystBlock({
              layoutId: meta.id, title: "ANÁLISE DA PREVISÃO", kickerColor: "#0b3948",
              blockClass: "lne-forecast-analysis-block", recurso: "analise_previsao_trabalho",
              who: payload.forecastoTrabalhoAnalysis.who, hook: payload.forecastoTrabalhoAnalysis.hook,
              secretFull: payload.forecastoTrabalhoAnalysis.secretFull, secretBullets: payload.forecastoTrabalhoAnalysis.secretBullets,
              hideSource: true
            }, opts) : ""}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> MTE · Novo CAGED (Estimativa de estoque e ForecasTO Lastro Norte).
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, 6, tot, false)}
        </section>`);
    } else {
      // ABATE, POG, COMEX: Página 3 padrão com gráficos restantes + tabela (quando há) e fonte única no rodapé
      const page3Charts = (rid === "COMEX") ? allCharts.slice(2) : remCharts;
      let idxCh = 0;
      let tableDone = false;
      const dataRowN = (payload.table && payload.table.rows)
        ? payload.table.rows.filter(r => r.grupo !== "subhead").length
        : 0;
      while (idxCh < page3Charts.length) {
        const rem = page3Charts.length - idxCh;
        const fonteTxt = footFonte(payload);
        if (rem === 3 && payload.table && !tableDone && dataRowN <= 9) {
          const c1 = page3Charts[idxCh], c2 = page3Charts[idxCh + 1], c3 = page3Charts[idxCh + 2];
          const pgIdx = pageFactories.length + 1;
          const isComex3 = (rid === "COMEX");
          const ch1 = isComex3 ? 240 : 150;
          const ch2 = isComex3 ? 134 : 150;
          const ch3 = isComex3 ? 134 : 150;
          pageFactories.push((tot) => `
            <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
              <div class="lne-body-wrap" style="justify-content:space-between;gap:5.5px;">
                ${renderLneRunningHead(payload, meta)}
                ${renderLneChart(c1, ch1, true, "#ffffff")}
                ${renderLneChart(c2, ch2, true, "#ffffff")}
                ${renderLneChart(c3, ch3, true, "#ffffff")}
                ${renderLneTable(payload.table, true, isComex3 ? "lne-table--compact" : "")}
                <div class="lne-page-foot-source">
                  <strong>Fonte:</strong> ${esc(fonteTxt)}.
                </div>
              </div>
              ${renderLneFooter("FLASH · " + meta.id, pgIdx, tot, false)}
            </section>`);
          idxCh += 3;
          tableDone = true;
        } else if (rem === 3 && !payload.table) {
          const c1 = page3Charts[idxCh], c2 = page3Charts[idxCh + 1], c3 = page3Charts[idxCh + 2];
          const pgIdx = pageFactories.length + 1;
          const ch3Empty = (rid === "POG") ? 236 : 226;
          pageFactories.push((tot) => `
            <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
              <div class="lne-body-wrap" style="justify-content:space-between;gap:8px;">
                ${renderLneRunningHead(payload, meta)}
                ${renderLneChart(c1, ch3Empty, true)}
                ${renderLneChart(c2, ch3Empty, true)}
                ${renderLneChart(c3, ch3Empty, true)}
                <div class="lne-page-foot-source">
                  <strong>Fonte:</strong> ${esc(fonteTxt)}.
                </div>
              </div>
              ${renderLneFooter("FLASH · " + meta.id, pgIdx, tot, false)}
            </section>`);
          idxCh += 3;
        } else if (rem === 2 && payload.table && !tableDone) {
          const c1 = page3Charts[idxCh], c2 = page3Charts[idxCh + 1];
          const pgIdx = pageFactories.length + 1;
          const h1 = (rid === "CONAB") ? 202 : (rid === "COMEX" ? 215 : 195);
          const h2 = (c2.tipo === "hbar") ? (rid === "COMEX" ? 172 : 152) : ((rid === "CONAB") ? 192 : 195);
          pageFactories.push((tot) => `
            <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
              <div class="lne-body-wrap" style="justify-content:space-between;gap:7px;">
                ${renderLneRunningHead(payload, meta)}
                ${renderLneChart(c1, h1, true)}
                ${renderLneChart(c2, h2, true)}
                ${renderLneTable(payload.table, true, "lne-table--compact")}
                <div class="lne-page-foot-source">
                  <strong>Fonte:</strong> ${esc(fonteTxt)}.
                </div>
              </div>
              ${renderLneFooter("FLASH · " + meta.id, pgIdx, tot, false)}
            </section>`);
          idxCh += 2;
          tableDone = true;
        } else {
          const ch = page3Charts[idxCh];
          const pgIdx = pageFactories.length + 1;
          pageFactories.push((tot) => `
            <section class="lne-page lne-page--white" data-serie="FLASH" data-layout="${meta.id}">
              <div class="lne-body-wrap" style="justify-content:space-between;">
                ${renderLneRunningHead(payload, meta)}
                ${renderLneChart(ch, 390, true)}
                <div class="lne-page-foot-source">
                  <strong>Fonte:</strong> ${esc(fonteTxt)}.
                </div>
              </div>
              ${renderLneFooter("FLASH · " + meta.id, pgIdx, tot, false)}
            </section>`);
          idxCh += 1;
        }
      }
    }

    // PÁGINA 4 DE FECHAMENTO ANALÍTICO (ABATE, PTL, POG, CONAB, COMEX — Mercado de Trabalho e LSPA já criaram suas páginas)
    if (rid !== "LSPA" && !(rid === "CNPJ" && payload.cagedSection)) {
      const pgIdx = pageFactories.length + 1;
      const fonteTxt = footFonte(payload);
      const hasForecastPageLayout = Boolean(payload.forecastAnalysis);
      const topAnalystAlreadyPlaced = (rid === "ABATE" || rid === "PTL" || rid === "POG" || rid === "CONAB" || rid === "ARRECADACAO" || rid === "IPAR_TO");
      const topBlock = (topAnalystAlreadyPlaced || !payload.analystBox)
        ? ""
        : renderLneAnalystBlock({
            layoutId: meta.id,
            who: payload.analystBox.who,
            hook: payload.analystBox.hook,
            secretFull: payload.analystBox.secretFull,
            secretBullets: payload.analystBox.secretBullets,
            hideSource: true
          }, opts);
      const bottomBlock = (hasForecastPageLayout && payload.forecastAnalysis)
        ? renderLneAnalystBlock({
            layoutId: meta.id,
            title: "ANÁLISE DA PREVISÃO",
            kickerColor: "#0b3948",
            blockClass: "lne-forecast-analysis-block",
            recurso: "analise_previsao",
            who: payload.forecastAnalysis.who || "ForecasTO · Leitura Preditiva",
            hook: payload.forecastAnalysis.hook,
            secretFull: payload.forecastAnalysis.secretFull,
            secretBullets: payload.forecastAnalysis.secretBullets,
            hideSource: true
          }, opts)
        : "";
      const fHeight = (topBlock && bottomBlock) ? (rid === "COMEX" ? 206 : 215) : (hasForecastPageLayout ? ((rid === "ARRECADACAO" || rid === "IPAR_TO") ? 384 : 350) : 320);
      const forecastPageCls = (pgIdx % 2 === 1) ? "lne-page--white" : "";
      pageFactories.push((tot) => `
        <section class="lne-page ${forecastPageCls}" data-serie="FLASH" data-layout="${meta.id}">
          <div class="lne-body-wrap" style="gap:${(topBlock && bottomBlock) ? (rid === "COMEX" ? "7px" : "9px") : (hasForecastPageLayout ? "11px" : "16px")};">
            ${renderLneRunningHead(payload, meta)}
            ${topBlock}
            ${payload.forecastoBox ? renderForecastoBox(Object.assign({}, payload.forecastoBox, {
              serie: "FLASH",
              layoutId: meta.id,
              chartHeight: fHeight,
              blurType: "cone"
            }), opts) : ""}
            <div style="border-left:2.5px solid #0b3948;padding:3px 0 3px 10px;font-size:9.1px;line-height:1.40;color:#334155;">
              <strong style="color:#0f2537;">Como ler a projeção:</strong> a linha pontilhada amarela indica a trajetória central esperada; a faixa interna concentra 50% dos cenários mais prováveis e a faixa externa delimita 95% de confiança estatística.
            </div>
            ${bottomBlock}
            <div class="lne-page-foot-source">
              <strong>Fonte:</strong> ${esc(fonteTxt)}.
            </div>
          </div>
          ${renderLneFooter("FLASH · " + meta.id, pgIdx, tot, false)}
        </section>`);
    }

    // PÁGINA FINAL: METODOLOGIA DA PESQUISA & CHAMADA EDITORIAL
    const pgSourceIdx = pageFactories.length + 1;
    pageFactories.push((tot) => renderLneSourcePage(payload, meta, pgSourceIdx, tot, opts));

    const totalPages = pageFactories.length;
    return pageFactories.map(fn => fn(totalPages)).join("\n");
  }

  // API Pública
  global.LN_BOLETIM_ENGINE = {
    CATALOG_30: CATALOG_30,
    buildFlashPrototypeHtml: buildFlashPrototypeHtml,
    buildFlashFromPayload: buildFlashFromPayload,
    buildZoomPrototypeHtml: buildZoomPrototypeHtml,
    buildForecastPrototypeHtml: buildForecastPrototypeHtml,
    renderCatalogLayoutPages: renderCatalogLayoutPages
  };

})(typeof window !== "undefined" ? window : this);
