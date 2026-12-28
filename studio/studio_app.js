/* ==============================================================================
   LASTRO NORTE STUDIO — CONTROLADOR DO EDITOR VISUAL E DO GERENCIADOR DE FEEDS
   ============================================================================== */

(function () {
  "use strict";

  const R = window.LNFeedRenderer;
  const S = window.LNStudioStorage;

  const state = {
    env: "editor", // "editor" | "manager"
    post: R.buildBlankPost("01"),
    selectedBlockId: null,
    publicacoes: [],
    rascunhos: [],
    imagens: [],
    undoStack: [],
    redoStack: [],
    dragIndex: null,
    editingChartBlockId: null,
    editingTableBlockId: null,
    galleryTarget: null, // "capa" | blockId
    pendingDelete: null,
    chartModalData: null,
    tableModalData: null,
    chartPreviewInstance: null,
    managerFilters: {
      search: "",
      tema: "ALL",
      status: "ALL",
      autor: "ALL",
      layout: "ALL",
      dateFrom: "",
      dateTo: "",
      period: "all",
      sort: "date_desc"
    }
  };

  function toast(msg, kind) {
    const box = document.getElementById("st-toast-box");
    const el = document.createElement("div");
    el.className = "st-toast " + (kind || "");
    el.textContent = msg;
    box.appendChild(el);
    setTimeout(() => { if (el.parentNode) el.parentNode.removeChild(el); }, kind === "err" ? 9000 : 4200);
  }

  function pushUndo() {
    state.undoStack.push(JSON.stringify(state.post));
    if (state.undoStack.length > 35) state.undoStack.shift();
    state.redoStack = [];
  }

  function doUndo() {
    if (!state.undoStack.length) return;
    state.redoStack.push(JSON.stringify(state.post));
    state.post = JSON.parse(state.undoStack.pop());
    syncCoreInputsFromPost();
    renderCanvas();
  }

  function doRedo() {
    if (!state.redoStack.length) return;
    state.undoStack.push(JSON.stringify(state.post));
    state.post = JSON.parse(state.redoStack.pop());
    syncCoreInputsFromPost();
    renderCanvas();
  }

  function slugify(str) {
    return String(str || "materia")
      .normalize("NFD").replace(/[\u0300-\u036f]/g, "")
      .toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "").slice(0, 48) || "materia";
  }

  function resolveStudioImg(src) {
    return S.resolveImageForStudio(src);
  }

  function resolveStudioImgFallback(src) {
    return typeof S.resolveImageFallback === "function" ? S.resolveImageFallback(src) : "";
  }

  // Garante que as imagens no canvas usem URL legível pelo Studio (sem alterar o valor salvo no JSON)
  function hydrateImageUrlsInDom(rootEl) {
    if (!rootEl) return;
    Array.from(rootEl.querySelectorAll(".ln-blk-imagem-frame img")).forEach(img => {
      const rawSrc = img.getAttribute("src") || "";
      if (rawSrc && !/^(https?:|data:|blob:)/i.test(rawSrc)) {
        const fb = resolveStudioImgFallback(rawSrc);
        if (fb) {
          img.onerror = function () {
            if (!this.dataset.fbTried) { this.dataset.fbTried = "1"; this.src = fb; }
          };
        }
        img.src = resolveStudioImg(rawSrc);
      }
    });
  }

  // ============================================================================
  // 1. AUTENTICAÇÃO E SINCRONIZAÇÃO DE DADOS
  // ============================================================================
  function updateConnectionUI(connected) {
    const pill = document.getElementById("btn-conn-status");
    const mode = S.getMode();
    if (connected) {
      pill.classList.remove("offline");
      pill.textContent = mode === "local" ? "● Modo Local (Repositório)" : "● Online (GitHub API)";
    } else {
      pill.classList.add("offline");
      pill.textContent = "Configurar Acesso";
    }
  }

  async function loadStudioData() {
    const data = await S.loadAllData();
    state.publicacoes = Array.isArray(data.publicacoes) ? data.publicacoes : [];
    state.rascunhos = Array.isArray(data.rascunhos) ? data.rascunhos : [];
    state.imagens = Array.isArray(data.imagens) ? data.imagens : [];
    renderManagerFiltersOptions();
    if (state.env === "manager") renderManagerList();
  }

  async function initAuthAndBoot() {
    const mode = await S.initMode();
    const cfg = S.getConfig();
    document.getElementById("auth-owner").value = cfg.owner;
    document.getElementById("auth-repo").value = cfg.repo;
    document.getElementById("auth-branch").value = cfg.branch;
    document.getElementById("auth-token").value = cfg.token || "";
    document.getElementById("auth-editor-name").value = cfg.editorName || "";
    document.getElementById("auth-auto-push").checked = cfg.autoGitPush !== false;

      if (state.env === "analytics") {
        document.getElementById("modal-auth").classList.add("st-hidden");
      }
      if (mode === "local") {
      document.getElementById("auth-local-banner").classList.remove("st-hidden");
      document.getElementById("auth-github-fields").classList.add("st-hidden");
      document.getElementById("auth-local-push-opt").classList.remove("st-hidden");
      document.getElementById("modal-auth").classList.add("st-hidden");
      updateConnectionUI(true);
      try {
        await loadStudioData();
        toast("Conectado ao Servidor Local da Redação.", "ok");
      } catch (e) {
        toast("Erro ao ler dados locais: " + e.message, "err");
      }
      return;
    }

    if (cfg.token) {
      try {
        await S.testConnection(cfg);
        document.getElementById("modal-auth").classList.add("st-hidden");
        updateConnectionUI(true);
        await loadStudioData();
        if (state.env === "analytics" && window.LNAnalyticsPanel) window.LNAnalyticsPanel.onTabActivated();
        return;
      } catch (_) {
        updateConnectionUI(false);
      }
    }
  }

  document.getElementById("btn-conn-status").addEventListener("click", () => {
    document.getElementById("btn-auth-close").classList.remove("st-hidden");
    document.getElementById("modal-auth").classList.remove("st-hidden");
  });
  document.getElementById("btn-auth-close").addEventListener("click", () => {
    document.getElementById("modal-auth").classList.add("st-hidden");
  });
  document.getElementById("btn-auth-connect").addEventListener("click", async () => {
    const errEl = document.getElementById("auth-error-msg");
    errEl.classList.add("st-hidden");
    const nextCfg = {
      owner: document.getElementById("auth-owner").value.trim(),
      repo: document.getElementById("auth-repo").value.trim(),
      branch: document.getElementById("auth-branch").value.trim() || "main",
      token: document.getElementById("auth-token").value.trim(),
      editorName: document.getElementById("auth-editor-name").value.trim() || "Equipe Econômica Lastro Norte",
      autoGitPush: document.getElementById("auth-auto-push").checked
    };
    try {
      await S.testConnection(nextCfg);
      updateConnectionUI(true);
      await loadStudioData();
      document.getElementById("modal-auth").classList.add("st-hidden");
      if (state.env === "analytics" && window.LNAnalyticsPanel) window.LNAnalyticsPanel.onTabActivated();
      toast("Conexão estabelecida e bases carregadas!", "ok");
    } catch (e) {
      errEl.textContent = e.message;
      errEl.classList.remove("st-hidden");
    }
  });

  // ============================================================================
  // 2. CAMPOS CORE TRAVADOS & SELETOR DE 11 LAYOUTS
  // ============================================================================
  function initStaticCoreSelects() {
    const temaSel = document.getElementById("core-tema");
    temaSel.innerHTML = '<option value="">— Selecione o Tema obrigatório —</option>' +
      R.THEMES.map(t => `<option value="${R.escHtml(t)}">${R.escHtml(t)}</option>`).join("");

    const autSel = document.getElementById("core-autor-preset");
    autSel.innerHTML = '<option value="">— Selecione —</option>' +
      R.AUTHORS_PRESETS.map(a => `<option value="${R.escHtml(a.nome)}">${R.escHtml(a.nome)}</option>`).join("") +
      '<option value="__OUTRO__">Outro autor...</option>';

    const picker = document.getElementById("studio-layouts-picker");
    const ids = Object.keys(R.LAYOUTS).sort();
    picker.innerHTML = ids.map(lid => {
      const l = R.LAYOUTS[lid];
      const spanCls = lid === "11" ? " span-2" : "";
      return `
        <button type="button" class="st-lay-card${spanCls}" data-layout-pick="${lid}" title="${R.escHtml(l.descricao)}">
          ${l.svg}
          <strong>Layout ${lid}${lid === "11" ? " • Destaque" : ""}</strong>
          <span>${R.escHtml(l.nome)}</span>
        </button>`;
    }).join("");

    Array.from(picker.querySelectorAll(".st-lay-card")).forEach(btn => {
      btn.addEventListener("click", () => {
        const lid = btn.getAttribute("data-layout-pick");
        if (!lid) return;
        pushUndo();
        R.applyLayoutPresetToPost(state.post, lid);
        state.selectedBlockId = state.post.blocos[0] ? state.post.blocos[0].id : null;
        renderLayoutsPickerActive();
        renderCanvas();
        updateEditorStatusChip();
        toast(`Layout ${lid} (${R.LAYOUTS[lid].nome}) aplicado preservando seu conteúdo.`, "ok");
      });
    });
  }

  function renderLayoutsPickerActive() {
    const cur = state.post.layout_base || "01";
    Array.from(document.querySelectorAll("#studio-layouts-picker .st-lay-card")).forEach(btn => {
      btn.classList.toggle("active", btn.getAttribute("data-layout-pick") === cur);
    });
  }

  function updateEditorStatusChip() {
    const chip = document.getElementById("editor-status-chip");
    const lay = state.post.layout_base || "01";
    if (state.post.status === "published") {
      chip.className = "st-status-chip published";
      chip.textContent = `Publicado no Site • Layout ${lay}`;
      document.getElementById("btn-publicar-site").textContent = "Atualizar Publicação";
    } else {
      chip.className = "st-status-chip draft";
      const label = state.post.titulo ? "Rascunho em Edição" : "Novo Feed em Branco";
      chip.textContent = `${label} • Layout ${lay}`;
      document.getElementById("btn-publicar-site").textContent = "Publicar no Site Oficial";
    }
  }

  function syncCoreInputsFromPost() {
    const p = state.post;
    document.getElementById("core-tema").value = p.tema || "";
    document.getElementById("core-data").value = p.data_iso || new Date().toISOString().slice(0, 10);
    document.getElementById("core-cargo").value = p.cargo_autor || "";
    document.getElementById("core-titulo").value = p.titulo || "";
    document.getElementById("core-subtitulo").value = p.subtitulo || "";
    document.getElementById("core-tags").value = Array.isArray(p.tags) ? p.tags.join(", ") : "";

    const presetNames = R.AUTHORS_PRESETS.map(a => a.nome);
    const autSel = document.getElementById("core-autor-preset");
    const customWrap = document.getElementById("core-autor-custom-wrap");
    if (!p.autor) {
      autSel.value = "";
      customWrap.classList.add("st-hidden");
      document.getElementById("core-autor-custom").value = "";
    } else if (presetNames.includes(p.autor)) {
      autSel.value = p.autor;
      customWrap.classList.add("st-hidden");
    } else {
      autSel.value = "__OUTRO__";
      customWrap.classList.remove("st-hidden");
      document.getElementById("core-autor-custom").value = p.autor;
    }

    const capaEl = document.getElementById("core-capa-preview");
    if (p.capa_url) {
      const fb = resolveStudioImgFallback(p.capa_url);
      capaEl.dataset.fbTried = "";
      capaEl.onerror = fb ? function () {
        if (!this.dataset.fbTried) { this.dataset.fbTried = "1"; this.src = fb; }
      } : null;
      capaEl.src = resolveStudioImg(p.capa_url);
      capaEl.style.visibility = "visible";
    } else {
      capaEl.onerror = null;
      capaEl.removeAttribute("src");
      capaEl.style.visibility = "hidden";
    }
    renderLayoutsPickerActive();
    updateEditorStatusChip();
  }

  function bindCoreInputEvents() {
    const syncTextHeaderLive = () => {
      const h1 = document.querySelector("#editor-canvas-sheet .ln-mag-core-title");
      const sub = document.querySelector("#editor-canvas-sheet .ln-mag-core-sub");
      const kicker = document.querySelector("#editor-canvas-sheet .ln-mag-core-kicker");
      const pill = document.querySelector("#editor-canvas-sheet .ln-mag-tema-pill");
      const byline = document.querySelector("#editor-canvas-sheet .ln-mag-core-byline");
      if (h1) h1.textContent = state.post.titulo || "Sem título definido";
      if (kicker) kicker.textContent = state.post.tema || "Tema obrigatório";
      if (pill) pill.textContent = state.post.tema || "Tema";
      if (sub) sub.textContent = state.post.subtitulo || "";
      if (byline) {
        const dtExt = state.post.data_extenso || R.formatDatePt(state.post.data_iso);
        byline.innerHTML = `${state.post.autor ? `<span>Por <strong>${R.escHtml(state.post.autor)}</strong>${state.post.cargo_autor ? ` • ${R.escHtml(state.post.cargo_autor)}` : ""}</span>` : ""}${dtExt ? `<span>Publicado em ${R.escHtml(dtExt)}</span>` : ""}`;
      }
    };

    document.getElementById("core-tema").addEventListener("change", e => {
      state.post.tema = e.target.value;
      e.target.classList.remove("st-invalid");
      syncTextHeaderLive();
    });
    document.getElementById("core-data").addEventListener("change", e => {
      state.post.data_iso = e.target.value;
      state.post.data_extenso = R.formatDatePt(e.target.value);
      syncTextHeaderLive();
    });
    document.getElementById("core-autor-preset").addEventListener("change", e => {
      const v = e.target.value;
      const customWrap = document.getElementById("core-autor-custom-wrap");
      if (v === "__OUTRO__") {
        customWrap.classList.remove("st-hidden");
        state.post.autor = document.getElementById("core-autor-custom").value.trim();
      } else {
        customWrap.classList.add("st-hidden");
        state.post.autor = v;
        const found = R.AUTHORS_PRESETS.find(a => a.nome === v);
        if (found) {
          state.post.cargo_autor = found.cargo;
          document.getElementById("core-cargo").value = found.cargo;
        }
      }
      e.target.classList.remove("st-invalid");
      syncTextHeaderLive();
    });
    document.getElementById("core-autor-custom").addEventListener("input", e => {
      state.post.autor = e.target.value;
      syncTextHeaderLive();
    });
    document.getElementById("core-cargo").addEventListener("input", e => {
      state.post.cargo_autor = e.target.value;
      syncTextHeaderLive();
    });
    document.getElementById("core-titulo").addEventListener("input", e => {
      state.post.titulo = e.target.value;
      e.target.classList.remove("st-invalid");
      syncTextHeaderLive();
    });
    document.getElementById("core-subtitulo").addEventListener("input", e => {
      state.post.subtitulo = e.target.value;
      renderCanvas();
    });
    document.getElementById("core-tags").addEventListener("input", e => {
      state.post.tags = e.target.value.split(",").map(s => s.trim()).filter(Boolean);
      renderCanvas();
    });
  }

  // ============================================================================
  // 3. CANVAS WYSIWYG, DRAG-AND-DROP, REDIMENSIONAMENTO E INSPETOR
  // ============================================================================
  const BLOCK_LABELS = {
    texto: "Texto",
    intertitulo: "Intertítulo",
    imagem: "Imagem",
    caixa: "Caixa Destaque",
    citacao: "Citação",
    kpi: "KPI",
    grafico: "Gráfico",
    tabela: "Mini Tabela",
    cta: "Botão CTA",
    divisor: "Divisor"
  };

  function blockWrapperTemplate(blk, idx, span, innerHtml) {
    const isSel = blk.id === state.selectedBlockId ? " selected" : "";
    const widthBtns = [3, 4, 6, 8, 12].map(c =>
      `<button type="button" class="st-mini-btn${span === c ? " active" : ""}" data-set-col="${c}" title="Largura ${c} de 12 colunas">${c === 12 ? "Total" : c + "/12"}</button>`
    ).join("");

    let extraActions = "";
    if (blk.tipo === "imagem") {
      extraActions = `<div class="st-img-edit-actions">
        <button type="button" class="st-btn st-btn-primary st-btn-sm" data-blk-action="upload-img">Enviar Imagem do PC</button>
        <button type="button" class="st-btn st-btn-draft st-btn-sm" data-blk-action="gallery-img">Escolher do Acervo</button>
      </div>`;
    } else if (blk.tipo === "grafico") {
      extraActions = `<div class="st-data-edit-actions">
        <button type="button" class="st-btn st-btn-primary st-btn-sm" data-blk-action="edit-chart">Editar Dados do Gráfico</button>
      </div>`;
    } else if (blk.tipo === "tabela") {
      extraActions = `<div class="st-data-edit-actions">
        <button type="button" class="st-btn st-btn-primary st-btn-sm" data-blk-action="edit-table">Editar Células da Tabela</button>
      </div>`;
    }

    const canResizeH = (blk.tipo === "imagem" || blk.tipo === "grafico" || blk.tipo === "caixa" || blk.tipo === "kpi");
    return `
      <div class="ln-blk-cell ln-col-${span} st-blk-wrap${isSel}" data-block-id="${R.escHtml(blk.id)}" data-block-idx="${idx}" draggable="true">
        <div class="st-blk-ctrlbar">
          <div class="st-blk-ctrl-left">
            <span class="st-drag-handle" title="Arraste para mover">⋮⋮</span>
            <span class="st-blk-badge">${R.escHtml(BLOCK_LABELS[blk.tipo] || blk.tipo)}</span>
            ${widthBtns}
          </div>
          <div class="st-blk-ctrl-right">
            <button type="button" class="st-mini-btn" data-blk-action="up" title="Mover para cima">↑</button>
            <button type="button" class="st-mini-btn" data-blk-action="down" title="Mover para baixo">↓</button>
            <button type="button" class="st-mini-btn" data-blk-action="dup" title="Duplicar bloco">⧉</button>
            <button type="button" class="st-mini-btn del" data-blk-action="del" title="Remover bloco">✕</button>
          </div>
        </div>
        ${innerHtml}
        ${extraActions}
        ${canResizeH ? `<div class="st-resize-h" data-resize-h="${R.escHtml(blk.id)}" title="Arraste verticalmente para aumentar ou diminuir altura"></div>` : ""}
        <div class="st-resize-w" data-resize-w="${R.escHtml(blk.id)}" title="Arraste horizontalmente para ajustar largura (3 a 12 colunas)"></div>
      </div>`;
  }

  function renderCanvas() {
    const stage = document.getElementById("editor-canvas-sheet");
    R.renderPost(stage, state.post, {
      editable: true,
      imgPrefix: "",
      renderBlockWrapper: blockWrapperTemplate
    });
    hydrateImageUrlsInDom(stage);
    bindCanvasInteractions(stage);
    renderBlockInspector();
  }

  function bindCanvasInteractions(stage) {
    // Seleção de bloco + Edição inline persistida em tempo real
    Array.from(stage.querySelectorAll(".st-blk-wrap")).forEach(wrap => {
      const blkId = wrap.getAttribute("data-block-id");
      const blkIdx = parseInt(wrap.getAttribute("data-block-idx"), 10);
      const blk = state.post.blocos.find(b => b.id === blkId);
      if (!blk) return;

      wrap.addEventListener("mousedown", () => {
        if (state.selectedBlockId !== blkId) {
          state.selectedBlockId = blkId;
          Array.from(stage.querySelectorAll(".st-blk-wrap")).forEach(w => w.classList.toggle("selected", w.getAttribute("data-block-id") === blkId));
          renderBlockInspector();
        }
      });

      // Evita arrastar enquanto edita texto
      Array.from(wrap.querySelectorAll("[contenteditable='true']")).forEach(ed => {
        ed.addEventListener("focus", () => wrap.setAttribute("draggable", "false"));
        ed.addEventListener("blur", () => wrap.setAttribute("draggable", "true"));
        ed.addEventListener("input", () => {
          const fld = ed.getAttribute("data-field");
          if (!fld) return;
          if (ed.classList.contains("ln-ed-rich")) {
            blk.dados[fld] = ed.innerHTML;
          } else {
            blk.dados[fld] = ed.textContent;
          }
        });
      });

      // Botões de largura (3, 4, 6, 8, 12 colunas)
      Array.from(wrap.querySelectorAll("[data-set-col]")).forEach(btn => {
        btn.addEventListener("click", ev => {
          ev.stopPropagation();
          pushUndo();
          blk.colSpan = parseInt(btn.getAttribute("data-set-col"), 10);
          state.post.layout_customizado = true;
          renderCanvas();
        });
      });

      // Ações do bloco (Subir, Descer, Duplicar, Excluir, Upload, Acervo, Gráfico, Tabela)
      Array.from(wrap.querySelectorAll("[data-blk-action]")).forEach(btn => {
        btn.addEventListener("click", ev => {
          ev.stopPropagation();
          const act = btn.getAttribute("data-blk-action");
          if (act === "up" && blkIdx > 0) {
            pushUndo();
            const tmp = state.post.blocos[blkIdx - 1];
            state.post.blocos[blkIdx - 1] = state.post.blocos[blkIdx];
            state.post.blocos[blkIdx] = tmp;
            renderCanvas();
          } else if (act === "down" && blkIdx < state.post.blocos.length - 1) {
            pushUndo();
            const tmp = state.post.blocos[blkIdx + 1];
            state.post.blocos[blkIdx + 1] = state.post.blocos[blkIdx];
            state.post.blocos[blkIdx] = tmp;
            renderCanvas();
          } else if (act === "dup") {
            pushUndo();
            const copy = JSON.parse(JSON.stringify(blk));
            copy.id = R.nextBlockId();
            state.post.blocos.splice(blkIdx + 1, 0, copy);
            state.selectedBlockId = copy.id;
            renderCanvas();
          } else if (act === "del") {
            pushUndo();
            state.post.blocos.splice(blkIdx, 1);
            if (state.selectedBlockId === blkId) state.selectedBlockId = null;
            renderCanvas();
          } else if (act === "upload-img") {
            state.galleryTarget = blkId;
            document.getElementById("hidden-block-img-input").click();
          } else if (act === "gallery-img") {
            openGalleryModal(blkId);
          } else if (act === "edit-chart") {
            openChartModal(blkId);
          } else if (act === "edit-table") {
            openTableModal(blkId);
          }
        });
      });

      // Drag and Drop de reordenação
      wrap.addEventListener("dragstart", ev => {
        state.dragIndex = blkIdx;
        ev.dataTransfer.effectAllowed = "move";
      });
      wrap.addEventListener("dragover", ev => {
        ev.preventDefault();
        wrap.classList.add("drag-over");
      });
      wrap.addEventListener("dragleave", () => wrap.classList.remove("drag-over"));
      wrap.addEventListener("drop", ev => {
        ev.preventDefault();
        wrap.classList.remove("drag-over");
        if (state.dragIndex === null || state.dragIndex === blkIdx) return;
        pushUndo();
        const moved = state.post.blocos.splice(state.dragIndex, 1)[0];
        state.post.blocos.splice(blkIdx, 0, moved);
        state.dragIndex = null;
        state.post.layout_customizado = true;
        renderCanvas();
      });

      // Redimensionamento vertical arrastável (altura da foto/gráfico/box)
      const hGrip = wrap.querySelector("[data-resize-h]");
      if (hGrip) {
        hGrip.addEventListener("mousedown", ev => {
          ev.preventDefault();
          ev.stopPropagation();
          wrap.setAttribute("draggable", "false");
          const startY = ev.clientY;
          const startH = blk.minHeight || (blk.tipo === "grafico" ? 270 : 240);
          const onMove = mv => {
            const nextH = Math.min(720, Math.max(140, startH + (mv.clientY - startY)));
            blk.minHeight = nextH;
            const frame = wrap.querySelector(".ln-blk-imagem-frame");
            if (frame) frame.style.height = nextH + "px";
            const gBox = wrap.querySelector(".ln-blk-grafico-canvas-box");
            if (gBox) gBox.style.height = Math.max(180, nextH - 65) + "px";
          };
          const onUp = () => {
            window.removeEventListener("mousemove", onMove);
            window.removeEventListener("mouseup", onUp);
            wrap.setAttribute("draggable", "true");
            renderBlockInspector();
          };
          window.addEventListener("mousemove", onMove);
          window.addEventListener("mouseup", onUp);
        });
      }

      // Redimensionamento horizontal arrastável (largura 3 a 12 colunas no grid)
      const wGrip = wrap.querySelector("[data-resize-w]");
      if (wGrip) {
        wGrip.addEventListener("mousedown", ev => {
          ev.preventDefault();
          ev.stopPropagation();
          wrap.setAttribute("draggable", "false");
          const gridEl = wrap.closest(".ln-post-grid");
          const gridWidth = gridEl ? Math.max(360, gridEl.getBoundingClientRect().width) : 780;
          const colWidth = gridWidth / 12;
          const startX = ev.clientX;
          const startCols = Math.min(12, Math.max(3, Number(blk.colSpan) || 12));
          let currentCols = startCols;

          const oldBadge = wrap.querySelector(".st-resize-badge");
          if (oldBadge) oldBadge.remove();
          const badge = document.createElement("div");
          badge.className = "st-resize-badge";
          badge.textContent = `Largura: ${currentCols}/12 (${Math.round((currentCols / 12) * 100)}%)`;
          wrap.appendChild(badge);
          wrap.classList.add("st-resizing-w");

          const applyColClass = cols => {
            for (let c = 1; c <= 12; c++) wrap.classList.remove(`ln-col-${c}`);
            wrap.classList.add(`ln-col-${cols}`);
            badge.textContent = `Largura: ${cols}/12 (${Math.round((cols / 12) * 100)}%)`;
          };

          const onMove = mv => {
            const deltaCols = Math.round((mv.clientX - startX) / colWidth);
            const nextCols = Math.min(12, Math.max(3, startCols + deltaCols));
            if (nextCols !== currentCols) {
              currentCols = nextCols;
              applyColClass(currentCols);
            }
          };

          const onUp = () => {
            window.removeEventListener("mousemove", onMove);
            window.removeEventListener("mouseup", onUp);
            wrap.classList.remove("st-resizing-w");
            wrap.setAttribute("draggable", "true");
            if (badge.parentNode) badge.remove();
            if (currentCols !== startCols) {
              pushUndo();
              blk.colSpan = currentCols;
              state.post.layout_customizado = true;
            }
            renderCanvas();
          };
          window.addEventListener("mousemove", onMove);
          window.addEventListener("mouseup", onUp);
        });
      }
    });
  }

  function renderBlockInspector() {
    const box = document.getElementById("studio-block-inspector");
    const blk = state.post.blocos.find(b => b.id === state.selectedBlockId);
    if (!blk) {
      box.innerHTML = '<p class="st-panel-sub">Clique em qualquer bloco na folha para editar largura, altura, estilos ou enviar fotos.</p>';
      return;
    }
    const d = blk.dados || {};
    let specificHtml = "";

    if (blk.tipo === "imagem") {
      specificHtml = `
        <div class="st-fg">
          <label>Arquivo da Imagem</label>
          <div style="display:flex;gap:6px;">
            <button type="button" class="st-btn st-btn-primary st-btn-sm" id="insp-img-pc">Enviar do PC</button>
            <button type="button" class="st-btn st-btn-draft st-btn-sm" id="insp-img-acervo">Acervo</button>
          </div>
        </div>
        <div class="st-fg">
          <label for="insp-img-height">Altura da Foto (${blk.minHeight || 240}px)</label>
          <input type="range" id="insp-img-height" min="150" max="620" step="10" value="${blk.minHeight || 240}" />
        </div>
        <div class="st-fg">
          <label for="insp-img-focus">Enquadramento Vertical</label>
          <select id="insp-img-focus" class="st-select">
            <option value="50% 20%">Topo</option>
            <option value="50% 50%">Centro</option>
            <option value="50% 80%">Base</option>
          </select>
        </div>
        <label style="display:flex;align-items:center;gap:7px;font-size:0.77rem;font-weight:700;cursor:pointer;">
          <input type="checkbox" id="insp-img-overlay" ${d.usarOverlay ? "checked" : ""} /> Exibir título sobreposto na foto
        </label>`;
    } else if (blk.tipo === "caixa") {
      specificHtml = `
        <div class="st-fg">
          <label for="insp-caixa-estilo">Estilo Visual da Caixa</label>
          <select id="insp-caixa-estilo" class="st-select">
            <option value="dourado">Dourada Lastro Norte (Destaque)</option>
            <option value="azul">Azul-Marinho Lastro Norte</option>
            <option value="papel">Papel Editorial com Filete</option>
          </select>
        </div>`;
    } else if (blk.tipo === "kpi") {
      specificHtml = `
        <div class="st-fg">
          <label for="insp-kpi-tema">Cor do Cartão KPI</label>
          <select id="insp-kpi-tema" class="st-select">
            <option value="azul">Azul-Marinho Lastro Norte</option>
            <option value="dourado">Dourado Lastro Norte</option>
            <option value="claro">Claro com Borda Lateral</option>
          </select>
        </div>`;
    } else if (blk.tipo === "grafico") {
      specificHtml = `
        <button type="button" class="st-btn st-btn-primary st-btn-sm" id="insp-open-chart">Abrir Planilha &amp; Editor do Gráfico</button>
        <div class="st-fg">
          <label for="insp-g-height">Altura (${blk.minHeight || 270}px)</label>
          <input type="range" id="insp-g-height" min="220" max="520" step="10" value="${blk.minHeight || 270}" />
        </div>`;
    } else if (blk.tipo === "tabela") {
      specificHtml = `<button type="button" class="st-btn st-btn-primary st-btn-sm" id="insp-open-table">Editar Linhas e Colunas</button>`;
    } else if (blk.tipo === "cta") {
      specificHtml = `
        <div class="st-fg"><label for="insp-cta-txt">Texto do Botão</label><input type="text" id="insp-cta-txt" class="st-input" value="${R.escHtml(d.texto || "")}" /></div>
        <div class="st-fg"><label for="insp-cta-url">Link de Destino</label>
          <select id="insp-cta-url" class="st-select">
            <option value="agro.html">Painel Agropecuário (Início)</option>
            <option value="agro.html#lavouras-e-safra">Painel Agro • Lavouras e Safra</option>
            <option value="agro.html#pecuaria-e-abate">Painel Agro • Pecuária e Abate</option>
            <option value="agro.html#comercio-exterior-agro">Painel Agro • Comércio Exterior</option>
            <option value="agro.html#indicadores-proprios">Painel Agro • IPAR-TO / ICEX</option>
            <option value="boletins.html">Estante de Boletins 16:9</option>
            <option value="index.html#banco-de-dados">Banco de Dados Oficial</option>
          </select>
        </div>`;
    }

    box.innerHTML = `
      <div style="font-size:0.74rem;font-weight:800;color:var(--st-gold-deep);text-transform:uppercase;">${R.escHtml(BLOCK_LABELS[blk.tipo] || blk.tipo)}</div>
      <div class="st-fg">
        <label for="insp-colspan">Largura no Grid (de 12 colunas)</label>
        <select id="insp-colspan" class="st-select">
          <option value="3">3 colunas (1/4 de linha)</option>
          <option value="4">4 colunas (1/3 de linha)</option>
          <option value="5">5 colunas (~42%)</option>
          <option value="6">6 colunas (Metade)</option>
          <option value="7">7 colunas (~58%)</option>
          <option value="8">8 colunas (2/3 de linha)</option>
          <option value="9">9 colunas (3/4 de linha)</option>
          <option value="10">10 colunas (~83%)</option>
          <option value="11">11 colunas (~92%)</option>
          <option value="12">12 colunas (Largura total)</option>
        </select>
      </div>
      ${specificHtml}
    `;

    const colSel = document.getElementById("insp-colspan");
    colSel.value = String(blk.colSpan || 12);
    colSel.addEventListener("change", () => {
      pushUndo();
      blk.colSpan = parseInt(colSel.value, 10);
      state.post.layout_customizado = true;
      renderCanvas();
    });

    if (blk.tipo === "imagem") {
      document.getElementById("insp-img-focus").value = d.focusPos || "50% 50%";
      document.getElementById("insp-img-pc").addEventListener("click", () => {
        state.galleryTarget = blk.id;
        document.getElementById("hidden-block-img-input").click();
      });
      document.getElementById("insp-img-acervo").addEventListener("click", () => openGalleryModal(blk.id));
      document.getElementById("insp-img-height").addEventListener("input", e => {
        blk.minHeight = parseInt(e.target.value, 10);
        renderCanvas();
      });
      document.getElementById("insp-img-focus").addEventListener("change", e => {
        d.focusPos = e.target.value;
        renderCanvas();
      });
      document.getElementById("insp-img-overlay").addEventListener("change", e => {
        d.usarOverlay = e.target.checked;
        renderCanvas();
      });
    } else if (blk.tipo === "caixa") {
      const sEl = document.getElementById("insp-caixa-estilo");
      sEl.value = d.estilo || "dourado";
      sEl.addEventListener("change", () => { d.estilo = sEl.value; renderCanvas(); });
    } else if (blk.tipo === "kpi") {
      const kEl = document.getElementById("insp-kpi-tema");
      kEl.value = d.tema || "azul";
      kEl.addEventListener("change", () => { d.tema = kEl.value; renderCanvas(); });
    } else if (blk.tipo === "grafico") {
      document.getElementById("insp-open-chart").addEventListener("click", () => openChartModal(blk.id));
      document.getElementById("insp-g-height").addEventListener("input", e => {
        blk.minHeight = parseInt(e.target.value, 10);
        renderCanvas();
      });
    } else if (blk.tipo === "tabela") {
      document.getElementById("insp-open-table").addEventListener("click", () => openTableModal(blk.id));
    } else if (blk.tipo === "cta") {
      document.getElementById("insp-cta-txt").addEventListener("input", e => { d.texto = e.target.value; renderCanvas(); });
      const uEl = document.getElementById("insp-cta-url");
      uEl.value = d.url || "agro.html";
      uEl.addEventListener("change", () => { d.url = uEl.value; renderCanvas(); });
    }
  }

  // Paleta à esquerda: inserir novo bloco abaixo do selecionado (ou no fim)
  Array.from(document.querySelectorAll("[data-add-block]")).forEach(btn => {
    btn.addEventListener("click", () => {
      const tipo = btn.getAttribute("data-add-block");
      pushUndo();
      const newBlk = R.createEmptyBlockData({ tipo: tipo, colSpan: (tipo === "kpi" ? 4 : tipo === "grafico" || tipo === "tabela" ? 6 : 12) });
      const selIdx = state.post.blocos.findIndex(b => b.id === state.selectedBlockId);
      if (selIdx >= 0) {
        state.post.blocos.splice(selIdx + 1, 0, newBlk);
      } else {
        state.post.blocos.push(newBlk);
      }
      state.selectedBlockId = newBlk.id;
      renderCanvas();
      if (tipo === "grafico") openChartModal(newBlk.id);
      if (tipo === "tabela") openTableModal(newBlk.id);
    });
  });

  // ============================================================================
  // 4. BARRA DE FORMATAÇÃO WORD
  // ============================================================================
  Array.from(document.querySelectorAll("#word-toolbar [data-cmd]")).forEach(btn => {
    btn.addEventListener("mousedown", ev => {
      ev.preventDefault(); // Mantém seleção ativa dentro do contenteditable
      document.execCommand(btn.getAttribute("data-cmd"), false, null);
    });
  });
  Array.from(document.querySelectorAll("#word-toolbar [data-color]")).forEach(btn => {
    btn.addEventListener("mousedown", ev => {
      ev.preventDefault();
      document.execCommand("foreColor", false, btn.getAttribute("data-color"));
    });
  });
  document.getElementById("btn-insert-link").addEventListener("mousedown", ev => {
    ev.preventDefault();
    const url = prompt("Cole o endereço URL do link (https://... ou agro.html):", "https://");
    if (url) document.execCommand("createLink", false, url);
  });
  document.getElementById("btn-undo").addEventListener("click", doUndo);
  document.getElementById("btn-redo").addEventListener("click", doRedo);

  // ============================================================================
  // 5. UPLOAD DO COMPUTADOR & ACERVO DE IMAGENS
  // ============================================================================
  async function handleImagePicked(file, target) {
    try {
      toast("Processando e otimizando imagem...", "");
      const imgObj = await S.processLocalImageFile(file);
      const savedPath = await S.uploadImage(imgObj);
      state.imagens.unshift({ name: imgObj.fileName, relPath: savedPath, previewUrl: imgObj.dataUrl });
      applyChosenImageToTarget(savedPath, target);
      toast("Imagem enviada para feed/imagens/ com sucesso!", "ok");
    } catch (e) {
      toast("Erro ao enviar imagem: " + e.message, "err");
    }
  }

  function applyChosenImageToTarget(relPath, target) {
    pushUndo();
    if (target === "capa") {
      state.post.capa_url = relPath;
      syncCoreInputsFromPost();
    } else {
      const blk = state.post.blocos.find(b => b.id === target);
      if (blk && blk.dados) {
        blk.dados.src = relPath;
        if (!state.post.capa_url) {
          state.post.capa_url = relPath;
          syncCoreInputsFromPost();
        }
        renderCanvas();
      }
    }
  }

  document.getElementById("hidden-block-img-input").addEventListener("change", e => {
    const f = e.target.files && e.target.files[0];
    if (f && state.galleryTarget) handleImagePicked(f, state.galleryTarget);
    e.target.value = "";
  });
  document.getElementById("btn-core-capa-pc").addEventListener("click", () => {
    state.galleryTarget = "capa";
    document.getElementById("hidden-block-img-input").click();
  });
  document.getElementById("btn-core-capa-acervo").addEventListener("click", () => openGalleryModal("capa"));

  async function openGalleryModal(target) {
    state.galleryTarget = target;
    document.getElementById("modal-gallery").classList.remove("st-hidden");
    const grid = document.getElementById("gallery-grid");
    grid.innerHTML = "<span style='font-size:0.8rem;color:#64748b;'>Carregando acervo...</span>";
    if (!state.imagens.length) state.imagens = await S.listImages();
    grid.innerHTML = state.imagens.map(im => {
      const fb = im.fallbackUrl || resolveStudioImgFallback(im.relPath);
      return `
      <button type="button" class="st-gallery-item" data-gal-path="${R.escHtml(im.relPath)}">
        <img src="${R.escHtml(im.previewUrl || resolveStudioImg(im.relPath))}" alt="${R.escHtml(im.name)}" ${fb ? `onerror="if(!this.dataset.fbTried){this.dataset.fbTried='1';this.src='${R.escHtml(fb)}';}"` : ""} />
        <span>${R.escHtml(im.name)}</span>
      </button>`;
    }).join("") || "<span style='font-size:0.8rem;color:#64748b;'>Nenhuma imagem encontrada.</span>";
    Array.from(grid.querySelectorAll(".st-gallery-item")).forEach(btn => {
      btn.addEventListener("click", () => {
        applyChosenImageToTarget(btn.getAttribute("data-gal-path"), state.galleryTarget);
        document.getElementById("modal-gallery").classList.add("st-hidden");
      });
    });
  }
  document.getElementById("btn-close-gallery").addEventListener("click", () => document.getElementById("modal-gallery").classList.add("st-hidden"));
  document.getElementById("btn-gallery-upload").addEventListener("click", () => document.getElementById("gallery-file-input").click());
  document.getElementById("gallery-file-input").addEventListener("change", async e => {
    const f = e.target.files && e.target.files[0];
    if (f) {
      await handleImagePicked(f, state.galleryTarget);
      document.getElementById("modal-gallery").classList.add("st-hidden");
    }
    e.target.value = "";
  });

  // ============================================================================
  // 6. EDITOR DE GRÁFICO E MINI TABELA
  // ============================================================================
  function renderChartModalGrid() {
    const m = state.chartModalData;
    const tbl = document.getElementById("ch-data-table");
    const rowsHtml = m.labels.map((lbl, idx) => `
      <tr>
        <td><input type="text" data-ch-lbl="${idx}" value="${R.escHtml(lbl)}" /></td>
        <td><input type="number" step="any" data-ch-val="${idx}" value="${R.escHtml(m.series[0].valores[idx])}" /></td>
        <td style="width:36px;text-align:center;"><button type="button" class="st-btn st-btn-danger st-btn-sm" data-ch-del="${idx}">✕</button></td>
      </tr>`).join("");
    tbl.innerHTML = `<thead><tr><th>Rótulo (Eixo X)</th><th>Valor (${R.escHtml(m.series[0].nome || "Valor")})</th><th></th></tr></thead><tbody>${rowsHtml}</tbody>`;

    Array.from(tbl.querySelectorAll("[data-ch-lbl]")).forEach(inp => {
      inp.addEventListener("input", () => {
        m.labels[parseInt(inp.getAttribute("data-ch-lbl"), 10)] = inp.value;
        refreshChartModalPreview();
      });
    });
    Array.from(tbl.querySelectorAll("[data-ch-val]")).forEach(inp => {
      inp.addEventListener("input", () => {
        m.series[0].valores[parseInt(inp.getAttribute("data-ch-val"), 10)] = Number(inp.value) || 0;
        refreshChartModalPreview();
      });
    });
    Array.from(tbl.querySelectorAll("[data-ch-del]")).forEach(btn => {
      btn.addEventListener("click", () => {
        if (m.labels.length <= 2) return;
        const i = parseInt(btn.getAttribute("data-ch-del"), 10);
        m.labels.splice(i, 1);
        m.series[0].valores.splice(i, 1);
        renderChartModalGrid();
        refreshChartModalPreview();
      });
    });
  }

  function refreshChartModalPreview() {
    const host = document.getElementById("ch-live-preview");
    host.innerHTML = '<canvas id="ch-live-canvas"></canvas>';
    R.mountBlockChart(document.getElementById("ch-live-canvas"), { id: "preview", minHeight: 280, dados: state.chartModalData });
  }

  function openChartModal(blockId) {
    const blk = state.post.blocos.find(b => b.id === blockId);
    if (!blk) return;
    state.editingChartBlockId = blockId;
    state.chartModalData = JSON.parse(JSON.stringify(blk.dados));
    document.getElementById("ch-tipo").value = state.chartModalData.tipoGrafico || "bar";
    document.getElementById("ch-unit").value = state.chartModalData.unidade || "";
    document.getElementById("ch-title").value = state.chartModalData.titulo || "";
    document.getElementById("ch-fonte").value = state.chartModalData.fonte || "";
    document.getElementById("ch-s1-name").value = (state.chartModalData.series && state.chartModalData.series[0] && state.chartModalData.series[0].nome) || "Tocantins";
    renderChartModalGrid();
    refreshChartModalPreview();
    document.getElementById("modal-chart").classList.remove("st-hidden");
  }

  ["ch-tipo", "ch-unit", "ch-title", "ch-fonte", "ch-s1-name"].forEach(id => {
    document.getElementById(id).addEventListener("input", () => {
      const m = state.chartModalData;
      if (!m) return;
      m.tipoGrafico = document.getElementById("ch-tipo").value;
      m.unidade = document.getElementById("ch-unit").value;
      m.titulo = document.getElementById("ch-title").value;
      m.fonte = document.getElementById("ch-fonte").value;
      m.series[0].nome = document.getElementById("ch-s1-name").value || "Série 1";
      refreshChartModalPreview();
    });
  });
  document.getElementById("btn-ch-add-row").addEventListener("click", () => {
    state.chartModalData.labels.push("Novo");
    state.chartModalData.series[0].valores.push(0);
    renderChartModalGrid();
    refreshChartModalPreview();
  });
  document.getElementById("btn-save-chart").addEventListener("click", () => {
    const blk = state.post.blocos.find(b => b.id === state.editingChartBlockId);
    if (blk) {
      pushUndo();
      blk.dados = JSON.parse(JSON.stringify(state.chartModalData));
      renderCanvas();
    }
    document.getElementById("modal-chart").classList.add("st-hidden");
  });
  ["btn-close-chart", "btn-cancel-chart"].forEach(id => {
    document.getElementById(id).addEventListener("click", () => document.getElementById("modal-chart").classList.add("st-hidden"));
  });

  // Mini Tabela Modal
  function renderTableModalGrid() {
    const t = state.tableModalData;
    const grid = document.getElementById("tb-edit-grid");
    const ths = t.colunas.map((c, ci) => `<th><input type="text" data-tb-col="${ci}" value="${R.escHtml(c)}" /></th>`).join("");
    const trs = t.linhas.map((r, ri) => `<tr>${t.colunas.map((_, ci) => `<td><input type="text" data-tb-r="${ri}" data-tb-c="${ci}" value="${R.escHtml((r && r[ci]) || "")}" /></td>`).join("")}</tr>`).join("");
    grid.innerHTML = `<thead><tr>${ths}</tr></thead><tbody>${trs}</tbody>`;

    Array.from(grid.querySelectorAll("[data-tb-col]")).forEach(inp => {
      inp.addEventListener("input", () => { t.colunas[parseInt(inp.getAttribute("data-tb-col"), 10)] = inp.value; });
    });
    Array.from(grid.querySelectorAll("[data-tb-r]")).forEach(inp => {
      inp.addEventListener("input", () => {
        const ri = parseInt(inp.getAttribute("data-tb-r"), 10);
        const ci = parseInt(inp.getAttribute("data-tb-c"), 10);
        t.linhas[ri][ci] = inp.value;
      });
    });
  }

  function openTableModal(blockId) {
    const blk = state.post.blocos.find(b => b.id === blockId);
    if (!blk) return;
    state.editingTableBlockId = blockId;
    state.tableModalData = JSON.parse(JSON.stringify(blk.dados));
    document.getElementById("tb-title").value = state.tableModalData.titulo || "";
    document.getElementById("tb-fonte").value = state.tableModalData.fonte || "";
    renderTableModalGrid();
    document.getElementById("modal-table").classList.remove("st-hidden");
  }
  document.getElementById("btn-tb-add-row").addEventListener("click", () => {
    state.tableModalData.linhas.push(state.tableModalData.colunas.map(() => ""));
    renderTableModalGrid();
  });
  document.getElementById("btn-tb-del-row").addEventListener("click", () => {
    if (state.tableModalData.linhas.length > 1) {
      state.tableModalData.linhas.pop();
      renderTableModalGrid();
    }
  });
  document.getElementById("btn-tb-add-col").addEventListener("click", () => {
    state.tableModalData.colunas.push("Coluna " + (state.tableModalData.colunas.length + 1));
    state.tableModalData.linhas.forEach(r => r.push(""));
    renderTableModalGrid();
  });
  document.getElementById("btn-tb-del-col").addEventListener("click", () => {
    if (state.tableModalData.colunas.length > 2) {
      state.tableModalData.colunas.pop();
      state.tableModalData.linhas.forEach(r => r.pop());
      renderTableModalGrid();
    }
  });
  document.getElementById("btn-save-table").addEventListener("click", () => {
    const blk = state.post.blocos.find(b => b.id === state.editingTableBlockId);
    if (blk) {
      pushUndo();
      state.tableModalData.titulo = document.getElementById("tb-title").value;
      state.tableModalData.fonte = document.getElementById("tb-fonte").value;
      blk.dados = JSON.parse(JSON.stringify(state.tableModalData));
      renderCanvas();
    }
    document.getElementById("modal-table").classList.add("st-hidden");
  });
  ["btn-close-table", "btn-cancel-table"].forEach(id => {
    document.getElementById(id).addEventListener("click", () => document.getElementById("modal-table").classList.add("st-hidden"));
  });

  // ============================================================================
  // 7. AÇÕES DO EDITOR: NOVO, RASCUNHO, PRÉVIA, PUBLICAR
  // ============================================================================
  document.getElementById("btn-novo-feed").addEventListener("click", () => {
    state.post = R.buildBlankPost("01");
    const cfg = S.getConfig();
    if (cfg.editorName && cfg.editorName !== "Equipe Econômica Lastro Norte") {
      // Deixa o autor vazio por padrão ou opcional — usuário pediu editor vazio sem dados!
    }
    state.selectedBlockId = null;
    state.undoStack = [];
    state.redoStack = [];
    syncCoreInputsFromPost();
    renderCanvas();
    switchEnvironment("editor");
    toast("Novo feed em branco iniciado no Layout 01.", "ok");
  });

  document.getElementById("btn-preview-leitor").addEventListener("click", () => {
    const stage = document.getElementById("preview-stage");
    stage.style.maxWidth = "1160px";
    R.renderPost(stage, state.post, { editable: false, imgPrefix: "" });
    hydrateImageUrlsInDom(stage);
    document.getElementById("modal-preview").classList.remove("st-hidden");
  });
  document.getElementById("btn-prev-desktop").addEventListener("click", () => { document.getElementById("preview-stage").style.maxWidth = "1160px"; });
  document.getElementById("btn-prev-mobile").addEventListener("click", () => { document.getElementById("preview-stage").style.maxWidth = "390px"; });
  document.getElementById("btn-close-preview").addEventListener("click", () => document.getElementById("modal-preview").classList.add("st-hidden"));

  function autoFixCoverFromBlocks() {
    if (!state.post.capa_url) {
      const firstImg = state.post.blocos.find(b => b.tipo === "imagem" && b.dados && b.dados.src);
      if (firstImg) {
        state.post.capa_url = firstImg.dados.src;
        syncCoreInputsFromPost();
      }
    }
  }

  function validateForPublish() {
    autoFixCoverFromBlocks();
    const errs = [];
    const check = (cond, elId, label) => {
      const el = document.getElementById(elId);
      if (!cond) {
        errs.push(label);
        if (el) el.classList.add("st-invalid");
      } else if (el) {
        el.classList.remove("st-invalid");
      }
    };
    check(!!state.post.tema, "core-tema", "Tema obrigatório");
    check(!!state.post.data_iso, "core-data", "Data obrigatória");
    check(!!state.post.autor, "core-autor-preset", "Autoria obrigatória");
    check(!!state.post.titulo.trim(), "core-titulo", "Título principal obrigatório");
    if (!state.post.capa_url) errs.push("Foto de Capa (envie uma imagem para capa ou no bloco de imagem)");
    if (errs.length) {
      toast("Preencha os campos obrigatórios: " + errs.join("; "), "err");
      return false;
    }
    return true;
  }

  document.getElementById("btn-salvar-rascunho").addEventListener("click", async () => {
    autoFixCoverFromBlocks();
    const btn = document.getElementById("btn-salvar-rascunho");
    btn.disabled = true;
    try {
      const nowIso = new Date().toISOString();
      state.post.status = "draft";
      state.post.data_extenso = R.formatDatePt(state.post.data_iso);
      state.post.atualizado_em = nowIso;
      if (!state.post.criado_em) state.post.criado_em = nowIso;

      const clone = JSON.parse(JSON.stringify(state.post));
      const resDraft = await S.upsertDraft(clone, `chore(feed): salva rascunho ${clone.titulo || clone.id}`);
      if (resDraft && Array.isArray(resDraft.items)) state.rascunhos = resDraft.items;
      updateEditorStatusChip();
      toast("Rascunho salvo com segurança!", "ok");
    } catch (e) {
      toast("Falha ao salvar rascunho: " + e.message, "err");
    } finally {
      btn.disabled = false;
    }
  });

  document.getElementById("btn-publicar-site").addEventListener("click", async () => {
    if (!validateForPublish()) return;
    const btn = document.getElementById("btn-publicar-site");
    btn.disabled = true;
    try {
      const nowIso = new Date().toISOString();
      state.post.status = "published";
      state.post.data_extenso = R.formatDatePt(state.post.data_iso);
      state.post.atualizado_em = nowIso;
      if (!state.post.criado_em) state.post.criado_em = nowIso;

      if (!state.post.id || state.post.id.startsWith("post_")) {
        state.post.id = `${state.post.data_iso}-${slugify(state.post.titulo)}`;
      }

      const clone = JSON.parse(JSON.stringify(state.post));

      // Remove dos rascunhos se havia sido iniciado lá (com merge remoto seguro)
      const hadDraft = state.rascunhos.some(d => d.id === clone.id);
      if (hadDraft) {
        const resDelDrf = await S.deleteDraft(clone.id, `chore(feed): promove rascunho ${clone.id} para publicado`);
        if (resDelDrf && Array.isArray(resDelDrf.items)) state.rascunhos = resDelDrf.items;
      }

      const resPub = await S.upsertPublished(clone, `feat(feed): publica "${clone.titulo}"`);
      if (resPub && Array.isArray(resPub.items)) state.publicacoes = resPub.items;
      updateEditorStatusChip();
      const localGit = resPub && resPub.raw && resPub.raw.git;
      if (localGit && localGit.push_ok === false) {
        const reason = !localGit.commit_ok ? localGit.commit : (localGit.push || localGit.rebase || "erro git");
        toast("Salvo no PC, mas falhou o envio ao GitHub: " + reason, "err");
      } else {
        toast("Publicado e enviado ao GitHub com sucesso! (Aguarde ~1 min no site oficial)", "ok");
      }
    } catch (e) {
      toast("Erro ao publicar: " + e.message, "err");
    } finally {
      btn.disabled = false;
    }
  });

  // ============================================================================
  // 8. AMBIENTE 2: GERENCIADOR DE FEEDS (FILTROS AVANÇADOS + EDITAR/EXCLUIR)
  // ============================================================================
  function switchEnvironment(env) {
    state.env = env;
    document.getElementById("tab-env-editor").classList.toggle("active", env === "editor");
    document.getElementById("tab-env-manager").classList.toggle("active", env === "manager");
    const anTab = document.getElementById("tab-env-analytics");
    if (anTab) anTab.classList.toggle("active", env === "analytics");

    document.getElementById("env-editor").classList.toggle("st-hidden", env !== "editor");
    document.getElementById("env-manager").classList.toggle("st-hidden", env !== "manager");
    const anEnv = document.getElementById("env-analytics");
    if (anEnv) anEnv.classList.toggle("st-hidden", env !== "analytics");

    // Oculta botões exclusivos do editor quando está na aba Analytics
    const hideEditorBtns = (env === "analytics");
    ["btn-novo-feed", "btn-salvar-rascunho", "btn-preview-leitor", "btn-publicar-site"].forEach(bid => {
      const el = document.getElementById(bid);
      if (el) el.classList.toggle("st-hidden", hideEditorBtns);
    });

    if (env === "manager") {
      renderManagerFiltersOptions();
      renderManagerList();
    } else if (env === "analytics" && window.LNAnalyticsPanel) {
      window.LNAnalyticsPanel.onTabActivated();
    }
  }
  document.getElementById("tab-env-editor").addEventListener("click", () => switchEnvironment("editor"));
  document.getElementById("tab-env-manager").addEventListener("click", () => switchEnvironment("manager"));
  const anTabBtn = document.getElementById("tab-env-analytics");
  if (anTabBtn) anTabBtn.addEventListener("click", () => switchEnvironment("analytics"));
  document.getElementById("btn-mgr-new").addEventListener("click", () => document.getElementById("btn-novo-feed").click());
  document.getElementById("btn-mgr-refresh").addEventListener("click", async () => {
    try {
      await loadStudioData();
      toast("Lista sincronizada.", "ok");
    } catch (e) {
      toast("Erro ao sincronizar: " + e.message, "err");
    }
  });

  function renderManagerFiltersOptions() {
    const fTema = document.getElementById("mgr-tema");
    const curTema = fTema.value;
    fTema.innerHTML = '<option value="ALL">Todos os temas</option>' +
      R.THEMES.map(t => `<option value="${R.escHtml(t)}">${R.escHtml(t)}</option>`).join("");
    if (curTema) fTema.value = curTema;

    const fLay = document.getElementById("mgr-layout");
    fLay.innerHTML = '<option value="ALL">Todos (01–11)</option>' +
      Object.keys(R.LAYOUTS).sort().map(lid => `<option value="${lid}">Layout ${lid} — ${R.escHtml(R.LAYOUTS[lid].nome)}</option>`).join("");

    const allItems = [...state.publicacoes, ...state.rascunhos];
    const authors = Array.from(new Set(allItems.map(x => x.autor).filter(Boolean))).sort();
    const fAut = document.getElementById("mgr-autor");
    fAut.innerHTML = '<option value="ALL">Todos os autores</option>' +
      authors.map(a => `<option value="${R.escHtml(a)}">${R.escHtml(a)}</option>`).join("");
  }

  function renderManagerList() {
    const f = state.managerFilters;
    const allItems = [
      ...state.publicacoes.map(p => Object.assign({}, p, { _source: "published" })),
      ...state.rascunhos.map(d => Object.assign({}, d, { _source: "draft" }))
    ];

    const todayStr = new Date().toISOString().slice(0, 10);
    const dToday = new Date(todayStr + "T12:00:00");

    const filtered = allItems.filter(item => {
      if (f.status !== "ALL" && item._source !== f.status) return false;
      if (f.tema !== "ALL" && item.tema !== f.tema) return false;
      if (f.autor !== "ALL" && item.autor !== f.autor) return false;
      if (f.layout !== "ALL" && (item.layout_base || "01") !== f.layout) return false;
      if (f.dateFrom && (item.data_iso || "") < f.dateFrom) return false;
      if (f.dateTo && (item.data_iso || "") > f.dateTo) return false;

      if (f.period !== "all" && item.data_iso) {
        const dt = new Date(item.data_iso + "T12:00:00");
        const diffDays = (dToday.getTime() - dt.getTime()) / (1000 * 3600 * 24);
        if (f.period === "today" && item.data_iso !== todayStr) return false;
        if (f.period === "7d" && (diffDays < 0 || diffDays > 7)) return false;
        if (f.period === "30d" && (diffDays < 0 || diffDays > 30)) return false;
        if (f.period === "year" && item.data_iso.slice(0, 4) !== todayStr.slice(0, 4)) return false;
      }

      if (f.search) {
        const q = f.search.toLowerCase();
        const hay = [item.titulo, item.subtitulo, item.tema, item.autor, (item.tags || []).join(" ")].join(" ").toLowerCase();
        if (!hay.includes(q)) return false;
      }
      return true;
    });

    filtered.sort((a, b) => {
      if (f.sort === "date_asc") return String(a.data_iso || "").localeCompare(String(b.data_iso || ""));
      if (f.sort === "title_asc") return String(a.titulo || "").localeCompare(String(b.titulo || ""));
      return String(b.data_iso || "").localeCompare(String(a.data_iso || ""));
    });

    document.getElementById("stat-pub").textContent = state.publicacoes.length;
    document.getElementById("stat-drf").textContent = state.rascunhos.length;
    document.getElementById("stat-temas").textContent = new Set(state.publicacoes.map(p => p.tema).filter(Boolean)).size;
    document.getElementById("stat-visiveis").textContent = filtered.length;

    const listEl = document.getElementById("mgr-list");
    if (!filtered.length) {
      listEl.innerHTML = '<div class="st-panel-card" style="text-align:center;color:#64748b;padding:30px;">Nenhuma postagem encontrada com os filtros atuais.</div>';
      return;
    }

    listEl.innerHTML = filtered.map(item => {
      const isPub = item._source === "published";
      const thumb = item.capa_url ? resolveStudioImg(item.capa_url) : "";
      const thumbFb = item.capa_url ? resolveStudioImgFallback(item.capa_url) : "";
      const thumbTag = thumb ? `<img src="${R.escHtml(thumb)}" alt="" class="st-mgr-thumb" ${thumbFb ? `onerror="if(!this.dataset.fbTried){this.dataset.fbTried='1';this.src='${R.escHtml(thumbFb)}';}"` : ""} />` : '<div class="st-mgr-thumb" style="display:flex;align-items:center;justify-content:center;font-size:0.7rem;color:#64748b;">Sem capa</div>';
      const siteUrl = S.getMode() === "local"
        ? `../news.html#artigo-${encodeURIComponent(item.id)}`
        : `https://${S.getConfig().owner.toLowerCase()}.github.io/${S.getConfig().repo}/news.html#artigo-${encodeURIComponent(item.id)}`;

      return `
        <article class="st-mgr-item">
          ${thumbTag}
          <div>
            <div class="st-mgr-badges">
              <span class="st-badge ${isPub ? "pub" : "drf"}">${isPub ? "Publicado no Site" : "Rascunho"}</span>
              <span class="st-badge tema">${R.escHtml(item.tema || "Sem tema")}</span>
              <span class="st-badge lay">Layout ${R.escHtml(item.layout_base || "01")}${item.layout_customizado ? " • Customizado" : ""}</span>
            </div>
            <h3 class="st-mgr-title">${R.escHtml(item.titulo || "(Sem título definido)")}</h3>
            <div class="st-mgr-meta">
              <strong>${R.escHtml(item.autor || "Sem autor")}</strong> &nbsp;·&nbsp; ${R.escHtml(item.data_extenso || item.data_iso || "")}
              &nbsp;·&nbsp; ${(item.blocos || []).length} blocos
            </div>
          </div>
          <div class="st-mgr-actions">
            <button type="button" class="st-btn st-btn-primary st-btn-sm" data-mgr-edit="${R.escHtml(item.id)}" data-mgr-src="${item._source}">Editar no Studio</button>
            <button type="button" class="st-btn st-btn-draft st-btn-sm" data-mgr-dup="${R.escHtml(item.id)}" data-mgr-src="${item._source}">Duplicar</button>
            ${isPub ? `<a href="${siteUrl}" target="_blank" class="st-btn st-btn-draft st-btn-sm" style="text-decoration:none;">Ver no Site ↗</a>` : ""}
            <button type="button" class="st-btn st-btn-danger st-btn-sm" data-mgr-del="${R.escHtml(item.id)}" data-mgr-src="${item._source}">Excluir</button>
          </div>
        </article>`;
    }).join("");

    Array.from(listEl.querySelectorAll("[data-mgr-edit]")).forEach(btn => {
      btn.addEventListener("click", () => {
        const id = btn.getAttribute("data-mgr-edit");
        const src = btn.getAttribute("data-mgr-src");
        const arr = src === "published" ? state.publicacoes : state.rascunhos;
        const found = arr.find(x => x.id === id);
        if (!found) return;
        state.post = JSON.parse(JSON.stringify(found));
        state.post.status = src;
        state.selectedBlockId = state.post.blocos[0] ? state.post.blocos[0].id : null;
        state.undoStack = [];
        syncCoreInputsFromPost();
        renderCanvas();
        switchEnvironment("editor");
        toast("Matéria carregada no Editor para atualização.", "ok");
      });
    });

    Array.from(listEl.querySelectorAll("[data-mgr-dup]")).forEach(btn => {
      btn.addEventListener("click", async () => {
        const id = btn.getAttribute("data-mgr-dup");
        const src = btn.getAttribute("data-mgr-src");
        const arr = src === "published" ? state.publicacoes : state.rascunhos;
        const found = arr.find(x => x.id === id);
        if (!found) return;
        const copy = JSON.parse(JSON.stringify(found));
        copy.id = "draft_" + Date.now().toString(36);
        copy.status = "draft";
        copy.titulo = (copy.titulo || "Matéria") + " (Cópia)";
        state.rascunhos.unshift(copy);
        try {
          const resDup = await S.upsertDraft(copy, `chore(feed): duplica ${id} em rascunho`);
          if (resDup && Array.isArray(resDup.items)) state.rascunhos = resDup.items;
          renderManagerList();
          toast("Cópia salva nos Rascunhos!", "ok");
        } catch (e) {
          toast("Erro ao duplicar: " + e.message, "err");
        }
      });
    });

    Array.from(listEl.querySelectorAll("[data-mgr-del]")).forEach(btn => {
      btn.addEventListener("click", () => {
        const id = btn.getAttribute("data-mgr-del");
        const src = btn.getAttribute("data-mgr-src");
        const arr = src === "published" ? state.publicacoes : state.rascunhos;
        const found = arr.find(x => x.id === id);
        if (!found) return;
        state.pendingDelete = { id: id, src: src, titulo: found.titulo || id };
        document.getElementById("del-confirm-msg").innerHTML =
          `Tem certeza que deseja excluir permanentemente <strong>"${R.escHtml(state.pendingDelete.titulo)}"</strong> (${src === "published" ? "será removida imediatamente do site oficial" : "rascunho"})?`;
        document.getElementById("modal-confirm-del").classList.remove("st-hidden");
      });
    });
  }

  document.getElementById("btn-del-cancel").addEventListener("click", () => {
    state.pendingDelete = null;
    document.getElementById("modal-confirm-del").classList.add("st-hidden");
  });
  document.getElementById("btn-del-confirm").addEventListener("click", async () => {
    const pd = state.pendingDelete;
    if (!pd) return;
    try {
      let localGit = null;
      if (pd.src === "published") {
        const resDel = await S.deletePublished(pd.id, `chore(feed): exclui publicacao ${pd.id}`);
        if (resDel && Array.isArray(resDel.items)) state.publicacoes = resDel.items;
        localGit = resDel && resDel.raw && resDel.raw.git;
      } else {
        const resDel = await S.deleteDraft(pd.id, `chore(feed): exclui rascunho ${pd.id}`);
        if (resDel && Array.isArray(resDel.items)) state.rascunhos = resDel.items;
      }
      document.getElementById("modal-confirm-del").classList.add("st-hidden");
      state.pendingDelete = null;
      renderManagerList();
      if (localGit && localGit.push_ok === false) {
        const reason = !localGit.commit_ok ? localGit.commit : (localGit.push || localGit.rebase || "erro git");
        toast("Excluído localmente, mas falhou o envio ao GitHub: " + reason, "err");
      } else {
        toast("Excluído permanentemente!", "ok");
      }
    } catch (e) {
      toast("Erro ao excluir: " + e.message, "err");
    }
  });

  // Ligações dos filtros do Gerenciador
  [
    ["mgr-search", "search", "input"],
    ["mgr-tema", "tema", "change"],
    ["mgr-status", "status", "change"],
    ["mgr-autor", "autor", "change"],
    ["mgr-layout", "layout", "change"],
    ["mgr-date-from", "dateFrom", "change"],
    ["mgr-date-to", "dateTo", "change"],
    ["mgr-sort", "sort", "change"]
  ].forEach(([elId, key, evt]) => {
    document.getElementById(elId).addEventListener(evt, e => {
      state.managerFilters[key] = e.target.value;
      renderManagerList();
    });
  });

  Array.from(document.querySelectorAll(".st-pill-btn[data-period]")).forEach(btn => {
    btn.addEventListener("click", () => {
      state.managerFilters.period = btn.getAttribute("data-period");
      Array.from(document.querySelectorAll(".st-pill-btn[data-period]")).forEach(b => b.classList.toggle("active", b === btn));
      renderManagerList();
    });
  });

  // Inicialização imediata (Editor abre em branco no Layout 01, ou na aba #analytics se informada)
  initStaticCoreSelects();
  bindCoreInputEvents();
  syncCoreInputsFromPost();
  renderCanvas();
  if ((window.location.hash || "").toLowerCase().indexOf("#analytics") === 0) {
    switchEnvironment("analytics");
  }
  initAuthAndBoot();
})();
