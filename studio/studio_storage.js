/* ==============================================================================
   LASTRO NORTE STUDIO — ADAPTADOR HÍBRIDO DE ARMAZENAMENTO E PUBLICAÇÃO
   Suporta automaticamente:
     1. Modo Local (Servidor R httpuv em 127.0.0.1:4321 gravando direto na pasta local feed/)
     2. Modo Online (GitHub REST API gravando JSON e imagens direto no repositório oficial)
   ============================================================================== */

(function (global) {
  "use strict";

  const STORAGE_KEY = "ln_feed_studio_config_v1";

  const DEFAULT_CONFIG = {
    mode: "auto", // "local" | "github" | "auto"
    owner: "LorenzoCostaMiranda",
    repo: "journal_economics",
    branch: "main",
    token: "",
    editorName: "Equipe Econômica Lastro Norte",
    autoGitPush: true
  };

  function loadConfig() {
    try {
      const raw = localStorage.getItem(STORAGE_KEY);
      if (!raw) return Object.assign({}, DEFAULT_CONFIG);
      return Object.assign({}, DEFAULT_CONFIG, JSON.parse(raw));
    } catch (_) {
      return Object.assign({}, DEFAULT_CONFIG);
    }
  }

  function saveConfig(cfg) {
    const clean = Object.assign({}, loadConfig(), cfg);
    localStorage.setItem(STORAGE_KEY, JSON.stringify(clean));
    return clean;
  }

  function clearToken() {
    const cfg = loadConfig();
    cfg.token = "";
    localStorage.setItem(STORAGE_KEY, JSON.stringify(cfg));
  }

  // Converte UTF-8 <-> Base64 de forma segura para acentos em português
  function utf8ToBase64(str) {
    const bytes = new TextEncoder().encode(str);
    let bin = "";
    for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
    return btoa(bin);
  }

  function base64ToUtf8(b64) {
    const clean = String(b64 || "").replace(/\s/g, "");
    const bin = atob(clean);
    const bytes = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
    return new TextDecoder("utf-8").decode(bytes);
  }

  // Otimiza foto selecionada do PC via Canvas (largura max 1600px, JPEG/WebP leve)
  function processLocalImageFile(file) {
    return new Promise((resolve, reject) => {
      if (!file) return reject(new Error("Nenhum arquivo selecionado."));
      const reader = new FileReader();
      reader.onerror = () => reject(new Error("Falha ao ler arquivo de imagem."));
      reader.onload = () => {
        const img = new Image();
        img.onerror = () => reject(new Error("Formato de imagem inválido."));
        img.onload = () => {
          const maxW = 1600;
          let w = img.width;
          let h = img.height;
          if (w > maxW) {
            h = Math.round((h * maxW) / w);
            w = maxW;
          }
          const canvas = document.createElement("canvas");
          canvas.width = w;
          canvas.height = h;
          const ctx = canvas.getContext("2d");
          ctx.drawImage(img, 0, 0, w, h);

          // Usa JPEG 86% para ampla compatibilidade offline/Quarto/mobile
          const dataUrl = canvas.toDataURL("image/jpeg", 0.86);
          const base64 = dataUrl.split(",")[1];
          const baseName = (file.name || "imagem")
            .replace(/\.[^.]+$/, "")
            .toLowerCase()
            .replace(/[^a-z0-9_-]+/g, "_")
            .replace(/^_+|_+$/g, "") || "foto";
          const fileName = `${new Date().toISOString().slice(0, 10).replace(/-/g, "")}_${baseName}_${Date.now().toString(36).slice(-4)}.jpg`;
          resolve({
            fileName: fileName,
            relPath: "feed/imagens/" + fileName,
            dataUrl: dataUrl,
            base64: base64,
            width: w,
            height: h
          });
        };
        img.src = reader.result;
      };
      reader.readAsDataURL(file);
    });
  }

  let activeMode = null; // "local" | "github"

  async function detectLocalServer() {
    if (window.location.protocol === "file:") return false;
    try {
      const r = await fetch("/api/health", { cache: "no-store" });
      if (!r.ok) return false;
      const j = await r.json();
      return !!(j && j.ok);
    } catch (_) {
      return false;
    }
  }

  async function ghRequest(path, opts) {
    const cfg = loadConfig();
    if (!cfg.token) throw new Error("Token do GitHub não configurado.");
    const url = `https://api.github.com/repos/${cfg.owner}/${cfg.repo}/contents/${path}`;
    const headers = Object.assign({
      "Accept": "application/vnd.github+json",
      "Authorization": "Bearer " + cfg.token.trim()
    }, (opts && opts.headers) || {});
    const res = await fetch(url + ((opts && opts.method === "POST" || (opts && opts.method === "PUT")) ? "" : `?ref=${encodeURIComponent(cfg.branch)}&t=${Date.now()}`), Object.assign({}, opts, { headers }));
    return res;
  }

  async function ghGetJson(path) {
    const res = await ghRequest(path, { method: "GET" });
    if (res.status === 404) return { data: [], sha: null };
    if (!res.ok) {
      const errTxt = await res.text();
      throw new Error(`Erro GitHub (${res.status}): ${errTxt.slice(0, 160)}`);
    }
    const j = await res.json();
    const rawText = base64ToUtf8(j.content || "");
    return { data: JSON.parse(rawText || "[]"), sha: j.sha };
  }

  async function ghPutContent(path, base64Content, message, shaKnown) {
    const cfg = loadConfig();
    let sha = shaKnown;
    if (!sha) {
      const chk = await ghRequest(path, { method: "GET" });
      if (chk.ok) {
        const j = await chk.json();
        sha = j.sha;
      }
    }
    const body = {
      message: message,
      content: base64Content,
      branch: cfg.branch
    };
    if (sha) body.sha = sha;
    const putUrl = `https://api.github.com/repos/${cfg.owner}/${cfg.repo}/contents/${path}`;
    const res = await fetch(putUrl, {
      method: "PUT",
      headers: {
        "Accept": "application/vnd.github+json",
        "Authorization": "Bearer " + cfg.token.trim(),
        "Content-Type": "application/json"
      },
      body: JSON.stringify(body)
    });
    if (!res.ok) {
      const errTxt = await res.text();
      if (res.status === 403) {
        const err = new Error("Permissão negada pelo GitHub (403): confira se seu Token tem permissão 'Contents: Read and write' (não apenas Read-only).");
        err.status = 403;
        throw err;
      }
      const err = new Error(`Falha ao gravar ${path} no GitHub (${res.status}): ${errTxt.slice(0, 180)}`);
      err.status = res.status;
      throw err;
    }
    return res.json();
  }

  // Merge seguro contra edição simultânea da equipe (re-lê a base oficial no GitHub e re-tenta em caso de 409)
  async function ghMutateJsonList(path, mutatorFn, commitMsg) {
    const maxTries = 3;
    let lastErr = null;
    for (let attempt = 0; attempt < maxTries; attempt++) {
      try {
        const cur = await ghGetJson(path);
        const list = Array.isArray(cur.data) ? cur.data : [];
        const nextList = mutatorFn(list.slice());
        const payload = JSON.stringify(nextList, null, 2);
        await ghPutContent(path, utf8ToBase64(payload), commitMsg, cur.sha);
        return nextList;
      } catch (e) {
        lastErr = e;
        if (e && (e.status === 409 || e.status === 422) && attempt < maxTries - 1) {
          await new Promise(r => setTimeout(r, 250 * (attempt + 1)));
          continue;
        }
        throw e;
      }
    }
    throw lastErr || new Error("Falha de concorrência ao salvar no GitHub.");
  }

  const sessionPreviewCache = Object.create(null);

  const StudioStorage = {
    async initMode() {
      const isLocal = await detectLocalServer();
      activeMode = isLocal ? "local" : "github";
      return activeMode;
    },

    getMode() {
      return activeMode || "github";
    },

    getConfig: loadConfig,
    saveConfig: saveConfig,
    clearToken: clearToken,
    processLocalImageFile: processLocalImageFile,

    async testConnection(tempCfg) {
      if (await detectLocalServer()) {
        activeMode = "local";
        return { ok: true, mode: "local", msg: "Servidor Local Lastro Norte conectado ao repositório." };
      }
      const cfg = saveConfig(tempCfg || {});
      const url = `https://api.github.com/repos/${cfg.owner}/${cfg.repo}`;
      const res = await fetch(url, {
        headers: {
          "Accept": "application/vnd.github+json",
          "Authorization": "Bearer " + cfg.token.trim()
        }
      });
      if (!res.ok) {
        throw new Error("Token inválido ou sem permissão de acesso ao repositório.");
      }
      const repoInfo = await res.json();
      if (repoInfo.permissions && !repoInfo.permissions.push) {
        throw new Error("O token tem acesso apenas de leitura (precisa de permissão Contents: Read & Write).");
      }
      activeMode = "github";
      return { ok: true, mode: "github", msg: `Conectado a ${repoInfo.full_name}` };
    },

    async loadAllData() {
      if (activeMode === "local") {
        const res = await fetch("/api/data?t=" + Date.now(), { cache: "no-store" });
        if (!res.ok) throw new Error("Erro ao carregar dados locais.");
        return res.json();
      }
      const [pubObj, drfObj] = await Promise.all([
        ghGetJson("feed/publicacoes.json"),
        ghGetJson("feed/rascunhos.json")
      ]);
      return {
        publicacoes: Array.isArray(pubObj.data) ? pubObj.data : [],
        rascunhos: Array.isArray(drfObj.data) ? drfObj.data : [],
        imagens: await this.listImages()
      };
    },

    async listImages() {
      if (activeMode === "local") {
        const res = await fetch("/api/images?t=" + Date.now(), { cache: "no-store" });
        if (!res.ok) return [];
        const j = await res.json();
        return j.imagens || [];
      }
      try {
        const cfg = loadConfig();
        const res = await ghRequest("feed/imagens", { method: "GET" });
        if (!res.ok) return [];
        const arr = await res.json();
        return (Array.isArray(arr) ? arr : [])
          .filter(it => /\.(jpg|jpeg|png|webp)$/i.test(it.name || ""))
          .map(it => {
            const rel = "feed/imagens/" + it.name;
            return {
              name: it.name,
              relPath: rel,
              previewUrl: sessionPreviewCache[rel] || ("../" + rel),
              fallbackUrl: it.download_url || `https://raw.githubusercontent.com/${cfg.owner}/${cfg.repo}/${cfg.branch}/${rel}`
            };
          });
      } catch (_) {
        return [];
      }
    },

    resolveImageForStudio(src) {
      const s = String(src || "").trim();
      if (!s) return "";
      if (/^(https?:|data:|blob:)/i.test(s)) return s;
      const clean = s.replace(/\\/g, "/").replace(/^\.\//, "");
      if (sessionPreviewCache[clean]) return sessionPreviewCache[clean];
      if (activeMode === "local" || window.location.protocol !== "file:") {
        return "../" + clean;
      }
      const cfg = loadConfig();
      return `https://raw.githubusercontent.com/${cfg.owner}/${cfg.repo}/${cfg.branch}/${clean}`;
    },

    resolveImageFallback(src) {
      const s = String(src || "").trim();
      if (!s || /^(https?:|data:|blob:)/i.test(s)) return "";
      const clean = s.replace(/\\/g, "/").replace(/^\.\//, "");
      const cfg = loadConfig();
      return `https://raw.githubusercontent.com/${cfg.owner}/${cfg.repo}/${cfg.branch}/${clean}`;
    },

    async uploadImage(fileObj) {
      if (fileObj && fileObj.relPath && fileObj.dataUrl) {
        sessionPreviewCache[fileObj.relPath] = fileObj.dataUrl;
      }
      if (activeMode === "local") {
        const res = await fetch("/api/upload-image", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({ fileName: fileObj.fileName, base64: fileObj.base64 })
        });
        const j = await res.json();
        if (!res.ok || !j.ok) throw new Error(j.error || "Erro ao salvar imagem localmente.");
        if (j.relPath && fileObj.dataUrl) sessionPreviewCache[j.relPath] = fileObj.dataUrl;
        return j.relPath;
      }
      await ghPutContent(fileObj.relPath, fileObj.base64, `chore(feed): upload imagem ${fileObj.fileName}`);
      return fileObj.relPath;
    },

    async saveDrafts(rascunhosList, commitMsg) {
      const payload = JSON.stringify(rascunhosList, null, 2);
      if (activeMode === "local") {
        const res = await fetch("/api/save-drafts", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({ rascunhos: rascunhosList, commitMsg: commitMsg || "chore(feed): atualiza rascunhos" })
        });
        const j = await res.json();
        if (!res.ok || !j.ok) throw new Error(j.error || "Erro ao salvar rascunhos.");
        return j;
      }
      await ghPutContent("feed/rascunhos.json", utf8ToBase64(payload), commitMsg || "chore(feed): atualiza rascunhos no Studio");
      return { ok: true };
    },

    async upsertDraft(draftObj, commitMsg) {
      const mutator = (arr) => {
        const idx = arr.findIndex(d => d.id === draftObj.id);
        if (idx >= 0) arr[idx] = draftObj;
        else arr.unshift(draftObj);
        return arr;
      };
      if (activeMode === "local") {
        const curRes = await fetch("/api/data?t=" + Date.now(), { cache: "no-store" });
        const curJson = curRes.ok ? await curRes.json() : {};
        const nextList = mutator(Array.isArray(curJson.rascunhos) ? curJson.rascunhos : []);
        const r = await this.saveDrafts(nextList, commitMsg);
        return { ok: true, items: nextList, raw: r };
      }
      const nextList = await ghMutateJsonList("feed/rascunhos.json", mutator, commitMsg || `chore(feed): salva rascunho ${draftObj.id}`);
      return { ok: true, items: nextList };
    },

    async deleteDraft(draftId, commitMsg) {
      const mutator = (arr) => arr.filter(d => d.id !== draftId);
      if (activeMode === "local") {
        const curRes = await fetch("/api/data?t=" + Date.now(), { cache: "no-store" });
        const curJson = curRes.ok ? await curRes.json() : {};
        const nextList = mutator(Array.isArray(curJson.rascunhos) ? curJson.rascunhos : []);
        const r = await this.saveDrafts(nextList, commitMsg);
        return { ok: true, items: nextList, raw: r };
      }
      const nextList = await ghMutateJsonList("feed/rascunhos.json", mutator, commitMsg || `chore(feed): exclui rascunho ${draftId}`);
      return { ok: true, items: nextList };
    },

    async savePublished(publicacoesList, commitMsg, pushNow) {
      const payload = JSON.stringify(publicacoesList, null, 2);
      if (activeMode === "local") {
        const res = await fetch("/api/save-published", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({
            publicacoes: publicacoesList,
            commitMsg: commitMsg || "feat(feed): atualiza publicacoes via Lastro Norte Studio",
            gitPush: pushNow !== false && !!loadConfig().autoGitPush
          })
        });
        const j = await res.json();
        if (!res.ok || !j.ok) throw new Error(j.error || "Erro ao publicar localmente.");
        return j;
      }
      await ghPutContent("feed/publicacoes.json", utf8ToBase64(payload), commitMsg || "feat(feed): publica/atualiza materia via Lastro Norte Studio");
      return { ok: true, pushed: true };
    },

    async upsertPublished(postObj, commitMsg, pushNow) {
      const mutator = (arr) => {
        const idx = arr.findIndex(p => p.id === postObj.id);
        if (idx >= 0) arr[idx] = postObj;
        else arr.unshift(postObj);
        return arr.sort((a, b) => String(b.data_iso || "").localeCompare(String(a.data_iso || "")));
      };
      if (activeMode === "local") {
        const curRes = await fetch("/api/data?t=" + Date.now(), { cache: "no-store" });
        const curJson = curRes.ok ? await curRes.json() : {};
        const nextList = mutator(Array.isArray(curJson.publicacoes) ? curJson.publicacoes : []);
        const r = await this.savePublished(nextList, commitMsg, pushNow);
        return { ok: true, items: nextList, raw: r };
      }
      const nextList = await ghMutateJsonList("feed/publicacoes.json", mutator, commitMsg || `feat(feed): publica "${postObj.titulo}"`);
      return { ok: true, pushed: true, items: nextList };
    },

    async deletePublished(postId, commitMsg, pushNow) {
      const mutator = (arr) => arr.filter(p => p.id !== postId);
      if (activeMode === "local") {
        const curRes = await fetch("/api/data?t=" + Date.now(), { cache: "no-store" });
        const curJson = curRes.ok ? await curRes.json() : {};
        const nextList = mutator(Array.isArray(curJson.publicacoes) ? curJson.publicacoes : []);
        const r = await this.savePublished(nextList, commitMsg, pushNow);
        return { ok: true, items: nextList, raw: r };
      }
      const nextList = await ghMutateJsonList("feed/publicacoes.json", mutator, commitMsg || `chore(feed): exclui publicacao ${postId}`);
      return { ok: true, pushed: true, items: nextList };
    }
  };

  global.LNStudioStorage = StudioStorage;
})(window);
