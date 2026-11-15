(() => {
  "use strict";

  // URL de tu Cloudflare Worker (ej. "https://trabajopolis-gemini.tu-usuario.workers.dev")
  const GEMINI_PROXY_URL = "https://yellow-forest-df35.hernanjefe2004.workers.dev";

  let todasOfertas = [];
  let ofertasFiltradas = [];
  let cvTexto = "";
  let cvSkills = [];

  const SKILLS_DIC = {
    "Excel": /\bexcel\b/i,
    "SQL": /\bsql\b|\bpostgres|\bmysql\b|\bsql\s*server\b/i,
    "Inglés": /\bingl[eé]s\b|\benglish\b/i,
    "Python": /\bpython\b/i,
    "R": /(^|[^.\w])R([^.\w]|$)|\blenguaje\s+r\b/,
    "Power BI": /\bpower\s*bi\b/i,
    "SAP": /\bsap\b/i,
    "Ventas": /\bventas?\b|\bcomercial(es)?\b|\bsell-out\b/i,
    "Contabilidad": /\bcontabilidad\b|\bcontable\b|\bcpa\b|\btributari[oa]\b/i,
    "Finanzas": /\bfinanzas?\b|\bfinancier[oa]s?\b|\bflujos?\s+de\s+caja\b/i,
    "Marketing Digital": /\bmarketing\s+digital\b|\bmeta\s+ads\b|\bgoogle\s+ads\b|\bgoogle\s+analytics\b/i,
    "Liderazgo": /\bliderazgo\b|\bliderar\b/i,
    "Comunicación": /\bcomunicaci[oó]n\b/i,
    "Atención al Cliente": /\batenci[oó]n\s+al\s+cliente\b/i,
    "Logística": /\blog[ií]stica\b|\bcadena\s+de\s+suministro\b|\bimportacion(es)?\b/i,
    "AWS": /\baws\b|\bamazon\s+web\s+services\b/i,
    "React": /\breact\b/i,
    "Java": /\bjava\b(?!script)/i,
    "Scrum": /\bscrum\b|\b[aá]gil\b/i,
    "Estadística": /\bestad[ií]stica\b|\bmodel(os|amiento)\s+predictiv/i,
    "Gestión de Proyectos": /\bgesti[oó]n\s+de\s+proyectos\b|\bms\s+project\b/i,
    "AutoCAD": /\bautocad\b|\bcivil\s*3d\b/i
  };

  const STOPWORDS_ES = new Set([
    "para", "con", "por", "los", "las", "del", "una", "uno", "unos", "unas",
    "como", "pero", "sobre", "entre", "desde", "hasta", "ante", "bajo",
    "empresa", "busca", "buscamos", "requisitos", "experiencia", "trabajo",
    "oferta", "bolivia", "puesto", "cargo", "area", "área", "manejo",
    "dominio", "nivel", "anos", "años", "mínimo", "minimo", "excluyente",
    "deseable", "ofrecemos", "beneficios", "modalidad", "horario"
  ]);

  const CV_DEMO = [
    "CARLOS MENDOZA VARGAS",
    "La Paz, Bolivia | Ingeniero Comercial & Analista de Inteligencia de Negocios",
    "PERFIL PROFESIONAL:",
    "Profesional con 3 años de experiencia en análisis de datos comerciales, control de gestión y automatización de reportes en banca y consumo masivo en Bolivia.",
    "EXPERIENCIA:",
    "- Analista de Business Intelligence (2024 - Presente): Desarrollo de tableros en Power BI, consultas en SQL Server y PostgreSQL, automatización de reportes en Excel avanzado y R.",
    "- Asistente Analítico de Finanzas (2022 - 2024): Elaboración de flujos de caja, soporte en análisis financiero, estadística descriptiva y presentaciones ejecutivas.",
    "HABILIDADES TÉCNICAS: SQL, Excel avanzado, Power BI, R, Estadística, Finanzas, Ventas, Comunicación efectiva.",
    "IDIOMAS: Español (nativo), Inglés (intermedio B1)."
  ].join("\n");

  // --- Utilidades HTML / Markdown ---
  const escapeHtml = (str) => String(str ?? "")
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;")
    .replace(/'/g, "&#39;");

  const formatInlineMarkdown = (escaped) => escaped
    .replace(/\[([^\]]+)\]\((https?:\/\/[^\s)]+)\)/g, '<a href="$2" target="_blank" rel="noopener noreferrer">$1</a>')
    .replace(/\*\*([^*]+)\*\*/g, "<strong>$1</strong>")
    .replace(/`([^`]+)`/g, "<code>$1</code>");

  const markdownToHtml = (mdText) => {
    const lines = String(mdText || "").split(/\r?\n/);
    const out = [];
    let inList = false;

    const closeList = () => {
      if (inList) {
        out.push("</ul>");
        inList = false;
      }
    };

    for (const rawLine of lines) {
      const line = rawLine.trim();
      if (!line) {
        closeList();
        continue;
      }
      if (/^[-*_]{3,}$/.test(line)) {
        closeList();
        out.push("<hr>");
        continue;
      }
      if (/^#{2,3}\s+/.test(line)) {
        closeList();
        out.push(`<h3>${formatInlineMarkdown(escapeHtml(line.replace(/^#{2,3}\s+/, "")))}</h3>`);
        continue;
      }
      if (/^[-*]\s+/.test(line)) {
        if (!inList) {
          out.push("<ul>");
          inList = true;
        }
        out.push(`<li>${formatInlineMarkdown(escapeHtml(line.replace(/^[-*]\s+/, "")))}</li>`);
        continue;
      }
      closeList();
      out.push(`<p>${formatInlineMarkdown(escapeHtml(line))}</p>`);
    }
    closeList();
    return out.join("");
  };

  // --- Utilidades Analiticas y NLP ---
  const detectarSkills = (texto) => {
    const t = String(texto || "");
    if (!t.trim()) return [];
    return Object.keys(SKILLS_DIC).filter((k) => SKILLS_DIC[k].test(t));
  };

  const normalizarTexto = (str) => String(str || "")
    .normalize("NFD")
    .replace(/[\u0300-\u036f]/g, "")
    .toLowerCase();

  const getOfferSkills = (o) => {
    if (Array.isArray(o.skills)) return o.skills;
    if (typeof o.skills === "string" && o.skills.trim()) return [o.skills.trim()];
    return detectarSkills(`${o.titulo} ${o.descripcion_completa}`);
  };

  const tokenizar = (texto) => {
    const clean = normalizarTexto(texto)
      .replace(/[^a-z0-9\s]/g, " ")
      .replace(/\s+/g, " ")
      .trim();
    if (!clean) return [];
    const set = new Set();
    for (const w of clean.split(" ")) {
      if (w.length >= 3 && !STOPWORDS_ES.has(w)) set.add(w);
    }
    return Array.from(set);
  };

  const tieneSalario = (sal) => {
    const s = String(sal || "").trim().toLowerCase();
    return s !== "" && !["no especificado", "false", "no", "na", "0", "a convenir"].includes(s) && /[0-9]/.test(s);
  };

  const calcularAfinidad = (dfOfertas, textoCv) => {
    const sCv = detectarSkills(textoCv);
    const tCv = new Set(tokenizar(textoCv));
    return dfOfertas.map((of) => {
      const txtOf = `${of.titulo} ${of.descripcion_completa}`;
      const sOf = Array.isArray(of.skills) && of.skills.length ? of.skills : detectarSkills(txtOf);
      const tOf = tokenizar(txtOf);

      const coin = sOf.filter((s) => sCv.includes(s));
      const falt = sOf.filter((s) => !sCv.includes(s));

      const ratioSkills = sOf.length > 0 ? coin.length / sOf.length : 0.3;
      let tCoin = 0;
      for (const t of tOf) if (tCv.has(t)) tCoin++;
      const ratioTokens = tOf.length > 0 ? tCoin / Math.min(tOf.length, 35) : 0;

      const pct = Math.min(98, Math.max(8, Math.round((0.72 * ratioSkills + 0.28 * Math.min(1, ratioTokens)) * 1000) / 10));
      return {
        ...of,
        afinidad: pct,
        skillsCoincidentes: coin,
        skillsFaltantes: falt
      };
    }).sort((a, b) => b.afinidad - a.afinidad);
  };

  // --- Navegacion por Pestanas ---
  const tabs = Array.from(document.querySelectorAll('[role="tab"]'));
  const panels = Array.from(document.querySelectorAll('[role="tabpanel"]'));

  const activateTab = (tab) => {
    tabs.forEach((t) => t.setAttribute("aria-selected", String(t === tab)));
    const targetId = tab.getAttribute("aria-controls") ||
      (tab.id === "tab-mercado" ? "panel-mercado" : "panel-asesor");

    panels.forEach((p) => {
      if (p.id === targetId) {
        p.removeAttribute("hidden");
      } else {
        p.setAttribute("hidden", "until-found");
      }
    });

    if (targetId === "panel-mercado" && window.Plotly) {
      setTimeout(() => {
        ["plot-ciudad", "plot-habilidades", "plot-modalidad", "plot-empresas"].forEach((id) => {
          const el = document.getElementById(id);
          if (el && el.data) window.Plotly.Plots.resize(el);
        });
      }, 60);
    }
  };

  tabs.forEach((tab) => {
    tab.addEventListener("click", () => activateTab(tab));
    tab.addEventListener("keydown", (e) => {
      const idx = tabs.indexOf(tab);
      if (e.key === "ArrowRight") activateTab(tabs[(idx + 1) % tabs.length]);
      if (e.key === "ArrowLeft") activateTab(tabs[(idx - 1 + tabs.length) % tabs.length]);
    });
  });

  // --- Filtros, KPIs, Graficos Plotly y Tabla ---
  const filtroCiudad = document.getElementById("filtro-ciudad");
  const filtroSalario = document.getElementById("filtro-salario");
  const buscarOferta = document.getElementById("buscar-oferta");
  const modalidadChecks = Array.from(document.querySelectorAll('input[name="modalidad"]'));
  const chatCiudad = document.getElementById("chat-ciudad");
  const chatOferta = document.getElementById("chat-oferta");

  const poblarSelectores = (ofertas) => {
    const ciudades = Array.from(new Set(ofertas.map((o) => o.ciudad).filter(Boolean))).sort();
    const selVal = filtroCiudad.value || "Todas";
    const chatVal = chatCiudad.value || "Todas";

    [filtroCiudad, chatCiudad].forEach((sel, idx) => {
      sel.innerHTML = '<option value="Todas">Todas</option>';
      for (const c of ciudades) {
        const opt = document.createElement("option");
        opt.value = c;
        opt.textContent = c;
        sel.appendChild(opt);
      }
      sel.value = ciudades.includes(idx === 0 ? selVal : chatVal) ? (idx === 0 ? selVal : chatVal) : "Todas";
    });

    chatOferta.innerHTML = "";
    ofertas.forEach((of) => {
      const opt = document.createElement("option");
      opt.value = of.id_oferta;
      opt.textContent = `${of.titulo} — ${of.empresa}`;
      chatOferta.appendChild(opt);
    });
  };

  const renderizarCharts = (ofertas) => {
    if (!window.Plotly) return;
    const layoutBase = {
      margin: { l: 120, r: 20, t: 10, b: 30 },
      paper_bgcolor: "rgba(0,0,0,0)",
      plot_bgcolor: "rgba(0,0,0,0)",
      font: { family: "Inter, system-ui, sans-serif", size: 11, color: "#3f3f46" },
      height: 270
    };
    const config = { displayModeBar: false, responsive: true };

    // 1. Por ciudad
    const cMap = {};
    ofertas.forEach((o) => { cMap[o.ciudad] = (cMap[o.ciudad] || 0) + 1; });
    const cEntries = Object.entries(cMap).sort((a, b) => a[1] - b[1]);
    window.Plotly.react("plot-ciudad", [{
      type: "bar",
      orientation: "h",
      x: cEntries.map((e) => e[1]),
      y: cEntries.map((e) => e[0]),
      marker: { color: "#18181b", cornerradius: 3 }
    }], { ...layoutBase, xaxis: { gridcolor: "#f4f4f5" } }, config);

    // 2. Top 10 habilidades
    const sMap = {};
    ofertas.forEach((o) => {
      const sks = Array.isArray(o.skills) ? o.skills : detectarSkills(`${o.titulo} ${o.descripcion_completa}`);
      sks.forEach((s) => { sMap[s] = (sMap[s] || 0) + 1; });
    });
    const sEntries = Object.entries(sMap).sort((a, b) => b[1] - a[1]).slice(0, 10).reverse();
    window.Plotly.react("plot-habilidades", [{
      type: "bar",
      orientation: "h",
      x: sEntries.map((e) => e[1]),
      y: sEntries.map((e) => e[0]),
      marker: { color: "#2563eb", cornerradius: 3 }
    }], { ...layoutBase, xaxis: { gridcolor: "#f4f4f5" } }, config);

    // 3. Modalidad
    const mMap = {};
    ofertas.forEach((o) => { mMap[o.modalidad] = (mMap[o.modalidad] || 0) + 1; });
    const mEntries = Object.entries(mMap);
    window.Plotly.react("plot-modalidad", [{
      type: "pie",
      hole: 0.56,
      labels: mEntries.map((e) => e[0]),
      values: mEntries.map((e) => e[1]),
      marker: { colors: ["#18181b", "#2563eb", "#10b981"] },
      textinfo: "label+percent"
    }], { ...layoutBase, margin: { l: 20, r: 20, t: 15, b: 15 }, showlegend: false }, config);

    // 4. Empresas
    const eMap = {};
    ofertas.forEach((o) => {
      const emp = (o.empresa || "Confidencial").slice(0, 28);
      eMap[emp] = (eMap[emp] || 0) + 1;
    });
    const eEntries = Object.entries(eMap).sort((a, b) => b[1] - a[1]).slice(0, 8).reverse();
    window.Plotly.react("plot-empresas", [{
      type: "bar",
      orientation: "h",
      x: eEntries.map((e) => e[1]),
      y: eEntries.map((e) => e[0]),
      marker: { color: "#52525b", cornerradius: 3 }
    }], { ...layoutBase, margin: { l: 150, r: 20, t: 10, b: 30 }, xaxis: { gridcolor: "#f4f4f5" } }, config);
  };

  const renderizarTabla = (rows) => {
    const tbody = document.getElementById("jobs-tbody");
    const conteo = document.getElementById("tabla-conteo");
    conteo.textContent = `${rows.length} ${rows.length === 1 ? "vacante" : "vacantes"}`;

    if (!rows.length) {
      tbody.innerHTML = '<tr><td colspan="7" class="empty-row">Sin vacantes para los filtros seleccionados.</td></tr>';
      return;
    }

    tbody.innerHTML = rows.slice(0, 500).map((r) => {
      const modClass = r.modalidad === "Remoto"
        ? "badge-remoto"
        : (r.modalidad === "Híbrido" ? "badge-hibrido" : "badge-presencial");
      return `<tr>
        <td class="cell-title">${escapeHtml(r.titulo)}</td>
        <td>${escapeHtml(r.empresa)}</td>
        <td>${escapeHtml(r.ciudad)}</td>
        <td><span class="badge ${modClass}">${escapeHtml(r.modalidad)}</span></td>
        <td>${escapeHtml(r.fecha_publicacion)}</td>
        <td>${escapeHtml(r.salario_mencionado)}</td>
        <td><a class="job-link" href="${escapeHtml(r.url)}" target="_blank" rel="noopener noreferrer">Ver</a></td>
      </tr>`;
    }).join("");
  };

  const aplicarFiltros = () => {
    const ciu = filtroCiudad.value;
    const mods = new Set(modalidadChecks.filter((c) => c.checked).map((c) => c.value));
    const sal = filtroSalario.value;
    const q = buscarOferta.value.trim().toLowerCase();

    ofertasFiltradas = todasOfertas.filter((o) => {
      if (ciu !== "Todas" && o.ciudad !== ciu) return false;
      if (!mods.has(o.modalidad)) return false;
      const visSal = tieneSalario(o.salario_mencionado);
      if (sal === "con_salario" && !visSal) return false;
      if (sal === "sin_salario" && visSal) return false;
      if (q) {
        const hay = `${o.titulo} ${o.empresa} ${o.ciudad} ${o.descripcion_completa}`.toLowerCase();
        if (!hay.includes(q)) return false;
      }
      return true;
    });

    // KPIs
    document.getElementById("kpi-total").textContent = String(ofertasFiltradas.length);
    if (ofertasFiltradas.length > 0) {
      const cMap = {};
      ofertasFiltradas.forEach((o) => { cMap[o.ciudad] = (cMap[o.ciudad] || 0) + 1; });
      const topC = Object.entries(cMap).sort((a, b) => b[1] - a[1])[0];
      document.getElementById("kpi-ciudad").textContent = `${topC[0]} (${topC[1]})`;

      const flex = ofertasFiltradas.filter((o) => o.modalidad === "Híbrido" || o.modalidad === "Remoto").length;
      document.getElementById("kpi-modalidad").textContent = `${((flex / ofertasFiltradas.length) * 100).toFixed(1)}%`;

      const salVis = ofertasFiltradas.filter((o) => tieneSalario(o.salario_mencionado)).length;
      document.getElementById("kpi-salario").textContent = `${((salVis / ofertasFiltradas.length) * 100).toFixed(1)}%`;
    } else {
      document.getElementById("kpi-ciudad").textContent = "Sin datos";
      document.getElementById("kpi-modalidad").textContent = "0%";
      document.getElementById("kpi-salario").textContent = "0%";
    }

    renderizarCharts(ofertasFiltradas);
    renderizarTabla(ofertasFiltradas);
  };

  filtroCiudad.addEventListener("change", aplicarFiltros);
  filtroSalario.addEventListener("change", aplicarFiltros);
  buscarOferta.addEventListener("input", aplicarFiltros);
  modalidadChecks.forEach((c) => c.addEventListener("change", aplicarFiltros));

  // --- Cargar ofertas.json ---
  const cargarDatosJson = async () => {
    try {
      const resp = await fetch(`./data/ofertas.json?v=${Date.now()}`);
      if (!resp.ok) throw new Error(`HTTP ${resp.status}`);
      const json = await resp.json();
      todasOfertas = Array.isArray(json.ofertas) ? json.ofertas : [];
      poblarSelectores(todasOfertas);
      aplicarFiltros();
    } catch (err) {
      console.error("Error cargando ofertas.json:", err);
    }
  };

  // --- Subida y Lectura de CV (PDF.js) ---
  const cvFileInput = document.getElementById("cv-file-input");
  const btnUploadCv = document.getElementById("btn-upload-cv");
  const btnDemoCv = document.getElementById("btn-demo-cv");
  const cvStatus = document.getElementById("cv-status");
  const cvSkillsList = document.getElementById("cv-skills-list");

  const actualizarVistaCv = (nombre) => {
    cvSkills = detectarSkills(cvTexto);
    cvStatus.innerHTML = `<span class="cv-loaded">${escapeHtml(nombre)}</span>`;
    cvSkillsList.innerHTML = cvSkills.length
      ? cvSkills.map((s) => `<span class="skill-tag">${escapeHtml(s)}</span>`).join("")
      : '<span class="cv-empty">Sin habilidades clave detectadas</span>';
  };

  btnUploadCv.addEventListener("click", () => cvFileInput.click());

  cvFileInput.addEventListener("change", async (e) => {
    const file = e.target.files && e.target.files[0];
    if (!file) return;
    cvStatus.innerHTML = '<span class="cv-empty">Leyendo PDF...</span>';
    try {
      const buf = await file.arrayBuffer();
      if (window.pdfjsLib) {
        window.pdfjsLib.GlobalWorkerOptions.workerSrc =
          "https://cdnjs.cloudflare.com/ajax/libs/pdf.js/3.11.174/pdf.worker.min.js";
        const pdf = await window.pdfjsLib.getDocument({ data: buf }).promise;
        let fullText = "";
        for (let p = 1; p <= pdf.numPages; p++) {
          const page = await pdf.getPage(p);
          const content = await page.getTextContent();
          fullText += content.items.map((it) => it.str).join(" ") + "\n";
        }
        cvTexto = fullText.trim();
        actualizarVistaCv(file.name);
      }
    } catch (err) {
      cvStatus.innerHTML = '<span class="cv-empty">No se pudo leer el PDF</span>';
    }
  });

  btnDemoCv.addEventListener("click", () => {
    cvTexto = CV_DEMO;
    actualizarVistaCv("CV Ejemplo (Carlos Mendoza)");
  });

  // --- Motor RAG sobre TODAS las ofertas ---
  const chatMessages = document.getElementById("chat-messages");
  const chatForm = document.getElementById("chat-form");
  const chatInput = document.getElementById("chat-input");
  const chatSubmit = document.getElementById("chat-submit");
  const quickBtns = Array.from(document.querySelectorAll(".pill-btn"));

  const appendMessage = (role, content, isMarkdown = false) => {
    const wrapper = document.createElement("div");
    wrapper.className = `msg ${role === "user" ? "msg-user" : "msg-assistant"}`;
    const bubble = document.createElement("div");
    bubble.className = "msg-bubble";
    bubble.innerHTML = isMarkdown ? markdownToHtml(content) : escapeHtml(content);
    wrapper.appendChild(bubble);
    chatMessages.appendChild(wrapper);
    chatMessages.scrollTop = chatMessages.scrollHeight;
    return wrapper;
  };

  const responderRagSobreTodas = (consulta, esCarta) => {
    if (!todasOfertas.length) {
      return "Aún estoy cargando las vacantes de Trabajopolis. Intenta nuevamente en unos segundos.";
    }

    const ciu = chatCiudad.value;
    let pool = ciu === "Todas"
      ? todasOfertas
      : todasOfertas.filter((o) => o.ciudad === ciu || o.ciudad === "Nacional");
    if (!pool.length) pool = todasOfertas;

    const qLow = normalizarTexto(consulta);

    // 0. Saludos o resumen general
    if (/^(hola|buenos|buenas|hey|ayuda|que puedes hacer|resumen)/.test(qLow.trim())) {
      const ciudadesCount = {};
      pool.forEach((o) => { ciudadesCount[o.ciudad] = (ciudadesCount[o.ciudad] || 0) + 1; });
      const topC = Object.entries(ciudadesCount).sort((a, b) => b[1] - a[1]).slice(0, 4)
        .map(([c, n]) => `**${c}** (${n})`).join(", ");
      return [
        `### Asesor Laboral activo sobre ${pool.length} vacantes de Trabajopolis`,
        `Principales ciudades disponibles: ${topC}.`,
        "",
        "Puedes pedirme:",
        "- **Compatibilidad con tu CV** (sube tu PDF o presiona *Probar con CV ejemplo*)",
        "- **Búsqueda por puesto o ciudad** (ej. *contador en La Paz*, *sistemas*, *ventas Santa Cruz*)",
        "- **Auditoría de alertas reales** o **brechas de habilidades**",
        "- **Carta de presentación** para la vacante seleccionada"
      ].join("\n");
    }

    // 1. Carta de presentacion
    if (esCarta || /carta|postulaci|propuesta/.test(qLow)) {
      const sel = pool.find((o) => o.id_oferta === chatOferta.value) || pool[0];
      const skillsComunes = getOfferSkills(sel).filter((s) => cvSkills.includes(s));
      return [
        `### Carta de Presentación — ${sel.titulo} (${sel.empresa})`,
        "",
        `Estimado equipo de **${sel.empresa}**,`,
        "",
        `Me dirijo a ustedes con entusiasmo para postular al puesto de **${sel.titulo}** en **${sel.ciudad}** (modalidad **${sel.modalidad}**).`,
        skillsComunes.length
          ? `Mi experiencia práctica en **${skillsComunes.join(", ")}** se alinea directamente con los requerimientos clave de la vacante.`
          : "Mi formación y experiencia profesional me permiten adaptarme rápidamente a los objetivos operativos del cargo.",
        "",
        "Quedo a disposición para ampliar detalles sobre mi trayectoria en una entrevista.",
        "",
        `Enlace directo: [Ver oferta](${sel.url})`
      ].join("\n");
    }

    // 2. Red Flags
    if (/red\s*flag|alerta|abus|ocult|segura|sin\s*alerta/.test(qLow)) {
      const limpias = pool.filter((o) => o.nivel_riesgo === "Sin alertas");
      const conAlerta = pool.filter((o) => o.nivel_riesgo !== "Sin alertas");
      const topLimpias = limpias.slice(0, 6).map((o) =>
        `- **${o.titulo}** (${o.empresa} · ${o.ciudad} · ${o.modalidad}) — Salario: ${o.salario_mencionado} — [Ver oferta](${o.url})`
      );
      const topAlertas = conAlerta.slice(0, 5).map((o) =>
        `- **${o.titulo}** (${o.empresa}): *${o.nivel_riesgo}* (${o.detalle_red_flags}) — [Ver oferta](${o.url})`
      );
      return [
        `### Auditoría de Alertas sobre ${pool.length} vacantes activas`,
        `**${limpias.length}** vacantes no presentan señales de alerta graves y **${conAlerta.length}** muestran observaciones.`,
        "",
        "**Vacantes recomendadas sin alertas reales:**",
        ...(topLimpias.length ? topLimpias : ["- No se encontraron vacantes sin observaciones en este filtro."]),
        "",
        "**Ejemplos con alertas detectadas:**",
        ...(topAlertas.length ? topAlertas : ["- Ninguna alerta crítica detectada."])
      ].join("\n");
    }

    // 3. Brecha de habilidades
    if (/habilidad|brecha|aprender|falta|skill/.test(qLow)) {
      const freq = {};
      pool.forEach((o) => getOfferSkills(o).forEach((s) => { freq[s] = (freq[s] || 0) + 1; }));
      const ranking = Object.entries(freq).sort((a, b) => b[1] - a[1]);
      const brechas = ranking.filter(([s]) => !cvSkills.includes(s)).slice(0, 6);
      const cubiertas = ranking.filter(([s]) => cvSkills.includes(s)).slice(0, 6);

      return [
        `### Habilidades más demandadas (analizadas en ${pool.length} ofertas)`,
        "",
        "**Tus fortalezas alineadas al mercado:**",
        ...(cubiertas.length ? cubiertas.map(([s, n]) => `- **${s}**: solicitada en ${n} vacantes`) : ["- Sube tu CV en PDF o usa el CV ejemplo para comparar."]),
        "",
        "**Principales brechas a reforzar:**",
        ...(brechas.length ? brechas.map(([s, n]) => `- **${s}**: solicitada en ${n} vacantes`) : ["- Cubres todas las habilidades principales detectadas."])
      ].join("\n");
    }

    // 4. Matching con CV cuando se pide compatibilidad
    if (/mi\s*cv|compatibilidad|afinidad/.test(qLow)) {
      if (!cvTexto.trim()) {
        return "Para calcular tu porcentaje de afinidad necesito tu currículum. Sube tu **CV en PDF** o haz clic en **Probar con CV ejemplo** en el panel izquierdo.";
      }
      const matched = calcularAfinidad(pool, cvTexto).slice(0, 8);
      return [
        `### Top ${matched.length} vacantes compatibles (de ${pool.length} analizadas)`,
        ...matched.map((m, idx) =>
          `${idx + 1}. **${m.titulo}** (${m.empresa} · ${m.ciudad}) — **Afinidad: ${m.afinidad}%**\n` +
          `   - Coincidencias: ${m.skillsCoincidentes.length ? m.skillsCoincidentes.join(", ") : "Experiencia general"}\n` +
          `   - Por reforzar: ${m.skillsFaltantes.length ? m.skillsFaltantes.join(", ") : "Ninguna crítica"}\n` +
          `   - [Ver oferta](${m.url})`
        )
      ].join("\n\n");
    }

    // 5. Busqueda directa por palabras clave sobre TODAS las ofertas
    const convStop = new Set([
      "analiza", "ofertas", "afinidad", "porcentaje", "dime", "trabajos", "empleos",
      "vacantes", "quiero", "buscar", "busco", "muestra", "muestrame", "todos", "todas",
      "que", "cual", "cuales", "tienes", "hay", "dame", "necesito", "puedes", "favor",
      "recomienda", "recomiendame", "disponibles", "hoy", "area", "puesto", "sobre"
    ]);
    const tokensQ = tokenizar(consulta).filter((t) => !convStop.has(t));

    if (tokensQ.length === 0 && cvTexto.trim()) {
      const matched = calcularAfinidad(pool, cvTexto).slice(0, 8);
      return [
        `### Top ${matched.length} vacantes compatibles (de ${pool.length} analizadas)`,
        ...matched.map((m, idx) =>
          `${idx + 1}. **${m.titulo}** (${m.empresa} · ${m.ciudad}) — **Afinidad: ${m.afinidad}%**\n` +
          `   - [Ver oferta](${m.url})`
        )
      ].join("\n\n");
    }

    const scored = pool.map((o) => {
      const hay = normalizarTexto(`${o.titulo} ${o.empresa} ${o.ciudad} ${o.descripcion_completa}`);
      const hits = tokensQ.reduce((acc, t) => acc + (hay.includes(t) ? 1 : 0), 0);
      return { o, hits };
    }).filter((x) => tokensQ.length === 0 || x.hits > 0)
      .sort((a, b) => b.hits - a.hits);

    const muestra = scored.slice(0, 10).map((x) =>
      `- **${x.o.titulo}** — ${x.o.empresa} (${x.o.ciudad} · ${x.o.modalidad} · Salario: ${x.o.salario_mencionado}) — [Ver oferta](${x.o.url})`
    );
    return [
      `### Resultados encontrados (${scored.length} de ${pool.length} vacantes analizadas)`,
      ...(muestra.length ? muestra : ["No encontré coincidencias exactas para esa búsqueda en el filtro actual."]),
      "",
      scored.length > 10 ? `*Mostrando las 10 más relevantes de ${scored.length} coincidencias totales.*` : ""
    ].join("\n");
  };

  const construirPromptSistemaGemini = () => {
    const ciu = chatCiudad.value;
    let pool = ciu === "Todas"
      ? todasOfertas
      : todasOfertas.filter((o) => o.ciudad === ciu || o.ciudad === "Nacional");
    if (!pool.length) pool = todasOfertas;

    const ordenadas = cvTexto.trim() ? calcularAfinidad(pool, cvTexto) : pool;
    const ofertasCtx = ordenadas.slice(0, 400).map((o) =>
      `[ID:${o.id_oferta}] ${o.titulo} | Empresa: ${o.empresa} | Ciudad: ${o.ciudad} | Modalidad: ${o.modalidad} | Salario: ${o.salario_mencionado}` +
      (o.afinidad ? ` | Afinidad: ${o.afinidad}%` : "") +
      ` | Skills: ${getOfferSkills(o).join(", ") || "Generales"} | RedFlags(${o.nivel_riesgo}): ${o.detalle_red_flags} | Enlace: [Ver oferta](${o.url}) | Resumen: ${String(o.descripcion_completa || "").slice(0, 140)}`
    ).join("\n");

    const cvBloque = cvTexto.trim()
      ? `CV DEL USUARIO:\nSkills detectadas: ${cvSkills.join(", ") || "Generales"}\nTexto:\n${cvTexto.slice(0, 3500)}`
      : "CV DEL USUARIO: Aun no cargado.";

    return [
      "Eres un Asesor Laboral IA Senior para Bolivia (portal Trabajopolis).",
      "Responde en español claro en Markdown basandote EXCLUSIVAMENTE en las vacantes provistas.",
      "Nunca inventes ofertas ni URLs; usa siempre [Ver oferta](url).",
      "Trata las modalidades Híbrido y Remoto como beneficios positivos/neutrales, NUNCA como bandera roja.",
      "",
      cvBloque,
      "",
      `OFERTAS ACTIVAS (${ordenadas.length} en contexto):`,
      ofertasCtx
    ].join("\n");
  };

  const enviarConsulta = async (texto, esCarta = false) => {
    const clean = String(texto || "").trim();
    if (!clean) return;
    appendMessage("user", clean, false);
    chatInput.value = "";

    const motorSel = document.getElementById("chat-motor");
    const usarGemini = !motorSel || motorSel.value === "gemini";
    const proxyUrl = (GEMINI_PROXY_URL || localStorage.getItem("gemini_proxy_url") || "").trim();
    if (usarGemini && proxyUrl) {
      chatSubmit.disabled = true;
      const typingEl = appendMessage("assistant", "Analizando con Gemini...", false);
      try {
        let userPrompt = clean;
        if (esCarta) {
          const sel = todasOfertas.find((o) => o.id_oferta === chatOferta.value);
          if (sel) userPrompt += `\n\n[Vacante seleccionada: ${sel.titulo} en ${sel.empresa} (${sel.ciudad}) — ${sel.url}]`;
        }
        const resp = await fetch(proxyUrl, {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify({
            systemPrompt: construirPromptSistemaGemini(),
            userPrompt
          })
        });
        const data = await resp.json();
        typingEl.remove();
        if (resp.ok && data.text) {
          appendMessage("assistant", data.text, true);
          chatSubmit.disabled = false;
          return;
        }
      } catch (err) {
        typingEl.remove();
      } finally {
        chatSubmit.disabled = false;
      }
    }

    const resp = responderRagSobreTodas(clean, esCarta);
    appendMessage("assistant", resp, true);
  };

  chatForm.addEventListener("submit", (e) => {
    e.preventDefault();
    enviarConsulta(chatInput.value, false);
  });

  quickBtns.forEach((btn) => {
    btn.addEventListener("click", () => {
      enviarConsulta(btn.dataset.prompt || btn.textContent, btn.dataset.carta === "true");
    });
  });

  cargarDatosJson(false);
})();
