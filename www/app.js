(() => {
  "use strict";

  let ofertasActuales = [];
  let indicadorCarga = null;

  const setShinyInput = (name, value, opts = undefined) => {
    if (window.Shiny && typeof window.Shiny.setInputValue === "function") {
      window.Shiny.setInputValue(name, value, opts);
    }
  };

  const escapeHtml = (str) => {
    return String(str ?? "")
      .replaceAll("&", "&amp;")
      .replaceAll("<", "&lt;")
      .replaceAll(">", "&gt;")
      .replaceAll('"', "&quot;")
      .replaceAll("'", "&#39;");
  };

  const formatInlineMarkdown = (escapedText) => {
    return escapedText
      .replace(/\[([^\]]+)\]\((https?:\/\/[^\s)]+)\)/g, (_, label, url) => {
        return `<a href="${url}" target="_blank" rel="noopener noreferrer">${label}</a>`;
      })
      .replace(/\*\*([^*]+)\*\*/g, "<strong>$1</strong>")
      .replace(/\*([^*]+)\*/g, "<em>$1</em>")
      .replace(/`([^`]+)`/g, "<code>$1</code>");
  };

  const markdownToHtml = (md) => {
    const safe = escapeHtml(md);
    const lines = safe.split(/\r?\n/);
    const out = [];
    let listType = null;

    const closeList = () => {
      if (listType) {
        out.push(`</${listType}>`);
        listType = null;
      }
    };

    for (const rawLine of lines) {
      const line = rawLine.trim();

      if (line === "") {
        closeList();
        continue;
      }

      if (line === "---" || line === "***") {
        closeList();
        out.push("<hr>");
      } else if (line.startsWith("#### ")) {
        closeList();
        out.push(`<h4>${formatInlineMarkdown(line.slice(5))}</h4>`);
      } else if (line.startsWith("### ")) {
        closeList();
        out.push(`<h3>${formatInlineMarkdown(line.slice(4))}</h3>`);
      } else if (line.startsWith("## ")) {
        closeList();
        out.push(`<h3>${formatInlineMarkdown(line.slice(3))}</h3>`);
      } else if (/^[-*]\s+/.test(line)) {
        if (listType !== "ul") {
          closeList();
          listType = "ul";
          out.push("<ul>");
        }
        out.push(`<li>${formatInlineMarkdown(line.replace(/^[-*]\s+/, ""))}</li>`);
      } else if (/^\d+\.\s+/.test(line)) {
        if (listType !== "ol") {
          closeList();
          listType = "ol";
          out.push("<ol>");
        }
        out.push(`<li>${formatInlineMarkdown(line.replace(/^\d+\.\s+/, ""))}</li>`);
      } else {
        closeList();
        out.push(`<p>${formatInlineMarkdown(line)}</p>`);
      }
    }

    closeList();
    return out.join("");
  };

  // --- Navegacion por pestanas (WAI-ARIA / beforematch / focusgroup) ---
  const tabs = Array.from(document.querySelectorAll('[role="tab"]'));
  const panels = Array.from(document.querySelectorAll('[role="tabpanel"]'));

  const selectTab = (targetTab, moveFocus = false) => {
    for (const tab of tabs) {
      const selected = tab === targetTab;
      tab.setAttribute("aria-selected", selected ? "true" : "false");
      tab.toggleAttribute("focusgroupstart", selected);
    }

    for (const panel of panels) {
      const isMatch = panel.getAttribute("aria-labelledby") === targetTab.id;
      if (isMatch) {
        panel.removeAttribute("hidden");
        panel.setAttribute("tabindex", "0");
      } else {
        panel.hidden = "until-found";
        panel.removeAttribute("tabindex");
      }
    }

    if (moveFocus) {
      targetTab.focus();
    }

    if (targetTab.id === "tab-mercado") {
      requestAnimationFrame(() => {
        window.dispatchEvent(new Event("resize"));
      });
    }
  };

  tabs.forEach((tab) => {
    tab.addEventListener("click", () => selectTab(tab));
    tab.addEventListener("keydown", (e) => {
      const idx = tabs.indexOf(tab);
      let nextIdx = null;
      if (e.key === "ArrowRight") nextIdx = (idx + 1) % tabs.length;
      if (e.key === "ArrowLeft") nextIdx = (idx - 1 + tabs.length) % tabs.length;
      if (e.key === "Home") nextIdx = 0;
      if (e.key === "End") nextIdx = tabs.length - 1;
      if (nextIdx !== null) {
        e.preventDefault();
        selectTab(tabs[nextIdx], true);
      }
    });
  });

  panels.forEach((panel) => {
    panel.addEventListener("beforematch", () => {
      const ownerId = panel.getAttribute("aria-labelledby");
      const ownerTab = tabs.find((t) => t.id === ownerId);
      if (ownerTab) selectTab(ownerTab);
    });
  });

  // --- Filtros del Dashboard ---
  const filtroCiudad = document.getElementById("filtro-ciudad");
  const filtroSalario = document.getElementById("filtro-salario");
  const buscarInput = document.getElementById("buscar-oferta");
  const modalidadChecks = Array.from(document.querySelectorAll('input[name="modalidad"]'));

  const enviarFiltrosDashboard = () => {
    const modalidades = modalidadChecks.filter((c) => c.checked).map((c) => c.value);
    setShinyInput("filtro_ciudad", filtroCiudad.value);
    setShinyInput("filtro_modalidad", modalidades.length > 0 ? modalidades : ["__NINGUNA__"]);
    setShinyInput("filtro_salario", filtroSalario.value);
  };

  filtroCiudad.addEventListener("change", enviarFiltrosDashboard);
  filtroSalario.addEventListener("change", enviarFiltrosDashboard);
  modalidadChecks.forEach((c) => c.addEventListener("change", enviarFiltrosDashboard));

  const renderTablaOfertas = () => {
    const tbody = document.getElementById("jobs-tbody");
    const countEl = document.getElementById("tabla-conteo");
    const query = (buscarInput.value || "").trim().toLowerCase();

    const filtradas = ofertasActuales.filter((row) => {
      if (!query) return true;
      const blob = `${row.titulo} ${row.empresa} ${row.ciudad} ${row.modalidad} ${row.salario} ${row.descripcion}`.toLowerCase();
      return blob.includes(query);
    });

    countEl.textContent = `${filtradas.length} ${filtradas.length === 1 ? "vacante" : "vacantes"}`;

    if (filtradas.length === 0) {
      tbody.innerHTML = '<tr><td colspan="7" style="color: #64748b; text-align: center; padding: 1.5rem;">Sin resultados para los filtros seleccionados.</td></tr>';
      return;
    }

    tbody.innerHTML = filtradas.map((r) => {
      const modClass = r.modalidad === "Presencial" ? "badge-soft" : "badge-soft badge-flex";
      const salHtml = r.salario_visible
        ? `<span class="badge-soft badge-salary">${escapeHtml(r.salario)}</span>`
        : '<span style="color: #94a3b8;">No especificado</span>';

      return `<tr>
        <td class="job-title-cell">${escapeHtml(r.titulo)}</td>
        <td>${escapeHtml(r.empresa)}</td>
        <td>${escapeHtml(r.ciudad)}</td>
        <td><span class="${modClass}">${escapeHtml(r.modalidad)}</span></td>
        <td>${escapeHtml(r.fecha)}</td>
        <td>${salHtml}</td>
        <td><a class="job-link" href="${escapeHtml(r.url)}" target="_blank" rel="noopener noreferrer">Ver</a></td>
      </tr>`;
    }).join("");
  };

  buscarInput.addEventListener("input", renderTablaOfertas);

  // --- Scraper bajo demanda ---
  const btnScraper = document.getElementById("btn-scraper");
  btnScraper.addEventListener("click", () => {
    btnScraper.disabled = true;
    btnScraper.textContent = "Actualizando...";
    setShinyInput("btn_actualizar_scraper", Date.now(), { priority: "event" });
  });

  // --- Subida de CV PDF y CV ejemplo ---
  const cvFileInput = document.getElementById("cv-file-input");
  const btnUploadCv = document.getElementById("btn-upload-cv");
  const btnDemoCv = document.getElementById("btn-demo-cv");

  btnUploadCv.addEventListener("click", () => cvFileInput.click());

  cvFileInput.addEventListener("change", () => {
    const file = cvFileInput.files && cvFileInput.files[0];
    if (!file) return;

    const reader = new FileReader();
    reader.onload = () => {
      const dataUrl = String(reader.result || "");
      const base64 = dataUrl.includes(",") ? dataUrl.split(",")[1] : dataUrl;
      setShinyInput("cv_pdf_base64", {
        name: file.name,
        data: base64,
        ts: Date.now()
      }, { priority: "event" });
    };
    reader.readAsDataURL(file);
  });

  btnDemoCv.addEventListener("click", () => {
    setShinyInput("btn_demo_cv", Date.now(), { priority: "event" });
  });

  // --- Preferencias Chat / API ---
  const chatCiudad = document.getElementById("chat-ciudad");
  const chatOferta = document.getElementById("chat-oferta");

  chatCiudad.addEventListener("change", () => {
    setShinyInput("chat_ciudad", chatCiudad.value);
  });

  chatOferta.addEventListener("change", () => {
    setShinyInput("chat_oferta_sel", chatOferta.value);
  });

  // --- Mensajeria de Chat ---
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
    if (isMarkdown) {
      bubble.innerHTML = markdownToHtml(content);
    } else {
      bubble.textContent = content;
    }

    wrapper.appendChild(bubble);
    chatMessages.appendChild(wrapper);
    chatMessages.scrollTop = chatMessages.scrollHeight;
    return wrapper;
  };

  const showTyping = () => {
    removeTyping();
    const el = document.createElement("div");
    el.className = "msg msg-assistant msg-typing";
    el.innerHTML = '<div class="msg-bubble">Analizando...</div>';
    chatMessages.appendChild(el);
    chatMessages.scrollTop = chatMessages.scrollHeight;
    indicadorCarga = el;
  };

  const removeTyping = () => {
    if (indicadorCarga && indicadorCarga.parentNode) {
      indicadorCarga.parentNode.removeChild(indicadorCarga);
    }
    indicadorCarga = null;
  };

  const enviarConsultaChat = (texto, esCarta = false) => {
    const limpio = (texto || "").trim();
    if (!limpio) return;

    appendMessage("user", limpio, false);
    showTyping();
    chatSubmit.disabled = true;

    setShinyInput("chat_consulta", {
      texto: limpio,
      es_carta: esCarta,
      ciudad: chatCiudad.value,
      id_oferta: chatOferta.value,
      ts: Date.now()
    }, { priority: "event" });
  };

  chatForm.addEventListener("submit", (e) => {
    e.preventDefault();
    const val = chatInput.value;
    if (!val.trim()) return;
    chatInput.value = "";
    enviarConsultaChat(val, false);
  });

  quickBtns.forEach((btn) => {
    btn.addEventListener("click", () => {
      const prompt = btn.getAttribute("data-prompt");
      const esCarta = btn.getAttribute("data-carta") === "true";
      enviarConsultaChat(prompt, esCarta);
    });
  });

  // --- Handlers desde R (Shiny.addCustomMessageHandler) ---
  const registrarHandlersShiny = () => {
    if (!window.Shiny || typeof window.Shiny.addCustomMessageHandler !== "function") return;

    window.Shiny.addCustomMessageHandler("actualizar_ui_datos", (payload) => {
      // KPIs
      document.getElementById("kpi-total").textContent = payload.kpis.total_ofertas;
      document.getElementById("kpi-ciudad").textContent = payload.kpis.ciudad_mayor_demanda;
      document.getElementById("kpi-modalidad").textContent = `${payload.kpis.pct_hibrido_remoto}%`;
      document.getElementById("kpi-salario").textContent = `${payload.kpis.pct_salario_transparente}%`;

      // Selectores de ciudades (preservando seleccion actual)
      if (Array.isArray(payload.ciudades)) {
        [filtroCiudad, chatCiudad].forEach((sel) => {
          const prev = sel.value || "Todas";
          sel.innerHTML = payload.ciudades
            .map((c) => `<option value="${escapeHtml(c)}">${escapeHtml(c)}</option>`)
            .join("");
          if (payload.ciudades.includes(prev)) sel.value = prev;
        });
      }

      // Selector de ofertas para carta
      if (Array.isArray(payload.opciones_carta)) {
        const prevOf = chatOferta.value;
        chatOferta.innerHTML = payload.opciones_carta
          .map((o) => `<option value="${escapeHtml(o.id)}">${escapeHtml(o.label)}</option>`)
          .join("");
        if (prevOf && payload.opciones_carta.some((o) => o.id === prevOf)) {
          chatOferta.value = prevOf;
        }
      }

      // Tabla
      ofertasActuales = Array.isArray(payload.ofertas) ? payload.ofertas : [];
      renderTablaOfertas();
    });

    window.Shiny.addCustomMessageHandler("actualizar_cv_ui", (payload) => {
      const statusEl = document.getElementById("cv-status");
      const skillsEl = document.getElementById("cv-skills-list");

      if (!payload.ok) {
        statusEl.innerHTML = `<span class="cv-empty">${escapeHtml(payload.mensaje || "No se pudo leer el archivo")}</span>`;
        skillsEl.innerHTML = "";
        return;
      }

      statusEl.innerHTML = `<span class="cv-loaded-name">${escapeHtml(payload.nombre)}</span>`;
      const skills = Array.isArray(payload.skills) ? payload.skills : [];
      skillsEl.innerHTML = skills
        .map((s) => `<span class="skill-tag">${escapeHtml(s)}</span>`)
        .join("");
    });

    window.Shiny.addCustomMessageHandler("respuesta_chat", (payload) => {
      removeTyping();
      chatSubmit.disabled = false;
      appendMessage("assistant", payload.markdown || "", true);
    });

    window.Shiny.addCustomMessageHandler("estado_scraper", () => {
      btnScraper.disabled = false;
      btnScraper.textContent = "Actualizar datos";
    });
  };

  registrarHandlersShiny();
  if (window.jQuery) {
    window.jQuery(document).on("shiny:connected", () => {
      enviarFiltrosDashboard();
    });
  }
})();
