# ==============================================================================
# Modulo 2: Motor RAG, Analisis de CV, Red Flags y Conexion ellmer
# Archivo: R/rag_utils.R
# Descripcion: Lectura de CV en PDF con pdftools, matching semantico/lexico,
#              deteccion de banderas rojas reales, analisis de brechas (skill gap),
#              generacion de cartas de presentacion y configuracion flexible de
#              ellmer (Gemini / OpenAI) con motor RAG local de respaldo.
# ==============================================================================

suppressPackageStartupMessages({
  library(pdftools)
  library(ellmer)
  library(dplyr)
  library(stringr)
  library(purrr)
  library(tibble)
})

if (!exists("obtener_diccionario_habilidades") && file.exists("R/analytics.R")) {
  source("R/analytics.R", encoding = "UTF-8")
}

# ------------------------------------------------------------------------------
# Lectura de CV en PDF y Extraccion de Habilidades
# ------------------------------------------------------------------------------

#' Extrae texto limpio de un archivo PDF usando pdftools
#' @param ruta_pdf Ruta al archivo PDF subido por el usuario
#' @return Cadena de texto limpia con todo el contenido del CV
extraer_texto_cv <- function(ruta_pdf) {
  if (is.null(ruta_pdf) || !file.exists(ruta_pdf)) {
    return("")
  }

  tryCatch({
    paginas <- pdftools::pdf_text(ruta_pdf)
    texto <- paste(paginas, collapse = "\n")
    texto <- stringr::str_replace_all(texto, "[\\t]+", " ")
    texto <- stringr::str_replace_all(texto, "\\n{3,}", "\n\n")
    stringr::str_trim(texto)
  }, error = function(e) {
    warning("Error al leer el PDF del CV: ", conditionMessage(e))
    ""
  })
}

#' Detecta habilidades clave presentes en un texto (CV u oferta)
#' @param texto Cadena de texto a analizar
#' @return Vector de caracteres con habilidades detectadas
extraer_habilidades_texto <- function(texto) {
  detectar_habilidades_en_texto(texto)
}

#' Retorna un CV de ejemplo realista (Bolivia) para pruebas rapidas en la app
#' @return Cadena de texto simulando el contenido extraido de un CV en PDF
obtener_cv_demo <- function() {
  paste(
    "CARLOS MENDOZA VARGAS",
    "La Paz, Bolivia | Ingeniero Comercial & Analista de Inteligencia de Negocios",
    "PERFIL PROFESIONAL:",
    "Profesional con 3 años de experiencia en análisis de datos comerciales, control de gestión",
    "y automatización de reportes en banca y consumo masivo en Bolivia.",
    "EXPERIENCIA:",
    "- Analista de Business Intelligence (2024 - Presente): Desarrollo de tableros en Power BI,",
    "consultas en SQL Server y PostgreSQL, automatización de reportes en Excel avanzado y R.",
    "Seguimiento a KPIs de ventas, cobertura y retención de clientes.",
    "- Asistente Analítico de Finanzas (2022 - 2024): Elaboración de flujos de caja, soporte",
    "en análisis financiero, estadística descriptiva y presentaciones ejecutivas.",
    "HABILIDADES TÉCNICAS:",
    "SQL, Excel avanzado, Power BI, R, Estadística, Finanzas, Ventas, Comunicación efectiva.",
    "IDIOMAS: Español (nativo), Inglés (intermedio B1).",
    sep = "\n"
  )
}

# ------------------------------------------------------------------------------
# Pre-filtrado y Matching Semantico / Lexico (CV vs. Ofertas)
# ------------------------------------------------------------------------------

#' Tokeniza texto en palabras clave limpias para similitud lexica
#' @param texto Cadena de texto
#' @return Vector unico de palabras clave normalizadas
tokenizar_keywords <- function(texto) {
  if (is.null(texto) || length(texto) == 0 || is.na(texto)) return(character(0))
  stopwords_es <- c(
    "para", "con", "por", "los", "las", "del", "una", "uno", "unos", "unas",
    "como", "pero", "sobre", "entre", "desde", "hasta", "ante", "bajo",
    "empresa", "busca", "buscamos", "requisitos", "experiencia", "trabajo",
    "oferta", "bolivia", "puesto", "cargo", "area", "área", "manejo",
    "dominio", "nivel", "anos", "años", "mínimo", "minimo", "excluyente",
    "deseable", "ofrecemos", "beneficios", "modalidad", "horario"
  )

  t_limpio <- stringr::str_to_lower(as.character(texto)) |>
    stringr::str_replace_all("[^a-záéíóúüñ0-9\\s]", " ") |>
    stringr::str_squish()

  tokens <- unlist(stringr::str_split(t_limpio, "\\s+"))
  tokens <- tokens[nchar(tokens) >= 3 & !(tokens %in% stopwords_es)]
  unique(tokens)
}

#' Calcula compatibilidad entre el CV del usuario y las ofertas scrapeadas
#' @param df_ofertas Dataset de ofertas
#' @param texto_cv Texto extraido del CV
#' @param ciudad_filtro Ciudad seleccionada o "Todas"
#' @param top_k Numero maximo de ofertas compatibles a retornar
#' @return Tibble con porcentaje_afinidad, habilidades_coincidentes, faltantes y justificacion
calcular_matching_cv_ofertas <- function(
  df_ofertas,
  texto_cv,
  ciudad_filtro = "Todas",
  top_k = 8
) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) {
    return(tibble::tibble())
  }

  df_sub <- df_ofertas
  if (!is.null(ciudad_filtro) && ciudad_filtro != "" && ciudad_filtro != "Todas") {
    df_sub <- df_sub |>
      dplyr::filter(ciudad == ciudad_filtro | ciudad == "Nacional")
  }
  if (nrow(df_sub) == 0) return(tibble::tibble())

  skills_cv <- extraer_habilidades_texto(texto_cv)
  tokens_cv <- tokenizar_keywords(texto_cv)

  if (length(skills_cv) == 0 && length(tokens_cv) == 0) {
    return(
      df_sub |>
        dplyr::mutate(
          porcentaje_afinidad = 0,
          habilidades_coincidentes = "",
          habilidades_faltantes = "",
          justificacion = "No se proporcionó texto de CV suficiente para calcular afinidad."
        ) |>
        dplyr::slice_head(n = top_k)
    )
  }

  evaluacion <- purrr::pmap_dfr(
    list(
      id_of = df_sub$id_oferta,
      tit = df_sub$titulo,
      desc = df_sub$descripcion_completa
    ),
    function(id_of, tit, desc) {
      texto_of <- paste(tit, desc)
      skills_of <- extraer_habilidades_texto(texto_of)
      tokens_of <- tokenizar_keywords(texto_of)

      coinciden <- intersect(skills_cv, skills_of)
      faltan <- setdiff(skills_of, skills_cv)

      ratio_skills <- if (length(skills_of) > 0) {
        length(coinciden) / length(skills_of)
      } else {
        0
      }

      ratio_lex <- if (length(tokens_of) > 0) {
        length(intersect(tokens_cv, tokens_of)) / min(length(tokens_of), 25)
      } else {
        0
      }
      ratio_lex <- min(ratio_lex, 1)

      score_bruto <- if (length(skills_of) > 0) {
        0.72 * ratio_skills + 0.28 * ratio_lex
      } else {
        ratio_lex
      }

      pct <- round(pmin(pmax(score_bruto * 100, 5), 99), 1)

      just <- sprintf(
        "Coincides en %d de %d habilidades clave detectadas (%s).%s",
        length(coinciden),
        length(skills_of),
        if (length(coinciden) > 0) paste(coinciden, collapse = ", ") else "afinidades contextuales generales",
        if (length(faltan) > 0) paste0(" Brecha principal: ", paste(head(faltan, 3), collapse = ", "), ".") else " Cobertura completa de requisitos clave."
      )

      tibble::tibble(
        id_oferta = id_of,
        porcentaje_afinidad = pct,
        habilidades_coincidentes = paste(coinciden, collapse = ", "),
        habilidades_faltantes = paste(faltan, collapse = ", "),
        justificacion = just
      )
    }
  )

  df_sub |>
    dplyr::inner_join(evaluacion, by = "id_oferta") |>
    dplyr::arrange(dplyr::desc(porcentaje_afinidad), dplyr::desc(fecha_publicacion)) |>
    dplyr::slice_head(n = top_k)
}

# ------------------------------------------------------------------------------
# Detector de Banderas Rojas (Red Flags) y Salarios Ocultos
# ------------------------------------------------------------------------------

#' Evalua una oferta individual para detectar banderas rojas reales
#' Nota: Las modalidades Hibrido y Remoto se tratan como beneficios positivos,
#'       NUNCA como una bandera roja.
#' @param fila_oferta Lista o fila de tibble con los campos de la oferta
#' @return Lista con tiene_red_flags (logico), red_flags (character), nivel_riesgo y aspecto_modalidad
detectar_red_flags_oferta <- function(fila_oferta) {
  titulo <- as.character(fila_oferta$titulo %||% "")
  desc <- as.character(fila_oferta$descripcion_completa %||% "")
  sal <- as.character(fila_oferta$salario_mencionado %||% "No especificado")
  mod <- as.character(fila_oferta$modalidad %||% "Presencial")

  texto_full <- paste(titulo, desc)
  t_low <- stringr::str_to_lower(texto_full)
  flags <- character(0)

  # 1. Ausencia de transparencia salarial
  if (!tiene_salario_transparente(sal)) {
    if (stringr::str_detect(t_low, "pretensi[oó]n\\s+salarial\\s+excluyente|sin\\s+remuneraci[oó]n")) {
      flags <- c(flags, "Salario oculto y exigencia de pretensión salarial excluyente o sin remuneración")
    } else {
      flags <- c(flags, "Ausencia de transparencia salarial (no menciona rango en Bs. ni $us)")
    }
  }

  # 2. Requisitos desproporcionados para puestos Junior / Pasante / Auxiliar
  es_junior <- stringr::str_detect(t_low, "\\b(junior|jr\\.?|pasante|pasant[ií]a|auxiliar|trainee|asistente)\\b")
  anios_match <- stringr::str_match(t_low, "([0-9]{1,2})\\s*\\+?\\s*a[ñn]os?\\s+de\\s+experiencia")
  anios_req <- suppressWarnings(as.numeric(anios_match[, 2]))
  skills_req <- extraer_habilidades_texto(texto_full)

  if (es_junior && ((!is.na(anios_req) && anios_req >= 4) || length(skills_req) >= 6)) {
    motivo <- if (!is.na(anios_req) && anios_req >= 4) {
      sprintf("exige %d años de experiencia", anios_req)
    } else {
      sprintf("exige %d herramientas técnicas avanzadas simultáneas", length(skills_req))
    }
    flags <- c(flags, sprintf("Requisitos desproporcionados para nivel Junior/Inicial (%s)", motivo))
  }

  # 3. Horarios abusivos o presion extrema
  if (stringr::str_detect(
    t_low,
    "24/7|lunes\\s+a\\s+domingo|10\\s+horas\\s+diarias|bajo\\s+extrema\\s+presi[oó]n|sin\\s+pago\\s+de\\s+extras|disponibilidad\\s+total\\s+de\\s+horarios"
  )) {
    flags <- c(flags, "Señal de horario abusivo o condiciones de alta sobrecarga (24/7, sin extras o extrema presión)")
  }

  # 4. Funciones ambiguas o polivalencia excesiva
  if (stringr::str_detect(
    t_low,
    "funciones\\s+varias\\s+no\\s+especificadas|cualquier\\s+otra\\s+tarea\\s+asignada|todero"
  )) {
    flags <- c(flags, "Funciones ambiguas o abiertas ('cualquier otra tarea asignada' / no especificadas)")
  }

  # Modalidad Hibrido/Remoto explicitamente clasificada como beneficio positivo/neutral
  aspecto_mod <- if (mod %in% c("Híbrido", "Remoto")) {
    sprintf("Modalidad %s: característica positiva / flexibilidad laboral (no es bandera roja).", mod)
  } else {
    "Modalidad Presencial: característica estándar."
  }

  nivel <- dplyr::case_when(
    length(flags) >= 2 ~ "Alto",
    length(flags) == 1 ~ "Medio",
    TRUE ~ "Limpia (Sin alertas)"
  )

  list(
    tiene_red_flags = length(flags) > 0,
    n_flags = length(flags),
    red_flags = flags,
    nivel_riesgo = nivel,
    aspecto_modalidad = aspecto_mod
  )
}

#' Analiza todas las ofertas del dataset y adjunta diagnostico de banderas rojas
#' @param df_ofertas Dataset de ofertas
#' @return Tibble con columnas adicionales n_red_flags, nivel_riesgo, detalle_red_flags
analizar_red_flags_dataset <- function(df_ofertas) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) return(tibble::tibble())

  diag <- purrr::map_dfr(seq_len(nrow(df_ofertas)), function(i) {
    res <- detectar_red_flags_oferta(df_ofertas[i, ])
    tibble::tibble(
      n_red_flags = res$n_flags,
      nivel_riesgo = res$nivel_riesgo,
      detalle_red_flags = if (res$tiene_red_flags) paste(res$red_flags, collapse = " | ") else "Ninguna bandera roja detectada",
      nota_modalidad = res$aspecto_modalidad
    )
  })

  dplyr::bind_cols(df_ofertas, diag)
}

# ------------------------------------------------------------------------------
# Analisis de Brechas de Habilidades (Skill Gap)
# ------------------------------------------------------------------------------

#' Identifica habilidades mas demandadas en un area o rol y compara contra el CV
#' @param df_ofertas Dataset de ofertas
#' @param texto_cv Texto del CV del usuario (opcional)
#' @param area_rol Palabra clave del rol o area de interes (opcional)
#' @return Lista con habilidades_que_tienes, habilidades_por_aprender, tabla_demanda y alcance
analizar_brecha_habilidades <- function(df_ofertas, texto_cv = NULL, area_rol = NULL) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) {
    return(list(
      alcance = "Sin ofertas",
      n_ofertas_analizadas = 0L,
      habilidades_que_tienes = character(0),
      habilidades_por_aprender = tibble::tibble(),
      tabla_demanda = tibble::tibble()
    ))
  }

  df_area <- df_ofertas
  alcance <- "Mercado completo de Trabajopolis"

  if (!is.null(area_rol) && trimws(area_rol) != "") {
    kw <- tokenizar_keywords(area_rol)
    if (length(kw) > 0) {
      patron <- paste(kw, collapse = "|")
      filtrado <- df_ofertas |>
        dplyr::filter(
          stringr::str_detect(stringr::str_to_lower(paste(titulo, descripcion_completa)), patron)
        )
      if (nrow(filtrado) > 0) {
        df_area <- filtrado
        alcance <- sprintf("Área/rol '%s' (%d ofertas)", area_rol, nrow(df_area))
      } else {
        alcance <- sprintf("Sin coincidencias exactas para '%s'; usando mercado completo (%d ofertas)", area_rol, nrow(df_area))
      }
    }
  }

  demanda <- extraer_frecuencia_habilidades(df_area, top_n = 15)
  skills_cv <- if (!is.null(texto_cv) && trimws(texto_cv) != "") {
    extraer_habilidades_texto(texto_cv)
  } else {
    character(0)
  }

  en_cv <- intersect(demanda$habilidad, skills_cv)
  faltantes <- demanda |> dplyr::filter(!(habilidad %in% skills_cv))

  list(
    alcance = alcance,
    n_ofertas_analizadas = nrow(df_area),
    habilidades_que_tienes = en_cv,
    habilidades_por_aprender = faltantes,
    tabla_demanda = demanda
  )
}

# ------------------------------------------------------------------------------
# Generador de Borrador de Carta de Presentacion / Propuesta
# ------------------------------------------------------------------------------

#' Construye una carta de presentacion personalizada alineando CV y oferta
#' @param oferta Fila (tibble de 1 fila) o lista con datos de la vacante
#' @param texto_cv Texto del CV del usuario (opcional)
#' @return Cadena Markdown con la carta de presentacion lista para adaptar/enviar
generar_borrador_carta <- function(oferta, texto_cv = NULL) {
  if (is.null(oferta) || nrow(oferta) == 0) {
    return("Selecciona primero una oferta válida para generar la carta de presentación.")
  }

  fila <- oferta[1, ]
  titulo <- fila$titulo
  empresa <- fila$empresa
  ciudad <- fila$ciudad
  modalidad <- fila$modalidad
  skills_of <- extraer_habilidades_texto(paste(titulo, fila$descripcion_completa))
  skills_cv <- if (!is.null(texto_cv) && trimws(texto_cv) != "") extraer_habilidades_texto(texto_cv) else character(0)

  coincidentes <- intersect(skills_cv, skills_of)
  destacadas <- if (length(coincidentes) > 0) coincidentes else head(skills_of, 4)
  lista_skills <- if (length(destacadas) > 0) paste(destacadas, collapse = ", ") else "gestión analítica y trabajo por objetivos"

  saludo <- if (stringr::str_to_lower(empresa) == "confidencial") {
    "Estimado equipo de Selección y Talento Humano,"
  } else {
    sprintf("Estimado equipo de Selección de **%s**,", empresa)
  }

  nombre_postulante <- if (!is.null(texto_cv) && trimws(texto_cv) != "") {
    primera_linea <- trimws(unlist(stringr::str_split(texto_cv, "\\n"))[1])
    if (nchar(primera_linea) >= 4 && nchar(primera_linea) <= 60) primera_linea else "[Tu Nombre Completo]"
  } else {
    "[Tu Nombre Completo]"
  }

  paste(
    sprintf("### Carta de Presentación: %s (%s)", titulo, empresa),
    "",
    sprintf("**Asunto:** Postulación al cargo de %s — %s", titulo, nombre_postulante),
    "",
    saludo,
    "",
    sprintf(
      "Me dirijo a ustedes con gran interés para presentar mi postulación a la vacante de **%s** (%s, modalidad **%s**) publicada en Trabajopolis.",
      titulo, ciudad, modalidad
    ),
    "",
    sprintf(
      "De acuerdo con los requerimientos del cargo, cuento con experiencia práctica y sólido dominio en **%s**, herramientas que he aplicado para optimizar procesos, entregar resultados medibles y aportar valor desde el primer día.",
      lista_skills
    ),
    "",
    if (length(setdiff(skills_of, skills_cv)) > 0 && length(skills_cv) > 0) {
      sprintf(
        "Asimismo, mantengo una rápida curva de aprendizaje para complementar mi perfil en aspectos específicos del rol como **%s**.",
        paste(head(setdiff(skills_of, skills_cv), 2), collapse = " y ")
      )
    } else {
      "Mi perfil combina rigor técnico, orientación a resultados y comunicación efectiva con equipos multidisciplinarios."
    },
    "",
    "Agradezco su tiempo y consideración. Quedo a su entera disposición para ampliar mi experiencia en una entrevista.",
    "",
    "Atentamente,",
    sprintf("**%s**", nombre_postulante),
    sep = "\n"
  )
}

# ------------------------------------------------------------------------------
# Construccion del System Prompt RAG e Inicializacion Flexible con ellmer
# ------------------------------------------------------------------------------

#' Construye el system_prompt completo con las 4 reglas obligatorias y el contexto RAG
#' @param df_ofertas Dataset de ofertas activas
#' @param texto_cv Texto extraido del CV del usuario (opcional)
#' @param ciudad_filtro Filtro de ciudad seleccionado en la barra lateral
#' @return Cadena de texto lista para el parametro system_prompt de ellmer
construir_system_prompt <- function(df_ofertas, texto_cv = NULL, ciudad_filtro = "Todas") {
  df_ctx <- df_ofertas
  if (!is.null(ciudad_filtro) && ciudad_filtro != "" && ciudad_filtro != "Todas") {
    sub_c <- df_ctx |> dplyr::filter(ciudad == ciudad_filtro | ciudad == "Nacional")
    if (nrow(sub_c) > 0) df_ctx <- sub_c
  }

  df_diag <- analizar_red_flags_dataset(df_ctx)

  # Si hay CV, priorizar ofertas ordenadas por afinidad para no exceder ventana de contexto
  if (!is.null(texto_cv) && trimws(texto_cv) != "") {
    match_df <- calcular_matching_cv_ofertas(df_diag, texto_cv, ciudad_filtro = "Todas", top_k = nrow(df_diag))
    if (nrow(match_df) > 0) df_diag <- match_df
  }

  df_resumen <- head(df_diag, 500)
  max_chars_desc <- if (nrow(df_resumen) > 60) 150 else 320
  ofertas_texto <- purrr::map_chr(seq_len(nrow(df_resumen)), function(i) {
    r <- df_resumen[i, ]
    skills_str <- paste(extraer_habilidades_texto(paste(r$titulo, r$descripcion_completa)), collapse = ", ")
    afin_str <- if ("porcentaje_afinidad" %in% names(r)) sprintf(" | Afinidad pre-calculada: %.1f%%", r$porcentaje_afinidad) else ""
    sprintf(
      "[ID:%s] %s | Empresa: %s | Ciudad: %s | Modalidad: %s | Salario: %s%s | Skills: %s | RedFlags(%s): %s | Enlace: [Ver oferta](%s) | Resumen: %s",
      r$id_oferta, r$titulo, r$empresa, r$ciudad, r$modalidad, r$salario_mencionado,
      afin_str,
      ifelse(skills_str == "", "Generales", skills_str),
      r$nivel_riesgo, r$detalle_red_flags, r$url,
      stringr::str_trunc(r$descripcion_completa, max_chars_desc)
    )
  })

  cv_bloque <- if (!is.null(texto_cv) && trimws(texto_cv) != "") {
    skills_cv <- extraer_habilidades_texto(texto_cv)
    paste0(
      "CV DEL USUARIO CARGADO:\n",
      "Habilidades detectadas: ", ifelse(length(skills_cv) > 0, paste(skills_cv, collapse = ", "), "Sin coincidencia directa en diccionario"), "\n",
      "Texto extraido (resumen):\n", stringr::str_trunc(texto_cv, 3500)
    )
  } else {
    "CV DEL USUARIO: Aun no se ha subido un CV. Si el usuario pide matching personalizado o carta con su experiencia, invitalo amablemente a subir su PDF o cargar el CV Demo en la barra lateral."
  }

  paste(
    "Eres un Asesor Laboral IA Senior especializado en el mercado de empleos de Bolivia (portal Trabajopolis).",
    "Responde siempre en español claro, estructurado en Markdown, con rigor analitico y basandote EXCLUSIVAMENTE en las ofertas y datos del CV provistos en este contexto.",
    "Nunca inventes vacantes, empresas ni URLs. Cada vez que recomiendes una oferta, incluye exactamente su enlace real de Trabajopolis en formato Markdown [Ver oferta](url).",
    "",
    "### TUS 4 FUNCIONES OBLIGATORIAS:",
    "1. **Matching Semántico (CV vs. Ofertas):** Compara el CV del usuario con las ofertas del contexto y entrega el Top 3-5 de vacantes mas compatibles con su porcentaje estimado de afinidad, habilidades coincidentes y justificación concreta.",
    "2. **Detector de Banderas Rojas (Red Flags) y Salarios Ocultos:** Analiza las ofertas y advierte UNICAMENTE sobre señales de alerta reales: requisitos desproporcionados para puestos junior/pasantes, ausencia de transparencia salarial, horarios abusivos (ej. 24/7, extrema presion, sin extras) o funciones ambiguas. REGLA ESTRICTA: Trata las modalidades Híbrido y Remoto como beneficios o características positivas/neutrales, NUNCA como una bandera roja.",
    "3. **Análisis de Brechas de Habilidades (Skill Gap):** Si el usuario pregunta qué le falta aprender para un área o rol, resume las herramientas y habilidades más demandadas en las ofertas de esa área que no figuran en su CV, ordenadas por prioridad.",
    "4. **Generador de Cartas de Presentación / Propuestas:** Redacta un mensaje o carta de postulación profesional y personalizada para la oferta elegida, alineando logros y habilidades del CV con los requisitos exactos de la empresa.",
    "",
    sprintf("### FILTRO ACTIVO DE CIUDAD: %s", ciudad_filtro),
    "",
    "### CONTEXTO DEL CV:",
    cv_bloque,
    "",
    sprintf("### OFERTAS ACTIVAS DE TRABAJOPOLIS (%d en contexto):", nrow(df_resumen)),
    paste(ofertas_texto, collapse = "\n"),
    sep = "\n"
  )
}

#' Valida si una API key configurada es utilizable y no un placeholder
#' @param key Cadena con la API key
#' @return Logico
es_api_key_valida <- function(key) {
  if (is.null(key) || is.na(key)) return(FALSE)
  k <- trimws(as.character(key))
  k != "" && !stringr::str_detect(stringr::str_to_lower(k), "tu_api_key|placeholder|xxxx|changeme")
}

#' Inicializa el cliente de chat de ellmer de forma flexible (Gemini u OpenAI)
#' @param system_prompt Prompt del sistema con contexto RAG
#' @param proveedor Opcional: "gemini" o "openai" (por defecto lee LLM_PROVIDER)
#' @param api_key Opcional: API key ingresada en sesion
#' @return Lista con client (objeto Chat de ellmer o NULL), activo, proveedor, modelo y detalle
inicializar_chat_ellmer <- function(system_prompt, proveedor = NULL, api_key = NULL) {
  if (file.exists(".Renviron")) {
    tryCatch(readRenviron(".Renviron"), error = function(e) NULL)
  }

  prov_env <- stringr::str_to_lower(trimws(Sys.getenv("LLM_PROVIDER", unset = "gemini")))
  prov <- if (!is.null(proveedor) && trimws(proveedor) != "") stringr::str_to_lower(trimws(proveedor)) else prov_env

  gemini_key <- if (!is.null(api_key) && trimws(api_key) != "" && prov == "gemini") trimws(api_key) else Sys.getenv("GEMINI_API_KEY", unset = "")
  openai_key <- if (!is.null(api_key) && trimws(api_key) != "" && prov == "openai") trimws(api_key) else Sys.getenv("OPENAI_API_KEY", unset = "")

  # Si el proveedor por defecto no tiene clave valida pero el otro si, alternar automaticamente
  if (prov == "gemini" && !es_api_key_valida(gemini_key) && es_api_key_valida(openai_key)) {
    prov <- "openai"
  } else if (prov == "openai" && !es_api_key_valida(openai_key) && es_api_key_valida(gemini_key)) {
    prov <- "gemini"
  }

  if (prov == "gemini" && es_api_key_valida(gemini_key)) {
    modelo <- trimws(Sys.getenv("GEMINI_MODEL", unset = ""))
    if (modelo == "") modelo <- NULL

    res <- tryCatch({
      chat_fn <- if (exists("chat_gemini", envir = asNamespace("ellmer"), inherits = FALSE)) {
        get("chat_gemini", envir = asNamespace("ellmer"))
      } else {
        ellmer::chat_google_gemini
      }
      args_chat <- list(
        system_prompt = system_prompt,
        model = modelo,
        echo = "none"
      )
      if ("credentials" %in% names(formals(chat_fn))) {
        args_chat$credentials <- function() gemini_key
      } else {
        args_chat$api_key <- gemini_key
      }
      cli <- do.call(chat_fn, args_chat)
      list(
        client = cli,
        activo = TRUE,
        proveedor = "Gemini (ellmer)",
        modelo = ifelse(is.null(modelo), "default", modelo),
        detalle = "Conectado con Google Gemini API"
      )
    }, error = function(e) {
      list(
        client = NULL,
        activo = FALSE,
        proveedor = "Motor RAG Local",
        modelo = "Respaldo analítico",
        detalle = paste("No se pudo inicializar Gemini:", conditionMessage(e))
      )
    })
    return(res)
  }

  if (prov == "openai" && es_api_key_valida(openai_key)) {
    modelo <- trimws(Sys.getenv("OPENAI_MODEL", unset = "gpt-4o-mini"))
    if (modelo == "") modelo <- "gpt-4o-mini"

    res <- tryCatch({
      args_chat <- list(
        system_prompt = system_prompt,
        model = modelo,
        echo = "none"
      )
      if ("credentials" %in% names(formals(ellmer::chat_openai))) {
        args_chat$credentials <- function() openai_key
      } else {
        args_chat$api_key <- openai_key
      }
      cli <- do.call(ellmer::chat_openai, args_chat)
      list(
        client = cli,
        activo = TRUE,
        proveedor = "OpenAI (ellmer)",
        modelo = modelo,
        detalle = "Conectado con OpenAI API"
      )
    }, error = function(e) {
      list(
        client = NULL,
        activo = FALSE,
        proveedor = "Motor RAG Local",
        modelo = "Respaldo analítico",
        detalle = paste("No se pudo inicializar OpenAI:", conditionMessage(e))
      )
    })
    return(res)
  }

  list(
    client = NULL,
    activo = FALSE,
    proveedor = "Motor RAG Local",
    modelo = "Determinístico (sin API Key)",
    detalle = "Configura GEMINI_API_KEY u OPENAI_API_KEY en .Renviron (o en el panel) para habilitar respuestas generativas con ellmer."
  )
}

# ------------------------------------------------------------------------------
# Motor RAG Local Deterministico (Respaldo sin API Key / Offline)
# ------------------------------------------------------------------------------

#' Responde consultas laborales usando analisis directo sobre el dataset y CV
#' cuando no hay una API key de LLM configurada
#' @param mensaje_usuario Consulta del usuario
#' @param df_ofertas Dataset de ofertas
#' @param texto_cv Texto del CV del usuario
#' @param ciudad_filtro Ciudad seleccionada
#' @param id_oferta_sel ID opcional de oferta seleccionada para carta
#' @return Respuesta formateada en Markdown
generar_respuesta_rag_local <- function(
  mensaje_usuario,
  df_ofertas,
  texto_cv = NULL,
  ciudad_filtro = "Todas",
  id_oferta_sel = NULL
) {
  q <- stringr::str_to_lower(as.character(mensaje_usuario %||% ""))
  hay_cv <- !is.null(texto_cv) && trimws(texto_cv) != ""

  df_sub <- df_ofertas
  if (!is.null(ciudad_filtro) && ciudad_filtro != "" && ciudad_filtro != "Todas") {
    sub_c <- df_sub |> dplyr::filter(ciudad == ciudad_filtro | ciudad == "Nacional")
    if (nrow(sub_c) > 0) df_sub <- sub_c
  }

  # 1. Intencion: Carta de presentacion / propuesta
  if (stringr::str_detect(q, "carta|presentaci[oó]n|postulaci[oó]n|propuesta|redact")) {
    oferta_objetivo <- NULL
    if (!is.null(id_oferta_sel) && id_oferta_sel != "") {
      oferta_objetivo <- df_ofertas |> dplyr::filter(id_oferta == id_oferta_sel)
    }
    if (is.null(oferta_objetivo) || nrow(oferta_objetivo) == 0) {
      if (hay_cv) {
        oferta_objetivo <- calcular_matching_cv_ofertas(df_sub, texto_cv, ciudad_filtro = "Todas", top_k = 1)
      } else {
        oferta_objetivo <- head(df_sub, 1)
      }
    }
    return(generar_borrador_carta(oferta_objetivo, texto_cv))
  }

  # 2. Intencion: Banderas rojas / Red flags / Salarios ocultos
  if (stringr::str_detect(q, "red\\s*flag|bandera|alerta|riesgo|salarios?\\s+ocult|segur|limpi")) {
    df_diag <- analizar_red_flags_dataset(df_sub)
    limpias <- df_diag |> dplyr::filter(n_red_flags == 0)
    riesgosas <- df_diag |> dplyr::filter(n_red_flags > 0) |> dplyr::arrange(dplyr::desc(n_red_flags))

    if (hay_cv && nrow(limpias) > 0) {
      limpias <- calcular_matching_cv_ofertas(limpias, texto_cv, ciudad_filtro = "Todas", top_k = 5)
    } else {
      limpias <- head(limpias, 5)
    }

    txt_limpias <- if (nrow(limpias) > 0) {
      paste(purrr::map_chr(seq_len(nrow(limpias)), function(i) {
        r <- limpias[i, ]
        afin <- if ("porcentaje_afinidad" %in% names(r)) sprintf(" — **Afinidad CV: %.1f%%**", r$porcentaje_afinidad) else ""
        mod_nota <- ifelse(r$modalidad %in% c("Híbrido", "Remoto"), sprintf(" *(Beneficio: %s)*", r$modalidad), "")
        sprintf("- **%s** en *%s* (%s | %s%s | Salario: **%s**)%s — [Ver oferta](%s)",
                r$titulo, r$empresa, r$ciudad, r$modalidad, mod_nota, r$salario_mencionado, afin, r$url)
      }), collapse = "\n")
    } else {
      "- No se encontraron ofertas completamente libres de alertas bajo el filtro actual."
    }

    txt_riesgosas <- if (nrow(riesgosas) > 0) {
      top_r <- head(riesgosas, 4)
      paste(purrr::map_chr(seq_len(nrow(top_r)), function(i) {
        r <- top_r[i, ]
        sprintf("- **[Riesgo %s] %s** (*%s*, %s): %s",
                r$nivel_riesgo, r$titulo, r$empresa, r$ciudad, r$detalle_red_flags)
      }), collapse = "\n")
    } else {
      "- No se detectaron banderas rojas graves."
    }

    return(paste(
      "### Ofertas y transparencia salarial",
      sprintf("Resumen sobre **%d ofertas** (%s):", nrow(df_diag), ciudad_filtro),
      "",
      "#### Ofertas sin alertas (salario visible y requisitos equilibrados)",
      txt_limpias,
      "",
      "#### Ofertas con alertas detectadas",
      txt_riesgosas,
      sep = "\n"
    ))
  }

  # 3. Intencion: Brecha de habilidades (Skill Gap)
  if (stringr::str_detect(q, "habilidad|skill|brecha|aprender|falta|piden\\s+m[aá]s|demanda|herramienta")) {
    area_detectada <- stringr::str_extract(q, "(?:en|para|de)\\s+([a-záéíóúñ\\s]{3,35})$")
    if (!is.na(area_detectada)) {
      area_detectada <- stringr::str_remove(area_detectada, "^(?:en|para|de)\\s+")
      if (stringr::str_detect(area_detectada, "mi\\s+[aá]rea|mercado|hoy")) area_detectada <- NULL
    } else {
      area_detectada <- NULL
    }

    brecha <- analizar_brecha_habilidades(df_sub, texto_cv = texto_cv, area_rol = area_detectada)
    top_falta <- head(brecha$habilidades_por_aprender, 6)

    txt_tienes <- if (length(brecha$habilidades_que_tienes) > 0) {
      paste(sprintf("`%s`", brecha$habilidades_que_tienes), collapse = ", ")
    } else if (hay_cv) {
      "No se detectaron coincidencias exactas del diccionario principal en tu CV."
    } else {
      "Sube tu CV en PDF desde el panel lateral para comparar tus habilidades actuales."
    }

    txt_aprender <- if (nrow(top_falta) > 0) {
      paste(purrr::map_chr(seq_len(nrow(top_falta)), function(i) {
        r <- top_falta[i, ]
        sprintf("%d. **%s** — solicitada en el **%.1f%%** de las ofertas (%d vacantes)",
                i, r$habilidad, r$porcentaje, r$conteo)
      }), collapse = "\n")
    } else {
      "¡Excelente! Tu CV ya cubre las habilidades principales más demandadas en este segmento."
    }

    return(paste(
      "### Análisis de Brechas de Habilidades (Skill Gap)",
      sprintf("**Alcance:** %s", brecha$alcance),
      "",
      paste("**Habilidades que ya respaldas:**", txt_tienes),
      "",
      "#### Habilidades más demandadas para fortalecer tu perfil:",
      txt_aprender,
      sep = "\n"
    ))
  }

  # 4. Intencion por defecto / Matching semantico de CV vs Ofertas
  if (!hay_cv) {
    top_rec <- head(analizar_red_flags_dataset(df_sub), 5)
    lista_top <- paste(purrr::map_chr(seq_len(nrow(top_rec)), function(i) {
      r <- top_rec[i, ]
      sprintf("- **%s** (*%s* — %s | %s | Salario: %s) — [Ver oferta](%s)",
              r$titulo, r$empresa, r$ciudad, r$modalidad, r$salario_mencionado, r$url)
    }), collapse = "\n")

    return(paste(
      "### Vacantes recientes",
      "Sube tu CV en PDF desde el panel lateral para calcular tu compatibilidad con cada vacante.",
      "",
      lista_top,
      sep = "\n"
    ))
  }

  matches <- calcular_matching_cv_ofertas(df_sub, texto_cv, ciudad_filtro = "Todas", top_k = 5)
  matches <- analizar_red_flags_dataset(matches)

  lista_match <- paste(purrr::map_chr(seq_len(nrow(matches)), function(i) {
    r <- matches[i, ]
    alerta_txt <- if (r$n_red_flags > 0) {
      sprintf("  - **Alertas:** %s", r$detalle_red_flags)
    } else {
      sprintf("  - **Estado:** Sin alertas (%s)", r$modalidad)
    }
    paste(
      sprintf("%d. **%s** — *%s* (`%.1f%% afinidad`)", i, r$titulo, r$empresa, r$porcentaje_afinidad),
      sprintf("   - **Ubicación/Modalidad:** %s | **%s** | **Salario:** %s", r$ciudad, r$modalidad, r$salario_mencionado),
      sprintf("   - **Justificación:** %s", r$justificacion),
      alerta_txt,
      sprintf("   - [Abrir en Trabajopolis](%s)", r$url),
      sep = "\n"
    )
  }), collapse = "\n\n")

  paste(
    sprintf("### Top %d Ofertas Compatibles con tu CV (Filtro: %s)", nrow(matches), ciudad_filtro),
    "",
    lista_match,
    sep = "\n"
  )
}

