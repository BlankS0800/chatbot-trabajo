# ==============================================================================
# Aplicacion Web: Trabajopolis (HTML + CSS + JS Frontend / R Backend)
# Archivo: app.R
# Descripcion: Sirve la interfaz minimalista en www/index.html mediante
#              shiny::htmlTemplate() y conecta toda la logica analitica,
#              scraping, lectura de CV y asistente RAG en R.
# ==============================================================================

if (file.exists(".Renviron")) {
  readRenviron(".Renviron")
}

suppressPackageStartupMessages({
  library(shiny)
  library(plotly)
  library(dplyr)
  library(stringr)
  library(purrr)
  library(lubridate)
  library(pdftools)
  library(ellmer)
  library(base64enc)
  library(htmltools)
})

source("R/scraper.R", encoding = "UTF-8")
source("R/analytics.R", encoding = "UTF-8")
source("R/rag_utils.R", encoding = "UTF-8")

ofertas_iniciales <- cargar_ofertas("data/ofertas_trabajopolis.rds")

# ------------------------------------------------------------------------------
# Interfaz de Usuario (HTML + CSS + JS en www/)
# ------------------------------------------------------------------------------

ui <- shiny::htmlTemplate(
  "www/index.html",
  plot_ciudad = plotly::plotlyOutput("plot_ciudad", height = "270px"),
  plot_habilidades = plotly::plotlyOutput("plot_habilidades", height = "270px"),
  plot_modalidad = plotly::plotlyOutput("plot_modalidad", height = "270px"),
  plot_empresas = plotly::plotlyOutput("plot_empresas", height = "270px")
)

# ------------------------------------------------------------------------------
# Logica del Servidor (R)
# ------------------------------------------------------------------------------

server <- function(input, output, session) {
  ofertas_rv <- reactiveVal(ofertas_iniciales)
  cv_texto_rv <- reactiveVal("")
  cv_skills_rv <- reactiveVal(character(0))

  llm_estado_rv <- reactiveVal(
    inicializar_chat_ellmer(
      construir_system_prompt(ofertas_iniciales, texto_cv = "", ciudad_filtro = "Todas")
    )
  )

  actualizar_contexto_llm <- function(forzar_reconexion = FALSE, proveedor = NULL, api_key = NULL) {
    df <- ofertas_rv()
    cv_txt <- cv_texto_rv()
    ciudad <- input$chat_ciudad %||% "Todas"
    nuevo_prompt <- construir_system_prompt(df, texto_cv = cv_txt, ciudad_filtro = ciudad)

    estado_actual <- llm_estado_rv()
    if (!forzar_reconexion && isTRUE(estado_actual$activo) && !is.null(estado_actual$client)) {
      tryCatch({
        estado_actual$client$set_system_prompt(nuevo_prompt)
      }, error = function(e) {
        llm_estado_rv(inicializar_chat_ellmer(nuevo_prompt, proveedor = proveedor, api_key = api_key))
      })
    } else {
      llm_estado_rv(inicializar_chat_ellmer(nuevo_prompt, proveedor = proveedor, api_key = api_key))
    }
  }

  # Dataset filtrado reactivo
  ofertas_filtradas <- reactive({
    df <- ofertas_rv()
    req(nrow(df) > 0)

    ciudad_sel <- input$filtro_ciudad
    if (!is.null(ciudad_sel) && ciudad_sel != "" && ciudad_sel != "Todas") {
      df <- df |> dplyr::filter(ciudad == ciudad_sel)
    }

    mod_sel <- unlist(input$filtro_modalidad)
    if (!is.null(mod_sel)) {
      if ("__NINGUNA__" %in% mod_sel || length(mod_sel) == 0) {
        df <- df[0, ]
      } else {
        df <- df |> dplyr::filter(modalidad %in% mod_sel)
      }
    }

    sal_sel <- input$filtro_salario
    if (!is.null(sal_sel) && sal_sel != "todas") {
      es_sal <- tiene_salario_transparente(df$salario_mencionado)
      if (sal_sel == "con_salario") {
        df <- df[es_sal, ]
      } else if (sal_sel == "sin_salario") {
        df <- df[!es_sal, ]
      }
    }

    df
  })

  # Sincronizar KPIs, selectores y tabla hacia JS
  observe({
    df_all <- ofertas_rv()
    df_filt <- ofertas_filtradas()
    kpis <- calcular_kpis(df_filt)

    ciudades <- c("Todas", sort(unique(df_all$ciudad)))
    opciones_carta <- purrr::map(seq_len(nrow(df_all)), function(i) {
      list(
        id = as.character(df_all$id_oferta[i]),
        label = sprintf("%s — %s (%s)", df_all$titulo[i], df_all$empresa[i], df_all$ciudad[i])
      )
    })

    es_sal <- tiene_salario_transparente(df_filt$salario_mencionado)
    filas_ofertas <- if (nrow(df_filt) > 0) {
      purrr::map(seq_len(nrow(df_filt)), function(i) {
        list(
          id = as.character(df_filt$id_oferta[i]),
          titulo = as.character(df_filt$titulo[i]),
          empresa = as.character(df_filt$empresa[i]),
          ciudad = as.character(df_filt$ciudad[i]),
          modalidad = as.character(df_filt$modalidad[i]),
          fecha = format(as.Date(df_filt$fecha_publicacion[i]), "%Y-%m-%d"),
          salario = as.character(df_filt$salario_mencionado[i]),
          salario_visible = isTRUE(es_sal[i]),
          descripcion = as.character(df_filt$descripcion_completa[i]),
          url = as.character(df_filt$url[i])
        )
      })
    } else {
      list()
    }

    session$sendCustomMessage("actualizar_ui_datos", list(
      kpis = list(
        total_ofertas = kpis$total_ofertas,
        ciudad_mayor_demanda = kpis$ciudad_mayor_demanda,
        pct_hibrido_remoto = kpis$pct_hibrido_remoto,
        pct_salario_transparente = kpis$pct_salario_transparente
      ),
      ciudades = as.list(ciudades),
      opciones_carta = opciones_carta,
      ofertas = filas_ofertas
    ))
  })

  # 4 Graficos interactivos plotly
  output$plot_ciudad <- plotly::renderPlotly({
    grafico_ofertas_ciudad(ofertas_filtradas())
  })

  output$plot_habilidades <- plotly::renderPlotly({
    grafico_top_habilidades(ofertas_filtradas(), top_n = 10)
  })

  output$plot_modalidad <- plotly::renderPlotly({
    grafico_modalidad(ofertas_filtradas())
  })

  output$plot_empresas <- plotly::renderPlotly({
    grafico_top_empresas(ofertas_filtradas(), top_n = 10)
  })

  # Scraper bajo demanda
  observeEvent(input$btn_actualizar_scraper, {
    nuevo_df <- tryCatch({
      scrapear_trabajopolis(
        max_paginas = 20,
        max_ofertas = 500,
        ruta_rds = "data/ofertas_trabajopolis.rds"
      )
    }, error = function(e) NULL)

    if (!is.null(nuevo_df) && nrow(nuevo_df) > 0) {
      ofertas_rv(nuevo_df)
      actualizar_contexto_llm(forzar_reconexion = FALSE)
    }

    session$sendCustomMessage("estado_scraper", list(ok = !is.null(nuevo_df)))
  })

  # Carga de CV en PDF desde cliente (Base64 -> pdftools::pdf_text)
  observeEvent(input$cv_pdf_base64, {
    payload <- input$cv_pdf_base64
    req(payload$data)

    tmp_pdf <- tempfile(fileext = ".pdf")
    on.exit(unlink(tmp_pdf), add = TRUE)

    texto <- tryCatch({
      raw_bytes <- base64enc::base64decode(as.character(payload$data))
      writeBin(raw_bytes, tmp_pdf)
      extraer_texto_cv(tmp_pdf)
    }, error = function(e) "")

    if (trimws(texto) == "") {
      session$sendCustomMessage("actualizar_cv_ui", list(
        ok = FALSE,
        mensaje = "No se pudo extraer texto del PDF."
      ))
      return()
    }

    skills <- extraer_habilidades_texto(texto)
    cv_texto_rv(texto)
    cv_skills_rv(skills)
    actualizar_contexto_llm(forzar_reconexion = FALSE)

    session$sendCustomMessage("actualizar_cv_ui", list(
      ok = TRUE,
      nombre = as.character(payload$name %||% "CV.pdf"),
      skills = as.list(skills)
    ))
  })

  # CV de ejemplo
  observeEvent(input$btn_demo_cv, {
    texto_demo <- obtener_cv_demo()
    skills <- extraer_habilidades_texto(texto_demo)
    cv_texto_rv(texto_demo)
    cv_skills_rv(skills)
    actualizar_contexto_llm(forzar_reconexion = FALSE)

    session$sendCustomMessage("actualizar_cv_ui", list(
      ok = TRUE,
      nombre = "CV_Ejemplo.pdf",
      skills = as.list(skills)
    ))
  })

  observeEvent(input$chat_ciudad, {
    actualizar_contexto_llm(forzar_reconexion = FALSE)
  }, ignoreInit = TRUE)

  # Consultas del Chatbot RAG
  observeEvent(input$chat_consulta, {
    req(input$chat_consulta$texto)
    texto_usuario <- trimws(as.character(input$chat_consulta$texto))
    if (texto_usuario == "") return()

    es_carta <- isTRUE(input$chat_consulta$es_carta)
    ciudad <- as.character(input$chat_consulta$ciudad %||% "Todas")
    id_sel <- as.character(input$chat_consulta$id_oferta %||% "")

    df <- ofertas_rv()
    cv_txt <- cv_texto_rv()
    est <- llm_estado_rv()

    if (!isTRUE(est$activo) || is.null(est$client)) {
      actualizar_contexto_llm(forzar_reconexion = TRUE)
      est <- llm_estado_rv()
    }

    respuesta_md <- NULL

    if (isTRUE(est$activo) && !is.null(est$client)) {
      prompt_envio <- texto_usuario
      if (es_carta && id_sel != "") {
        of_sel <- df |> dplyr::filter(id_oferta == id_sel)
        if (nrow(of_sel) > 0) {
          prompt_envio <- sprintf(
            "%s\n\n[Vacante seleccionada ID:%s — %s en %s (%s).]",
            texto_usuario, of_sel$id_oferta[1], of_sel$titulo[1], of_sel$empresa[1], of_sel$ciudad[1]
          )
        }
      }

      respuesta_md <- tryCatch({
        est$client$chat(prompt_envio, echo = "none")
      }, error = function(e) NULL)
    }

    if (is.null(respuesta_md) || trimws(as.character(respuesta_md)) == "") {
      respuesta_md <- generar_respuesta_rag_local(
        mensaje_usuario = texto_usuario,
        df_ofertas = df,
        texto_cv = cv_txt,
        ciudad_filtro = ciudad,
        id_oferta_sel = id_sel
      )
    }

    session$sendCustomMessage("respuesta_chat", list(
      markdown = as.character(respuesta_md)
    ))
  })
}

shiny::shinyApp(ui = ui, server = server)
