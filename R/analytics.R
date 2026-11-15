# ==============================================================================
# Modulo 3: Analitica del Mercado Laboral y Visualizaciones Interactivas
# Archivo: R/analytics.R
# Descripcion: Procesa el dataset de Trabajopolis para calcular KPIs, extraer
#              frecuencia de habilidades por mineria de texto, construir 4
#              graficos interactivos en plotly y generar la tabla DT.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(purrr)
  library(plotly)
  library(DT)
  library(tibble)
  library(htmltools)
})

# ------------------------------------------------------------------------------
# Diccionario Compartido de Habilidades y Funciones Auxiliares
# ------------------------------------------------------------------------------

#' Retorna el diccionario de habilidades clave y sus patrones regex
#' @return Lista nombrada donde cada nombre es la habilidad canonica
obtener_diccionario_habilidades <- function() {
  list(
    "Excel" = "(?i)\\bexcel\\b",
    "SQL" = "(?i)\\bsql\\b|\\bpostgres|\\bmysql\\b|\\bsql\\s*server\\b",
    "Inglés" = "(?i)\\bingl[eé]s\\b|\\benglish\\b",
    "Python" = "(?i)\\bpython\\b",
    "R" = "(?<![.\\w])R(?![.\\w])|\\blenguaje\\s+r\\b",
    "Power BI" = "(?i)\\bpower\\s*bi\\b",
    "SAP" = "(?i)\\bsap\\b",
    "Ventas" = "(?i)\\bventas?\\b|\\bcomercial(es)?\\b|\\bsell-out\\b",
    "Contabilidad" = "(?i)\\bcontabilidad\\b|\\bcontable\\b|\\bcpa\\b|\\btributari[oa]\\b",
    "Finanzas" = "(?i)\\bfinanzas?\\b|\\bfinancier[oa]s?\\b|\\bflujos?\\s+de\\s+caja\\b",
    "Marketing Digital" = "(?i)\\bmarketing\\s+digital\\b|\\bmeta\\s+ads\\b|\\bgoogle\\s+ads\\b|\\bgoogle\\s+analytics\\b",
    "Liderazgo" = "(?i)\\bliderazgo\\b|\\bliderar\\b",
    "Comunicación" = "(?i)\\bcomunicaci[oó]n\\b",
    "Atención al Cliente" = "(?i)\\batenci[oó]n\\s+al\\s+cliente\\b",
    "Logística" = "(?i)\\blog[ií]stica\\b|\\bcadena\\s+de\\s+suministro\\b|\\bimportacion(es)?\\b",
    "AWS" = "(?i)\\baws\\b|\\bamazon\\s+web\\s+services\\b",
    "React" = "(?i)\\breact\\b",
    "Java" = "(?i)\\bjava\\b(?!script)",
    "Scrum" = "(?i)\\bscrum\\b|\\b[aá]gil\\b",
    "Estadística" = "(?i)\\bestad[ií]stica\\b|\\bmodel(os|amiento)\\s+predictiv",
    "Gestión de Proyectos" = "(?i)\\bgesti[oó]n\\s+de\\s+proyectos\\b|\\bms\\s+project\\b",
    "AutoCAD" = "(?i)\\bautocad\\b|\\bcivil\\s*3d\\b"
  )
}

#' Detecta que habilidades del diccionario aparecen en un texto dado
#' @param texto Cadena de texto (CV u oferta laboral)
#' @return Vector de caracteres con las habilidades detectadas
detectar_habilidades_en_texto <- function(texto) {
  if (is.null(texto) || length(texto) == 0) return(character(0))
  txt <- paste(texto[!is.na(texto)], collapse = " ")
  if (trimws(txt) == "") return(character(0))

  dic <- obtener_diccionario_habilidades()
  presentes <- purrr::keep(names(dic), function(hab) {
    stringr::str_detect(txt, dic[[hab]])
  })
  as.character(presentes)
}

#' Evalua si las ofertas transparentan salario
#' @param salario_vec Vector de salarios extraidos o booleanos
#' @return Vector logico
tiene_salario_transparente <- function(salario_vec) {
  if (is.null(salario_vec) || length(salario_vec) == 0) return(logical(0))
  if (is.logical(salario_vec)) return(!is.na(salario_vec) & salario_vec)

  s <- stringr::str_trim(as.character(salario_vec))
  s_low <- stringr::str_to_lower(s)

  !is.na(s) &
    s != "" &
    !(s_low %in% c("no especificado", "false", "no", "na", "0", "a convenir")) &
    (stringr::str_detect(s, "[0-9]") | s_low %in% c("true", "si", "sí"))
}

# ------------------------------------------------------------------------------
# KPIs y Mineria de Texto
# ------------------------------------------------------------------------------

#' Calcula los 4 KPIs principales del dashboard
#' @param df_ofertas Dataset de ofertas
#' @return Lista nombrada con total_ofertas, ciudad_mayor_demanda, ciudad_top_n,
#'         pct_hibrido_remoto y pct_salario_transparente
calcular_kpis <- function(df_ofertas) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) {
    return(list(
      total_ofertas = 0L,
      ciudad_mayor_demanda = "Sin datos",
      ciudad_top_n = 0L,
      pct_hibrido_remoto = 0,
      pct_salario_transparente = 0
    ))
  }

  n_total <- nrow(df_ofertas)

  top_ciudad <- df_ofertas |>
    dplyr::count(ciudad, sort = TRUE) |>
    dplyr::slice_head(n = 1)

  n_hib_rem <- sum(df_ofertas$modalidad %in% c("Híbrido", "Remoto"), na.rm = TRUE)
  n_sal <- sum(tiene_salario_transparente(df_ofertas$salario_mencionado), na.rm = TRUE)

  list(
    total_ofertas = as.integer(n_total),
    ciudad_mayor_demanda = top_ciudad$ciudad[1],
    ciudad_top_n = as.integer(top_ciudad$n[1]),
    pct_hibrido_remoto = round(100 * n_hib_rem / n_total, 1),
    pct_salario_transparente = round(100 * n_sal / n_total, 1)
  )
}

#' Extrae frecuencia de las habilidades mas demandadas en el dataset
#' @param df_ofertas Dataset de ofertas
#' @param top_n Numero maximo de habilidades a devolver
#' @return Tibble con columnas habilidad, conteo y porcentaje
extraer_frecuencia_habilidades <- function(df_ofertas, top_n = 10) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) {
    return(tibble::tibble(habilidad = character(0), conteo = integer(0), porcentaje = numeric(0)))
  }

  textos <- paste(df_ofertas$titulo, df_ofertas$descripcion_completa, sep = " ")
  dic <- obtener_diccionario_habilidades()
  n_total <- nrow(df_ofertas)

  res <- purrr::map_dfr(names(dic), function(hab) {
    cnt <- sum(stringr::str_detect(textos, dic[[hab]]), na.rm = TRUE)
    tibble::tibble(
      habilidad = hab,
      conteo = as.integer(cnt),
      porcentaje = round(100 * cnt / n_total, 1)
    )
  })

  res |>
    dplyr::filter(conteo > 0) |>
    dplyr::arrange(dplyr::desc(conteo), habilidad) |>
    dplyr::slice_head(n = top_n)
}

# ------------------------------------------------------------------------------
# Graficos Interactivos (Plotly)
# ------------------------------------------------------------------------------

#' Crea un grafico plotly vacio con mensaje informativo
#' @param mensaje Texto a mostrar
#' @return Objeto plotly
grafico_vacio_plotly <- function(mensaje = "No hay ofertas disponibles con los filtros actuales.") {
  plotly::plot_ly(
    x = 0,
    y = 0,
    type = "scatter",
    mode = "markers",
    marker = list(opacity = 0),
    hoverinfo = "none"
  ) |>
    plotly::layout(
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(
        list(
          text = mensaje,
          xref = "paper",
          yref = "paper",
          x = 0.5,
          y = 0.5,
          showarrow = FALSE,
          font = list(size = 14, color = "#64748b")
        )
      ),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}

#' Grafico 1: Distribucion de ofertas por Ciudad/Departamento (barras horizontales)
#' @param df_ofertas Dataset de ofertas
#' @return Objeto plotly
grafico_ofertas_ciudad <- function(df_ofertas) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) return(grafico_vacio_plotly())

  datos <- df_ofertas |>
    dplyr::count(ciudad, name = "ofertas") |>
    dplyr::arrange(ofertas, ciudad) |>
    dplyr::mutate(
      pct = round(100 * ofertas / sum(ofertas), 1),
      ciudad = factor(ciudad, levels = ciudad),
      etiqueta = sprintf("%d (%.1f%%)", ofertas, pct)
    )

  plotly::plot_ly(
    data = datos,
    x = ~ofertas,
    y = ~ciudad,
    type = "bar",
    orientation = "h",
    text = ~etiqueta,
    textposition = "outside",
    hovertemplate = "<b>%{y}</b><br>Vacantes: %{x} (%{customdata}%)<extra></extra>",
    customdata = ~pct,
    marker = list(
      color = "#0f172a"
    )
  ) |>
    plotly::layout(
      font = list(family = "Inter, system-ui, -apple-system, sans-serif", color = "#334155", size = 12),
      xaxis = list(title = "", zeroline = FALSE, gridcolor = "#f1f5f9", range = c(0, max(datos$ofertas) * 1.24)),
      yaxis = list(title = "", automargin = TRUE),
      margin = list(l = 8, r = 36, t = 8, b = 24),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}

#' Grafico 2: Top 10 Habilidades / Palabras Clave mas demandadas
#' @param df_ofertas Dataset de ofertas
#' @param top_n Numero de habilidades a graficar
#' @return Objeto plotly
grafico_top_habilidades <- function(df_ofertas, top_n = 10) {
  datos <- extraer_frecuencia_habilidades(df_ofertas, top_n = top_n)
  if (nrow(datos) == 0) return(grafico_vacio_plotly("Sin habilidades detectadas."))

  datos <- datos |>
    dplyr::arrange(conteo, dplyr::desc(habilidad)) |>
    dplyr::mutate(
      habilidad = factor(habilidad, levels = habilidad),
      etiqueta = sprintf("%d (%.1f%%)", conteo, porcentaje)
    )

  plotly::plot_ly(
    data = datos,
    x = ~conteo,
    y = ~habilidad,
    type = "bar",
    orientation = "h",
    text = ~etiqueta,
    textposition = "outside",
    hovertemplate = "<b>%{y}</b><br>%{x} ofertas (%{customdata}%)<extra></extra>",
    customdata = ~porcentaje,
    marker = list(
      color = "#0d9488"
    )
  ) |>
    plotly::layout(
      font = list(family = "Inter, system-ui, -apple-system, sans-serif", color = "#334155", size = 12),
      xaxis = list(title = "", zeroline = FALSE, gridcolor = "#f1f5f9", range = c(0, max(datos$conteo) * 1.28)),
      yaxis = list(title = "", automargin = TRUE),
      margin = list(l = 8, r = 40, t = 8, b = 24),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}

#' Grafico 3: Distribucion por Modalidad de Trabajo (Grafico de dona)
#' @param df_ofertas Dataset de ofertas
#' @return Objeto plotly
grafico_modalidad <- function(df_ofertas) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) return(grafico_vacio_plotly())

  paleta <- c(
    "Presencial" = "#334155",
    "Híbrido" = "#0d9488",
    "Remoto" = "#6366f1"
  )

  datos <- df_ofertas |>
    dplyr::count(modalidad, name = "ofertas") |>
    dplyr::mutate(color = dplyr::coalesce(paleta[modalidad], "#94a3b8"))

  plotly::plot_ly(
    data = datos,
    labels = ~modalidad,
    values = ~ofertas,
    type = "pie",
    hole = 0.62,
    textinfo = "label+percent",
    hovertemplate = "<b>%{label}</b><br>%{value} vacantes (%{percent})<extra></extra>",
    marker = list(
      colors = datos$color,
      line = list(color = "#ffffff", width = 2)
    )
  ) |>
    plotly::layout(
      font = list(family = "Inter, system-ui, -apple-system, sans-serif", color = "#334155", size = 12),
      showlegend = TRUE,
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.06),
      margin = list(l = 12, r = 12, t = 8, b = 28),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}

#' Grafico 4: Top Empresas con mas vacantes publicadas
#' @param df_ofertas Dataset de ofertas
#' @param top_n Numero maximo de empresas a mostrar
#' @return Objeto plotly
grafico_top_empresas <- function(df_ofertas, top_n = 10) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) return(grafico_vacio_plotly())

  datos <- df_ofertas |>
    dplyr::count(empresa, name = "vacantes") |>
    dplyr::arrange(dplyr::desc(vacantes), empresa) |>
    dplyr::slice_head(n = top_n) |>
    dplyr::arrange(vacantes, dplyr::desc(empresa)) |>
    dplyr::mutate(empresa = factor(empresa, levels = empresa))

  plotly::plot_ly(
    data = datos,
    x = ~vacantes,
    y = ~empresa,
    type = "bar",
    orientation = "h",
    text = ~vacantes,
    textposition = "outside",
    hovertemplate = "<b>%{y}</b><br>%{x} vacantes<extra></extra>",
    marker = list(
      color = "#6366f1"
    )
  ) |>
    plotly::layout(
      font = list(family = "Inter, system-ui, -apple-system, sans-serif", color = "#334155", size = 12),
      xaxis = list(
        title = "",
        zeroline = FALSE,
        gridcolor = "#f1f5f9",
        dtick = 1,
        range = c(0, max(datos$vacantes) * 1.24)
      ),
      yaxis = list(title = "", automargin = TRUE),
      margin = list(l = 8, r = 30, t = 8, b = 24),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}

# ------------------------------------------------------------------------------
# Tabla Exploradora Interactiva (DT)
# ------------------------------------------------------------------------------

#' Genera tabla interactiva DT con filtros por columna y enlaces clicables
#' @param df_ofertas Dataset de ofertas
#' @return Objeto datatable
tabla_exploradora_ofertas <- function(df_ofertas) {
  if (is.null(df_ofertas) || nrow(df_ofertas) == 0) {
    vacia <- tibble::tibble(Mensaje = "No existen ofertas para los filtros seleccionados.")
    return(DT::datatable(vacia, rownames = FALSE, options = list(dom = "t")))
  }

  es_sal <- tiene_salario_transparente(df_ofertas$salario_mencionado)

  tabla_fmt <- df_ofertas |>
    dplyr::mutate(
      Puesto = htmltools::htmlEscape(titulo),
      Empresa = htmltools::htmlEscape(empresa),
      Ciudad = factor(ciudad),
      Modalidad = factor(modalidad),
      `Fecha Pub.` = format(as.Date(fecha_publicacion), "%Y-%m-%d"),
      Salario = ifelse(
        es_sal,
        sprintf("<span class='badge bg-success-subtle text-success-emphasis'>%s</span>", htmltools::htmlEscape(salario_mencionado)),
        "<span class='badge bg-secondary-subtle text-secondary-emphasis'>No especificado</span>"
      ),
      Enlace = sprintf(
        "<a href='%s' target='_blank' rel='noopener noreferrer' class='btn btn-sm btn-outline-primary'>Ver en Trabajopolis</a>",
        htmltools::htmlEscape(url)
      )
    ) |>
    dplyr::select(Puesto, Empresa, Ciudad, Modalidad, `Fecha Pub.`, Salario, Enlace)

  DT::datatable(
    tabla_fmt,
    escape = FALSE,
    rownames = FALSE,
    filter = "top",
    class = "display compact stripe hover",
    options = list(
      pageLength = 10,
      lengthMenu = c(5, 10, 20, 30),
      autoWidth = TRUE,
      scrollX = TRUE,
      language = list(
        search = "Buscar:",
        lengthMenu = "Mostrar _MENU_ ofertas",
        info = "Mostrando _START_ a _END_ de _TOTAL_ ofertas",
        infoEmpty = "Sin ofertas para mostrar",
        zeroRecords = "No se encontraron coincidencias",
        paginate = list(previous = "Anterior", `next` = "Siguiente")
      )
    )
  )
}
