# ==============================================================================
# Exportador Estatico para GitHub Pages (docs/data/ofertas.json)
# Archivo: R/export_static.R
# ==============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
  library(dplyr)
  library(purrr)
})

source("R/scraper.R", encoding = "UTF-8")
source("R/analytics.R", encoding = "UTF-8")
source("R/rag_utils.R", encoding = "UTF-8")

forzar <- Sys.getenv("FORCE_SCRAPE", unset = "0") == "1"
ruta_rds <- "data/ofertas_trabajopolis.rds"

if (forzar || !file.exists(ruta_rds)) {
  df <- scrapear_trabajopolis(
    max_paginas = 20,
    max_ofertas = 500,
    ruta_rds = ruta_rds
  )
} else {
  df <- cargar_ofertas(ruta_rds)
}

df_diag <- analizar_red_flags_dataset(df)

ofertas_export <- purrr::map(seq_len(nrow(df_diag)), function(i) {
  r <- df_diag[i, ]
  skills_vec <- extraer_habilidades_texto(paste(r$titulo, r$descripcion_completa))
  list(
    id_oferta = as.character(r$id_oferta),
    titulo = as.character(r$titulo),
    empresa = as.character(r$empresa),
    ciudad = as.character(r$ciudad),
    modalidad = as.character(r$modalidad),
    fecha_publicacion = as.character(r$fecha_publicacion),
    salario_mencionado = as.character(r$salario_mencionado),
    descripcion_completa = as.character(r$descripcion_completa),
    url = as.character(r$url),
    skills = as.list(skills_vec),
    nivel_riesgo = as.character(r$nivel_riesgo),
    detalle_red_flags = as.character(r$detalle_red_flags)
  )
})

dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)

payload <- list(
  actualizado = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
  fuente = attr(df, "fuente") %||% "trabajopolis_vivo",
  total = nrow(df_diag),
  ofertas = ofertas_export
)

jsonlite::write_json(
  payload,
  path = "docs/data/ofertas.json",
  auto_unbox = TRUE,
  pretty = FALSE
)

cat(sprintf("[OK] Exportadas %d ofertas a docs/data/ofertas.json\n", nrow(df_diag)))

