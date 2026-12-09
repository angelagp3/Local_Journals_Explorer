
# Published regional results for Figures 3B–11

archivo_datos <- "data/paper_2_results.RData"

if (!file.exists(archivo_datos)) {
  stop(
    "No se encuentra: ", archivo_datos,
    "\nEjecuta la aplicación desde dashboard_paper con shiny::runApp('dashboard/app')."
  )
}

# Figure objects must already be loaded by app.R in the shared environment.
if (!exists("figure3A", inherits = TRUE)) {
  stop(
    "figure3A no esta disponible en datos.R: revisa la carga inicial de app.R"
  )
}

# Each locality dimension is linked to its published regional figures.
figuras_regionales <- list(
  Territory = list(
    mainstream = figure3B, language_oa = figure5,
    mainstream_num = "3B", language_num = "5"
  ),
  Producers = list(
    mainstream = figure6B, language_oa = figure8,
    mainstream_num = "6B", language_num = "8"
  ),
  Recipients = list(
    mainstream = figure9B, language_oa = figure11,
    mainstream_num = "9B", language_num = "11"
  )
)

# Preserves the original regional categories and publication colors.
regiones_todas <- c(
  "Africa", "South America", "Asia",
  "Central America & the Caribbean",
  "North America", "Europe", "Oceania"
)

colores_regiones <- c(
  "South America" = "#FEE08B",
  "Central America & the Caribbean" = "#FDAE61",
  "North America" = "#F46D43",
  "Europe" = "#D53E4F",
  "Africa" = "#3288BD",
  "Asia" = "#66C2A5",
  "Oceania" = "#E6F598"
)

quitar_geometria <- function(x) {
  if (inherits(x, "sf")) {
    sf::st_drop_geometry(x)
  } else {
    as.data.frame(x)
  }
}

# Standardizes regional data and assigns reproducible point positions
preparar_resultado <- function(x, semilla = 123) {
  x <- quitar_geometria(x)
  
  necesarias <- c("name_long", "region_custom", "percent")
  
  if (!all(necesarias %in% names(x))) {
    stop(
      "Faltan columnas en una figura: ",
      paste(setdiff(necesarias, names(x)), collapse = ", ")
    )
  }
  
  x$region_custom <- gsub(
    "\\s+",
    " ",
    trimws(as.character(x$region_custom))
  )
  
  x <- x[
    !is.na(x$region_custom) &
      !is.na(x$percent) &
      x$region_custom %in% regiones_todas,
    ,
    drop = FALSE
  ]
  
  x$percent <- as.numeric(x$percent)
  
  set.seed(semilla)
  x$jitter_fijo <- stats::runif(nrow(x), -0.15, 0.15)
  
  x
}

# Keeps the published region order for each figure group
orden_figura <- list(
  Territory = list(
    mainstream = c(
      "Africa", "South America", "Asia",
      "Central America & the Caribbean",
      "North America", "Europe", "Oceania"
    ),
    language_oa = c(
      "Asia", "Africa", "North America", "Oceania",
      "Europe", "Central America & the Caribbean",
      "South America"
    )
  ),
  Producers = list(
    mainstream = c(
      "Africa", "South America", "Asia", "Europe",
      "North America",
      "Central America & the Caribbean", "Oceania"
    ),
    language_oa = c(
      "North America", "Asia", "Africa", "Europe",
      "Oceania",
      "Central America & the Caribbean", "South America"
    )
  ),
  Recipients = list(
    mainstream = c(
      "Africa", "Asia", "Central America & the Caribbean",
      "South America", "North America", "Europe", "Oceania"
    ),
    language_oa = c(
      "Asia", "Africa", "Europe", "North America",
      "Oceania", "Central America & the Caribbean",
      "South America"
    )
  )
)

# Prepares the data once before the dashboard applies interactive filters
for (c in names(figuras_regionales)) {
  figuras_regionales[[c]]$mainstream <- preparar_resultado(
    figuras_regionales[[c]]$mainstream, 123
  )
  
  figuras_regionales[[c]]$language_oa <- preparar_resultado(
    figuras_regionales[[c]]$language_oa, 456
  )
}
