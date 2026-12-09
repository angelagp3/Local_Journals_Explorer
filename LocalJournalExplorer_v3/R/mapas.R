
# Published geographical maps: Figures 4, 7 and 10

library(sf)
library(leaflet)

# Each locality dimension is linked to its original map data
mapas_originales <- list(
  Territory = list(A = figure4A, B = figure4B, numero = '4'),
  Producers = list(A = figure7A, B = figure7B, numero = '7'),
  Recipients = list(A = figure10A, B = figure10B, numero = '10')
)

# Prepares spatial data and select the published indicator for each panel
preparar_mapa <- function(x, panel) {
  stopifnot(inherits(x, 'sf'))
  if (identical(attr(x, 'lje_prepared_panel'), panel)) return(x)
  
  variable <- if (panel == 'A') 'article_percent' else 'percent_articles'
  
  if (!variable %in% names(x)) stop(paste('No encuentro', variable))
  
  if (!isTRUE(sf::st_crs(x) == sf::st_crs(4326))) x <- sf::st_transform(x, 4326)
  x$map_value <- suppressWarnings(as.numeric(x[[variable]]))
  
  if (!'admin' %in% names(x)) stop('No encuentro la columna admin')
  
  x$country_name <- as.character(x$admin)
  x <- x[!sf::st_is_empty(x), ]
  
  x
}
