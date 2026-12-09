
# Regional boxplots for Figures 3B, 5, 6B, 8, 9B and 11

dibujar_boxplot <- function(datos, orden, regiones_visibles,
                            titulo_x, nombre_archivo) {
  datos <- datos[datos$region_custom %in% regiones_visibles, , drop = FALSE]
  if (nrow(datos) == 0L) return(plotly::plot_ly())
  
  p <- plotly::plot_ly()
  
  for (region in orden) {
    d <- datos[datos$region_custom == region, , drop = FALSE]
    if (nrow(d) == 0L) next
    
    posicion <- match(region, orden) - 1
    color <- colores_regiones[[region]]
    
    # Draw regional boxplots using the original distribution
    p <- plotly::add_trace(
      p, x = d$percent, y = rep(posicion, nrow(d)),
      type = "box", orientation = "h", name = region,
      boxpoints = FALSE, quartilemethod = "linear",
      fillcolor = color,
      line = list(color = color, width = 1.4),
      hoverinfo = "skip", showlegend = FALSE, inherit = FALSE
    )
    
    # Country observations and interactive labels
    etiqueta <- paste0(
      "<b>", d$name_long, "</b>",
      "<br>Region: ", gsub("\n", " ", d$region_custom),
      "<br>Percentage: ", sprintf("%.2f", d$percent), "%"
    )
    
    p <- plotly::add_trace(
      p, x = d$percent, y = posicion + d$jitter_fijo,
      type = "scatter", mode = "markers",
      text = etiqueta, hovertemplate = "%{text}<extra></extra>",
      marker = list(color = "rgba(90,100,110,0.55)", size = 5,
                    line = list(color = "white", width = 0.4)),
      showlegend = FALSE, inherit = FALSE
    )
    
    # Highlights the median of each regional distribution
    mediana <- stats::median(d$percent, na.rm = TRUE)
    
    p <- plotly::add_trace(
      p, x = c(mediana, mediana),
      y = c(posicion - 0.20, posicion + 0.20),
      type = "scatter", mode = "lines",
      line = list(color = "#253747", width = 3),
      text = rep(paste0("<b>", gsub("\n", " ", region), "</b>",
                        "<br>Median: ", sprintf("%.2f", mediana), "%"), 2),
      hovertemplate = "%{text}<extra></extra>",
      showlegend = FALSE, inherit = FALSE
    )
  }
  
  p <- plotly::layout(
    p,
    hovermode = "closest",
    hoverlabel = list(
      bgcolor = "white", bordercolor = "#D9E2E8",
      font = list(family = "Arial", size = 12,
                  color = "#243746"), align = "left"
    ),
    xaxis = list(
      title = titulo_x, range = c(0, 100),
      tickvals = c(0, 25, 50, 75, 100), zeroline = FALSE
    ),
    yaxis = list(
      title = "Region", tickmode = "array",
      tickvals = seq_along(orden) - 1,
      ticktext = gsub("\n", " ", orden),
      range = c(-0.55, length(orden) - 0.45),
      zeroline = FALSE
    ),
    margin = list(l = 205, r = 25, t = 25, b = 80),
    plot_bgcolor = "white", paper_bgcolor = "white",
    font = list(family = "Arial", size = 12, color = "#243746")
  )
  
  # Plotly toolbar and figure export
  plotly::config(
    p, displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d", "select2d", "autoScale2d", "toggleSpikelines"
    ),
    toImageButtonOptions = list(
      format = "png", filename = nombre_archivo, scale = 3
    )
  )
}
