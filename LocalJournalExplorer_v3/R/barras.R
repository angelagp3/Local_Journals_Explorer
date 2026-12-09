
# Figures 3A, 6A and 9A

# Each locality dimension linked to its published figure data.
figuras_campos <- list(
  Territory = list(datos = figure3A, numero = "3A"),
  Producers = list(datos = figure6A, numero = "6A"),
  Recipients = list(datos = figure9A, numero = "9A")
)

# Preserve the original field order, journal groups and publication colors.
campos_orden <- c(
  "Social Sciences",
  "Physical Sciences",
  "Life Sciences",
  "Health Sciences"
)

grupos_orden <- c("Overall", "Non-English", "Open Access")
estados_orden <- c("Non-mainstream", "Mainstream")

colores_indexacion <- c(
  "Non-mainstream" = "#66C2A5",
  "Mainstream" = "#D53E4F"
)


# Validate and standardize the published data before plotting
preparar_campos <- function(x) {
  
  if (inherits(x, "sf")) x <- sf::st_drop_geometry(x)
  x <- as.data.frame(x)
  
  required <- c("group", "OA_main_domains", "mains_label", "perc", "n")
  faltan <- setdiff(required, names(x))
  
  if (length(faltan)) {
    stop("Faltan columnas: ", paste(faltan, collapse = ", "))
  }
  
  x$group <- as.character(x$group)
  x$OA_main_domains <- as.character(x$OA_main_domains)
  x$mains_label <- as.character(x$mains_label)
  x$perc <- as.numeric(x$perc)
  x$n <- as.numeric(x$n)
  
  x <- x[
    !is.na(x$perc) &
      x$group %in% grupos_orden &
      x$OA_main_domains %in% campos_orden &
      x$mains_label %in% estados_orden,
    ,
    drop = FALSE
  ]
  
  x
}


# Prepare the data for all three locality dimensions
for (criterio in names(figuras_campos)) {
  figuras_campos[[criterio]]$datos <- preparar_campos(
    figuras_campos[[criterio]]$datos
  )
}


# Interactive grouped bar charts with optional field and group filters
dibujar_campos <- function(
    df,
    grupos_visibles = grupos_orden,
    campos_visibles = campos_orden,
    archivo = "Figure_fields") {
  
  df <- df[
    df$group %in% grupos_visibles &
      df$OA_main_domains %in% campos_visibles,
    ,
    drop = FALSE
  ]
  
  if (!nrow(df)) return(plotly::plot_ly())
  
  grupos <- grupos_orden[grupos_orden %in% grupos_visibles]
  campos <- campos_orden[campos_orden %in% campos_visibles]
  graficos <- vector("list", length(grupos))
  
  for (k in seq_along(grupos)) {
    
    g <- grupos[k]
    sub <- df[df$group == g, , drop = FALSE]
    p <- plotly::plot_ly()
    
    for (estado in estados_orden) {
      
      d <- sub[sub$mains_label == estado, , drop = FALSE]
      
      # Fill missing field combinations with zeros for display only.
      base <- data.frame(
        OA_main_domains = campos,
        stringsAsFactors = FALSE
      )
      
      d <- merge(
        base,
        d[, c("OA_main_domains", "perc", "n"), drop = FALSE],
        by = "OA_main_domains",
        all.x = TRUE,
        sort = FALSE
      )
      
      d <- d[match(campos, d$OA_main_domains), , drop = FALSE]
      
      d$perc[is.na(d$perc)] <- 0
      d$n[is.na(d$n)] <- 0
      
      etiqueta <- paste0(
        "<b>", d$OA_main_domains, "</b>",
        "<br>Group: ", g,
        "<br>Indexing: ", estado,
        "<br>Local journals: ",
        format(d$n, trim = TRUE, scientific = FALSE),
        "<br>Share: ", sprintf("%.2f", d$perc), "%"
      )
      
      p <- plotly::add_bars(
        p,
        x = d$perc,
        y = d$OA_main_domains,
        orientation = "h",
        name = estado,
        legendgroup = estado,
        marker = list(
          color = unname(colores_indexacion[estado])
        ),
        text = etiqueta,
        hovertemplate = paste0(etiqueta, "<extra></extra>"),
        textposition = "none",
        showlegend = k == 1,
        inherit = FALSE
      )
    }
    
    p <- plotly::layout(
      p,
      barmode = "group",
      xaxis = list(
        title = "% of local journals",
        range = c(0, 100),
        tickvals = c(0, 25, 50, 75, 100),
        zeroline = FALSE
      ),
      yaxis = list(
        title = if (k == 1) "Field" else "",
        categoryorder = "array",
        categoryarray = rev(campos)
      ),
      annotations = list(
        list(
          text = paste0("<b>", g, "</b>"),
          x = 0.5,
          y = 1.11,
          xref = "paper",
          yref = "paper",
          showarrow = FALSE,
          font = list(size = 14)
        )
      ),
      margin = list(
        l = 140,
        r = 10,
        t = 55,
        b = 75
      ),
      plot_bgcolor = "white",
      paper_bgcolor = "white"
    )
    
    graficos[[k]] <- p
  }
  
  # The selected groups combined into a single interactive figure
  p <- plotly::subplot(
    graficos,
    nrows = 1,
    shareY = TRUE,
    margin = 0.075,
    titleX = TRUE,
    titleY = FALSE
  )
  
  p <- plotly::layout(
    p,
    showlegend = TRUE,
    legend = list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = -0.28
    ),
    hovermode = "closest",
    hoverlabel = list(
      bgcolor = "white",
      bordercolor = "#D9E2E8",
      font = list(
        family = "Arial",
        color = "#243746",
        size = 12
      )
    ),
    font = list(
      family = "Arial",
      color = "#243746",
      size = 12
    ),
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    margin = list(
      l = 110,
      r = 20,
      t = 85,
      b = 110
    )
  )
  
  # Plotly toolbar and PNG export.
  plotly::config(
    p,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      "lasso2d",
      "select2d",
      "autoScale2d",
      "toggleSpikelines"
    ),
    toImageButtonOptions = list(
      format = "png",
      filename = archivo,
      scale = 3
    )
  )
}
