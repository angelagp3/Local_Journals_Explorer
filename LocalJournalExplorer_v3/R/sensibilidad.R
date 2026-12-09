
# Threshold sensitivity charts for Figures 6C–11C

# Each locality dimension is linked to its published sensitivity results
figuras_sensibilidad <- list(
  Producers = list(
    regional = list(datos = figure6C, numero = '6C'),
    country  = list(datos = figure7C, numero = '7C'),
    language = list(datos = figure8C, numero = '8C'),
    condicion = 'Threshold references - All references'
  ),
  Recipients = list(
    regional = list(datos = figure9C, numero = '9C'),
    country  = list(datos = figure10C, numero = '10C'),
    language = list(datos = figure11C, numero = '11C'),
    condicion = 'Threshold citations - All citations'
  )
)

colores_sensibilidad <- c(
  'South America' = '#FEE08B',
  'Central America & the Caribbean' = '#FDAE61',
  'North America' = '#F46D43',
  'Europe' = '#D53E4F',
  'Africa' = '#3288BD',
  'Asia' = '#66C2A5',
  'Oceania' = '#E6F598'
)

normalizar_region_sens <- function(x) {
  gsub('\\s+', ' ', trimws(as.character(x)))
}

# Validates sensitivity data and retains the published country extremes
preparar_sensibilidad <- function(df, tipo) {
  if (inherits(df, 'sf')) df <- sf::st_drop_geometry(df)
  df <- as.data.frame(df)
  
  requeridas <- switch(
    tipo,
    regional = c('region_custom', 'pp_change'),
    country  = c('admin', 'pp_change'),
    language = c('region_custom', 'metric', 'pp_change')
  )
  
  faltantes <- setdiff(requeridas, names(df))
  
  if (length(faltantes)) {
    stop(
      'Faltan columnas en sensibilidad: ',
      paste(faltantes, collapse = ', ')
    )
  }
  
  df$pp_change <- suppressWarnings(as.numeric(df$pp_change))
  df <- df[is.finite(df$pp_change), , drop = FALSE]
  
  if (tipo != 'country') {
    df$region_custom <- normalizar_region_sens(df$region_custom)
    df <- df[!is.na(df$region_custom), , drop = FALSE]
  }
  
  if (tipo == 'country') {
    df$admin <- gsub('\\s+', ' ', trimws(as.character(df$admin)))
    df <- df[!is.na(df$admin) & nzchar(df$admin), , drop = FALSE]
    
    # Selects the 10 largest decreases and 10 largest increases
    df <- df[order(df$pp_change), , drop = FALSE]
    df <- rbind(utils::head(df, 10), utils::tail(df, 10))
    df <- df[!duplicated(df$admin), , drop = FALSE]
    df <- df[order(df$pp_change), , drop = FALSE]
  }
  
  df
}

# Plots regional percentage-point changes for Figures 6C and 9C
grafico_sens_region <- function(
    df, regiones_visibles, condicion, titulo = NULL) {
  
  df <- preparar_sensibilidad(df, 'regional')
  
  df <- df[
    df$region_custom %in% normalizar_region_sens(regiones_visibles),
    ,
    drop = FALSE
  ]
  
  if (nrow(df) == 0) {
    return(
      plotly::plot_ly() |>
        plotly::layout(title = 'No data for selected regions')
    )
  }
  
  df <- df[
    order(match(df$region_custom, names(colores_sensibilidad))),
    ,
    drop = FALSE
  ]
  
  df$region_custom <- factor(
    df$region_custom,
    levels = names(colores_sensibilidad)
  )
  
  # Displays signed values inside bars with readable text contrast
  df$etiqueta <- paste0(sprintf('%+.2f', df$pp_change), ' pp')
  
  df$hover <- paste0(
    '<b>', as.character(df$region_custom), '</b>',
    '<br>Change: ', sprintf('%+.2f', df$pp_change),
    ' percentage points',
    '<br>', condicion
  )
  
  colores <- unname(
    colores_sensibilidad[as.character(df$region_custom)]
  )
  
  colores_texto <- ifelse(
    colores %in% c('#D53E4F', '#3288BD', '#F46D43'),
    '#FFFFFF', '#243746'
  )
  
  p <- plotly::plot_ly(
    data = df,
    x = ~region_custom,
    y = ~pp_change,
    type = 'bar',
    marker = list(color = colores),
    text = ~etiqueta,
    textposition = 'inside',
    insidetextanchor = 'middle',
    textfont = list(color = colores_texto, size = 12),
    customdata = ~hover,
    hovertemplate = '%{customdata}<extra></extra>',
    showlegend = FALSE
  )
  
  p |> plotly::layout(
    title = list(text = titulo, font = list(size = 15)),
    xaxis = list(
      title = 'Region',
      type = 'category',
      tickangle = -25,
      categoryorder = 'array',
      categoryarray = names(colores_sensibilidad)
    ),
    yaxis = list(
      title = 'Percentage-point change',
      zeroline = TRUE,
      zerolinecolor = '#263747',
      zerolinewidth = 2
    ),
    plot_bgcolor = 'white',
    paper_bgcolor = 'white',
    margin = list(
      l = 75, r = 20, b = 115,
      t = if (is.null(titulo)) 30 else 55
    ),
    font = list(family = 'Arial', color = '#243746', size = 12),
    hovermode = 'closest'
  )
}

# Plots the country-level sensitivity extremes in Figures 7C and 10C
grafico_sens_paises <- function(df, condicion) {
  df <- preparar_sensibilidad(df, 'country')
  
  if (nrow(df) == 0) {
    return(
      plotly::plot_ly() |>
        plotly::layout(title = 'No country data')
    )
  }
  
  df$admin <- factor(df$admin, levels = df$admin)
  df$direccion <- ifelse(
    df$pp_change >= 0, 'positive', 'negative'
  )
  
  df$hover <- paste0(
    '<b>', df$admin, '</b>',
    '<br>Change: ', sprintf('%+.2f', df$pp_change),
    ' percentage points<br><span>', condicion, '</span>'
  )
  
  p <- plotly::plot_ly(
    df,
    x = ~admin,
    y = ~pp_change,
    type = 'bar',
    marker = list(
      color = ifelse(
        df$pp_change >= 0, '#3288BD', '#E6F598'
      )
    ),
    text = ~hover,
    hovertemplate = '%{text}<extra></extra>',
    showlegend = FALSE
  )
  
  p |> plotly::layout(
    xaxis = list(
      title = 'Country',
      type = 'category',
      tickangle = -55,
      categoryorder = 'array',
      categoryarray = as.character(df$admin),
      tickfont = list(size = 10)
    ),
    yaxis = list(
      title = 'Percentage-point change',
      zeroline = TRUE,
      zerolinecolor = '#263747',
      zerolinewidth = 2
    ),
    plot_bgcolor = 'white',
    paper_bgcolor = 'white',
    margin = list(l = 75, r = 20, b = 180, t = 30),
    font = list(family = 'Arial', color = '#243746', size = 12),
    hovermode = 'closest'
  )
}

# Plots language and open-access sensitivity for Figures 8C and 11C
grafico_sens_idioma <- function(
    df, metrica, regiones_visibles, condicion) {
  
  df <- preparar_sensibilidad(df, 'language')
  
  df <- df[
    df$metric == metrica &
      df$region_custom %in% normalizar_region_sens(regiones_visibles),
    ,
    drop = FALSE
  ]
  
  if (nrow(df) == 0) {
    return(
      plotly::plot_ly() |>
        plotly::layout(title = 'No data for selected regions')
    )
  }
  
  df <- df[
    order(match(df$region_custom, names(colores_sensibilidad))),
    ,
    drop = FALSE
  ]
  
  regiones_presentes <- intersect(
    names(colores_sensibilidad),
    unique(df$region_custom)
  )
  
  df$region_custom <- factor(
    df$region_custom,
    levels = regiones_presentes
  )
  
  # Keeps signed labels visible inside the bars and in hover tooltips
  df$etiqueta <- paste0(sprintf('%+.2f', df$pp_change), ' pp')
  
  df$hover <- paste0(
    '<b>', as.character(df$region_custom), '</b>',
    '<br>Metric: ', metrica,
    '<br>Change: ', sprintf('%+.2f', df$pp_change),
    ' percentage points',
    '<br>', condicion
  )
  
  limite <- max(abs(df$pp_change), na.rm = TRUE)
  limite <- max(limite * 1.35, 0.5)
  
  p <- plotly::plot_ly(
    data = df,
    x = ~region_custom,
    y = ~pp_change,
    type = 'bar',
    marker = list(
      color = unname(
        colores_sensibilidad[as.character(df$region_custom)]
      )
    ),
    text = ~etiqueta,
    textposition = 'inside',
    insidetextanchor = 'middle',
    textfont = list(
      color = ifelse(
        unname(
          colores_sensibilidad[as.character(df$region_custom)]
        ) %in% c('#D53E4F', '#3288BD', '#F46D43'),
        '#FFFFFF',
        '#243746'
      ),
      size = 12
    ),
    customdata = ~hover,
    hovertemplate = '%{customdata}<extra></extra>',
    showlegend = FALSE
  )
  
  p |> plotly::layout(
    xaxis = list(
      title = 'Region',
      type = 'category',
      tickangle = -25,
      categoryorder = 'array',
      categoryarray = regiones_presentes
    ),
    yaxis = list(
      title = 'Percentage-point change',
      range = c(-limite, limite),
      zeroline = TRUE,
      zerolinecolor = '#263747',
      zerolinewidth = 2
    ),
    plot_bgcolor = 'white',
    paper_bgcolor = 'white',
    margin = list(l = 75, r = 25, b = 105, t = 40),
    font = list(family = 'Arial', color = '#243746', size = 12),
    hovermode = 'closest'
  )
}

# Plotly toolbar options and high-resolution PNG export
config_sens <- function(p, nombre) {
  plotly::config(
    p,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c(
      'lasso2d', 'select2d', 'toggleSpikelines'
    ),
    toImageButtonOptions = list(
      format = 'png',
      filename = nombre,
      scale = 3
    )
  )
}
