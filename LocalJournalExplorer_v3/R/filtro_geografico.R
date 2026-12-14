
# Shared geographical filters for the published figures

# Normalizes country names across regional data and map sources
normalizar_nombre_geo <- function(x) {
  x <- trimws(tolower(as.character(x)))
  x <- iconv(x, from='', to='ASCII//TRANSLIT', sub='')
  x <- gsub('[^a-z0-9]+',' ',x)
  trimws(x)
}

geo_aliases <- c(
  'united states of america'='united states', 'usa'='united states',
  'russian federation'='russia', 'republic of korea'='south korea',
  'korea republic of'='south korea', 'czechia'='czech republic',
  'viet nam'='vietnam', 'turkiye'='turkey',
  'iran islamic republic of'='iran', 'united republic of tanzania'='tanzania',
  'cote d ivoire'='ivory coast', 'democratic republic of the congo'='democratic republic of congo',
  'republic of the congo'='congo', 'bolivia plurinational state of'='bolivia',
  'venezuela bolivarian republic of'='venezuela', 'moldova republic of'='moldova',
  'syrian arab republic'='syria', 'lao people s democratic republic'='laos'
)

clave_geo <- function(x) {
  key <- normalizar_nombre_geo(x)
  matched <- key %in% names(geo_aliases)
  key[matched] <- unname(geo_aliases[key[matched]])
  key
}

emparejar_nombres <- function(solicitados, disponibles) {
  disponibles[clave_geo(disponibles) %in% clave_geo(solicitados)]
}

# Country and region selectors are built from the original figure data
regiones_base <- unique(
  figuras_regionales$Territory$mainstream[,c('name_long','region_custom')]
)
regiones_base$region_custom <- trimws(gsub('\\s+',' ',regiones_base$region_custom))
regiones_base$clave <- clave_geo(regiones_base$name_long)
regiones_base <- regiones_base[!duplicated(regiones_base$clave),]

paises_globales <- sort(unique(c(
  as.character(regiones_base$name_long),
  as.character(preparar_mapa(mapas_originales$Territory$A,'A')$country_name)
)))
paises_globales <- paises_globales[!is.na(paises_globales) & nzchar(paises_globales)]

regiones_de_paises <- function(paises) {
  x <- regiones_base$region_custom[regiones_base$clave %in% clave_geo(paises)]
  unique(x[x %in% regiones_todas])
}

paises_de_regiones <- function(regiones) {
  regiones <- trimws(as.character(regiones))
  regiones_base$name_long[regiones_base$region_custom %in% regiones]
}

# Preserves regional boxplots and medians while highlighting selected countries
dibujar_boxplot_seleccion <- function(datos, orden, regiones_visibles, paises, todos,
                                      titulo_x, nombre_archivo) {
  datos <- datos[datos$region_custom %in% regiones_visibles,,drop=FALSE]
  if (!nrow(datos)) return(plotly::plot_ly() |> plotly::layout(title='No data for selected geography'))
  orden <- orden[orden %in% unique(datos$region_custom)]
  if (!length(orden)) return(plotly::plot_ly())
  
  p <- plotly::plot_ly()
  
  for (region in orden) {
    d <- datos[datos$region_custom == region,,drop=FALSE]
    posicion <- match(region,orden)-1
    color <- colores_regiones[[region]]
    
    p <- plotly::add_trace(p,x=d$percent,y=rep(posicion,nrow(d)),type='box',orientation='h',
                           name=region,boxpoints=FALSE,quartilemethod='linear',fillcolor=color,
                           line=list(color=color,width=1.4),hoverinfo='skip',showlegend=FALSE,inherit=FALSE)
    
    d_puntos <- if (todos) d else d[clave_geo(d$name_long) %in% clave_geo(paises),,drop=FALSE]
    
    if (nrow(d_puntos)) {
      etiqueta <- paste0('<b>',d_puntos$name_long,'</b><br>Region: ',region,
                         '<br>Percentage: ',sprintf('%.2f',d_puntos$percent),'%')
      
      p <- plotly::add_trace(p,x=d_puntos$percent,y=posicion+d_puntos$jitter_fijo,
                             type='scatter',mode='markers',text=etiqueta,hovertemplate='%{text}<extra></extra>',
                             marker=list(color=if(todos)'rgba(90,100,110,0.55)' else '#173C50',
                                         size=if(todos)5 else 11,line=list(color='white',width=1.3)),
                             showlegend=FALSE,inherit=FALSE)
    }
    
    mediana <- stats::median(d$percent,na.rm=TRUE)
    
    p <- plotly::add_trace(p,x=c(mediana,mediana),y=c(posicion-.20,posicion+.20),
                           type='scatter',mode='lines',line=list(color='#253747',width=3),
                           text=rep(paste0('<b>',region,'</b><br>Published regional median: ',
                                           sprintf('%.2f',mediana),'%'),2),
                           hovertemplate='%{text}<extra></extra>',showlegend=FALSE,inherit=FALSE)
  }
  
  p <- plotly::layout(p,hovermode='closest',xaxis=list(title=titulo_x,range=c(0,100),
                                                       tickvals=c(0,25,50,75,100),zeroline=FALSE),
                      yaxis=list(title=list(text='Region',standoff=12),automargin=TRUE,
                                 tickmode='array',tickvals=seq_along(orden)-1,
                                 ticktext=ifelse(orden == 'Central America & the Caribbean',
                                                 'Central America<br>& the Caribbean',orden),
                                 range=c(-.55,length(orden)-.45),zeroline=FALSE),
                      margin=list(l=175,r=25,t=25,b=80),plot_bgcolor='white',paper_bgcolor='white',
                      font=list(family='Arial',size=12,color='#243746'))
  
  plotly::config(p,displaylogo=FALSE,modeBarButtonsToRemove=c('lasso2d','select2d','autoScale2d','toggleSpikelines'),
                 toImageButtonOptions=list(format='png',filename=nombre_archivo,scale=3))
}

# Filters the published sensitivity ranking without redefining its top-20 set
grafico_sens_paises_filtrado <- function(datos,condicion,paises,todos) {
  if (todos) return(grafico_sens_paises(datos,condicion))
  
  df <- preparar_sensibilidad(datos,'country')
  df <- df[clave_geo(df$admin) %in% clave_geo(paises),,drop=FALSE]
  
  if (!nrow(df)) return(plotly::plot_ly() |>
                          plotly::layout(title='None of the selected countries is in the original top-20 sensitivity figure'))
  
  grafico_sens_paises(df,condicion)
}

# Dims unselected countries and retain the original map palette
dibujar_mapa_filtrado <- function(df,panel,paises=character(0),todos=TRUE,minimum=0,regions=character(0)) {
  pal <- leaflet::colorNumeric(
    palette=grDevices::colorRampPalette(c('#E6F598','#3288BD'))(256),
    domain=c(0,100),na.color='#CCCCCC')

  minimum <- max(0,min(100,as.numeric(minimum)))
  df <- df[is.na(df$map_value) & minimum==0 | !is.na(df$map_value) & df$map_value >= minimum,,drop=FALSE]
  marcados <- if(todos) rep(TRUE,nrow(df)) else clave_geo(df$country_name) %in% clave_geo(paises)
  marcados[is.na(marcados)] <- FALSE
  relleno <- ifelse(marcados,pal(df$map_value),'#DCE2E5')
  etiquetas <- sprintf('<strong>%s</strong><br>%s',
    htmltools::htmlEscape(df$country_name),
    ifelse(is.na(df$map_value),'No data',sprintf('%.2f%%',df$map_value)))

  mapa <- leaflet::leaflet(options=leaflet::leafletOptions(minZoom=1)) |>
    leaflet::addTiles() |>
    leaflet::setView(lng=0,lat=18,zoom=1)

  if(nrow(df)) mapa <- mapa |>
    leaflet::addPolygons(data=df,layerId=~country_name,
      color=ifelse(marcados,'#173C50','#B7C0C7'),
      weight=ifelse(marcados,1.3,.4),
      fillColor=relleno,fillOpacity=ifelse(marcados,.9,.3),
      label=lapply(etiquetas,htmltools::HTML),
      highlightOptions=leaflet::highlightOptions(weight=2,color='#173C50',bringToFront=TRUE))

  if(!todos && length(regions)==1) {
    bounds_by_region <- list(
      'Africa'=c(-21,-37,55,39),
      'South America'=c(-83,-57,-32,15),
      'Asia'=c(25,-12,180,83),
      'Central America & the Caribbean'=c(-119,5,-58,34),
      'North America'=c(-169,13,-50,84),
      'Europe'=c(-13,33,45,73),
      'Oceania'=c(108,-51,180,5))
    bounds <- bounds_by_region[[regions]]
    if(!is.null(bounds))
      return(leaflet::fitBounds(mapa,bounds[1],bounds[2],bounds[3],bounds[4],
        options=list(padding=c(25,25),maxZoom=7)))
  }
  if(!todos && length(paises)) {
    spatial <- sf::st_transform(mapas_originales$Territory$A,4326)
    selected <- spatial[clave_geo(spatial$admin) %in% clave_geo(paises),,drop=FALSE]
    if(nrow(selected)) {
      bbox <- sf::st_bbox(selected)
      bounds <- as.numeric(bbox[c('xmin','ymin','xmax','ymax')])
      if(all(is.finite(bounds)) && bounds[3]-bounds[1]<170 && bounds[4]-bounds[2]<120)
        mapa <- leaflet::fitBounds(mapa,bounds[1],bounds[2],bounds[3],bounds[4],
          options=list(padding=c(25,25),maxZoom=7))
    }
  }
  mapa
}
