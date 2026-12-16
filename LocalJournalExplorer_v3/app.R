library(shiny)
library(bslib)
library(plotly)
library(sf)
library(leaflet)
# Explicitly load the results BEFORE executing any script.
# Prevents figure3A from being loaded into a different environment from barras.R.
app_env <- environment()
archivo_datos <- "data/paper_2_results.RData"
if (!file.exists(archivo_datos)) {
  stop("No existe el archivo de figuras: ", normalizePath(archivo_datos, mustWork = FALSE),
       "\nDirectorio de trabajo: ", getwd())
}
figuras_cargadas <- load(archivo_datos, envir = app_env)
message("Figuras cargadas desde: ", normalizePath(archivo_datos))
message("Objetos cargados: ", paste(figuras_cargadas, collapse = ", "))

figuras_requeridas <- c("figure3A", "figure3B", "figure5", "figure6A", "figure6B",
                        "figure8", "figure9A", "figure9B", "figure11")
figuras_ausentes <- figuras_requeridas[!vapply(
  figuras_requeridas, exists, logical(1), envir = app_env, inherits = FALSE
)]
if (length(figuras_ausentes)) {
  stop("Faltan objetos originales en paper_2_results.RData: ",
       paste(figuras_ausentes, collapse = ", "),
       "\nObjetos disponibles: ", paste(figuras_cargadas, collapse = ", "))
}

# datos.R prepares the tables using the previously loaded objects.
sys.source("R/datos.R", envir = app_env)
sys.source("R/boxplots.R", envir = app_env)
sys.source("R/barras.R", envir = app_env)
sys.source("R/mapas.R", envir = app_env)
sys.source("R/sensibilidad.R", envir = app_env)
sys.source("R/inicio.R", envir = app_env)
sys.source("R/filtro_geografico.R", envir = app_env)
sys.source("R/comparacion_paises.R", envir = app_env)
sys.source("R/about.R", envir = app_env)

# Locality dimensions and figure-specific descriptions

locality_lookup <- list(
  
  territory = list(
    key = 'Territory',
    title = 'Locally situated journals',
    caption = "Identified through the presence of toponyms in their articles' titles.",
    
    desc_map_a = 'Description of map A for locally situated journals.',
    
    desc_map_b = 'Description of map B for locally situated journals.',
    
    desc_fields = 'Description of scientific fields for locally situated journals.',
    
    desc_mainstream = 'Description of mainstream locally situated journals.'
  ),
  
  producers = list(
    key = 'Producers',
    title = 'Locally informed journals',
    caption = "Identified through the geographically concentrated references their articles list.",
    
    desc_map_a = 'Description of map A for locally informed journals.',
    
    desc_map_b = 'Description of map B for locally informed journals.',
    
    desc_fields = 'Description of scientific fields for locally informed journals.',
    
    desc_mainstream = 'Description of mainstream locally informed journals.'
  ),
  
  recipients = list(
    key = 'Recipients',
    title = 'Locally relevant journals',
    caption = "Identified through the geographically concentrated citations their articles receive.",
    
    desc_map_a = 'Description of map A for locally relevant journals.',
    
    desc_map_b = 'Description of map B for locally relevant journals.',
    
    desc_fields = 'Description of scientific fields for locally relevant journals.',
    
    desc_mainstream = 'Description of mainstream locally relevant journals.'
  )
)

locality_panel <- function(id) {
  x <- locality_lookup[[id]]
  nav_panel(x$title,
            div(id=paste0('section_head_',id),class='compact-section-intro',
                div(class='compact-section-heading',h2(x$title)),
                p(x$caption),
                #tags$details(class='compact-methods',tags$summary('About the data and interpretation'),
                #p('The published visualisations reproduce the original paper figures and their original plotting colours.'),
                #p('Use the filters provided within each figure to explore its data.'))
            ),
            div(class='locality-content locality-stacked',
                tags$section(class='locality-section',
                             div(class='locality-section-title',h2('Geographical patterns'),
                                 p('Explore the participation of countries in local journals.')),
                             div(class='map-country-filters',
                                 div(class='map-country-filter',
                                     selectInput(paste0('map_geo_mode_',id),'Show area',
                                                 choices=c('World'='all','Countries'='countries','Continents'='regions'),selected='all')),
                                 div(class='map-country-filter',
                                     conditionalPanel(sprintf("input['map_geo_mode_%s'] == 'countries'",id),
                                                      selectizeInput(paste0('map_geo_countries_',id),'Countries',choices=NULL,multiple=TRUE,
                                                                     options=list(maxItems=4,placeholder='Choose up to four countries'))),
                                     conditionalPanel(sprintf("input['map_geo_mode_%s'] == 'regions'",id),
                                                      selectizeInput(paste0('map_geo_regions_',id),'Continents',
                                                                     choices=regiones_todas,multiple=TRUE,selected='Europe'))),
                                 actionButton(paste0('map_geo_reset_',id),'Show world',class='btn-outline-secondary')),
                             div(class='locality-map-grid',
                                 card(class='locality-figure-card',card_header('Map A · Articles in local journals'),
                                      leafletOutput(paste0('map_a_',id),height='510px'),
                                      map_range_control(paste0('map_min_a_',id),
                                                        '% of articles in local journals'),
                                      div(class='locality-chart-description', p(x$desc_map_a))),
                                 card(class='locality-figure-card',card_header('Map B · Articles in mainstream local journals'),
                                      leafletOutput(paste0('map_b_',id),height='510px'),
                                      map_range_control(paste0('map_min_b_',id),
                                                        '% of articles in mainstream local journals'),
                                      div(class='locality-chart-description', p(x$desc_map_b))))),
                tags$section(class='locality-section',
                             div(class='locality-section-title',h2('Indexing patterns'),
                                 p('Explore the distribution of mainstream local journals by field, country, and region.')),
                             div(class='locality-mainstream-grid',
                                 card(class='locality-figure-card',
                                      card_header('% of mainstream/non-mainstream local journals by field'),
                                      div(class='mainstream-inline-field-filter',
                                          selectInput(paste0('mainstream_field_',id),'Scientific field',
                                                      choices=c('All fields'='all',setNames(campos_orden,campos_orden)),
                                                      selected='all',width='100%')),
                                      plotlyOutput(paste0('fields_',id),height='550px'),
                                      div(class='locality-chart-description', p(x$desc_fields))),
                                 card(class='locality-figure-card',
                                      card_header('% of mainstream local journals by country and region'),
                                      div(class='mainstream-inline-region-filter',
                                          selectInput(paste0('mainstream_region_b_',id),'Continent',
                                                      choices=c('All continents'='all',setNames(regiones_todas,regiones_todas)),
                                                      selected='all',width='100%')),
                                      plotlyOutput(paste0('regional_mainstream_',id),height='550px'),
                                      div(class='locality-chart-description', p(x$desc_mainstream)))))))
}

map_range_control <- function(input_id, label) {
  div(class='map-percent-control',
      tags$label(`for`=input_id,class='control-label',label,
                 style='display:block;margin:0 0 8px;color:#173c50;font-size:15px;'),
      div(class='map-range-values',
          style='display:flex;justify-content:space-between;align-items:center;margin-bottom:8px;',
          tags$span(class='map-range-selected','0%',
                    style='background:#247b85;color:white;border-radius:4px;padding:2px 6px;font-size:12px;'),
          tags$span(class='map-range-maximum','100%',
                    style='background:#e8eef1;color:#40576a;border-radius:4px;padding:2px 6px;font-size:12px;')),
      div(class='map-gradient-interactive',
          style='position:relative;width:100%;height:34px;margin:0 0 5px;',
          div(class='map-gradient-track',
              style='position:absolute;top:10px;left:11px;right:11px;height:14px;border-radius:7px;background:linear-gradient(to right,#E6F598 0%,#ABDDA4 25%,#66C2A5 50%,#5EADBD 75%,#3288BD 100%);box-shadow:inset 0 0 0 1px rgba(23,60,80,.22);pointer-events:none;'),
          div(class='map-gradient-marker',
              style='position:absolute;top:5px;left:11px;transform:translateX(-50%);width:24px;height:24px;border:3px solid white;border-radius:50%;background:#247b85;box-shadow:0 0 0 1px #1a6875,0 1px 5px rgba(23,60,80,.25);pointer-events:none;'),
          tags$input(id=input_id,type='range',class='map-gradient-range',
                     min='0',max='100',step='1',value='0',`aria-label`=label,
                     style='position:absolute;inset:0;display:block;width:100%;height:34px;margin:0;padding:0;opacity:0;cursor:pointer;z-index:2;')),
      div(class='map-range-ticks',
          style='display:flex;justify-content:space-between;color:#566474;font-size:11px;',
          lapply(c(0,25,50,75,100),function(x) tags$span(paste0(x,'%')))))
}

ui <- page_navbar(
  fillable=FALSE,
  title='Local Journals Explorer',
  footer = div(
    class = 'dashboard-footer',
    div(
      class = 'home-method-note',
      tags$strong('Full article: '),
      tags$a(
        'Read "Presence and visibility of local journals in international scientific databases" published in Scientometrics by Di Césare & Robinson-García (2026).',
        href = 'https://doi.org/10.1007/s11192-026-05810-y',
        target = '_blank',
        rel = 'noopener noreferrer'
      )
    )
  ),
  header=tags$head(tags$link(rel='stylesheet',href = 'dashboard.css?v=5'),tags$script(src='map-gradient.js')),
  
  theme=bs_theme(version=5,bg='#F3F6F8',fg='#253B49',primary='#247B85'),
  inicio_panel(),
  locality_panel('territory'),locality_panel('producers'),locality_panel('recipients'),
  country_comparison_ui(),
  about_panel() 
)

server <- function(input,output,session) {
  country_comparison_server(input, output, session)
  for (id0 in names(locality_lookup)) local({
    id <- id0
    key <- locality_lookup[[id]]$key
    choice <- function(prefix) input[[paste0(prefix,id)]]
    maps <- mapas_originales[[key]]
    regionfig <- figuras_regionales[[key]]
    observeEvent(TRUE, {
      updateSelectizeInput(session,paste0('map_geo_countries_',id),
                           choices=sort(unique(as.character(preparar_mapa(maps$A,'A')$country_name))),server=TRUE)
    },once=TRUE)
    observeEvent(input[[paste0('map_geo_reset_',id)]], {
      updateSelectInput(session,paste0('map_geo_mode_',id),selected='all')
      updateSelectizeInput(session,paste0('map_geo_countries_',id),selected=character(0))
      session$sendCustomMessage('lj_map_range_reset',list(
        ids=c(paste0('map_min_a_',id),paste0('map_min_b_',id))))
    })
    map_area <- reactive({
      mode <- choice('map_geo_mode_')
      if (is.null(mode) || identical(mode,'all'))
        return(list(all=TRUE,countries=character(0),regions=character(0)))
      if (identical(mode,'countries')) {
        selected <- head(choice('map_geo_countries_'),4)
        validate(need(length(selected)>0,'Select one or more countries.'))
        return(list(all=FALSE,countries=selected,regions=character(0)))
      }
      regions <- choice('map_geo_regions_')
      validate(need(length(regions)>0,'Select at least one continent.'))
      list(all=FALSE,countries=paises_de_regiones(regions),regions=regions)
    })
    output[[paste0('map_a_',id)]] <- renderLeaflet({
      g <- map_area()
      dibujar_mapa_filtrado(preparar_mapa(maps$A,'A'),'A',g$countries,g$all,
                            minimum=if (is.null(choice('map_min_a_'))) 0 else choice('map_min_a_'),regions=g$regions)
    })
    output[[paste0('map_b_',id)]] <- renderLeaflet({
      g <- map_area()
      dibujar_mapa_filtrado(preparar_mapa(maps$B,'B'),'B',g$countries,g$all,
                            minimum=if (is.null(choice('map_min_b_'))) 0 else choice('map_min_b_'),regions=g$regions)
    })
    output[[paste0('fields_',id)]] <- renderPlotly({
      actual <- figuras_campos[[key]]
      selected_field <- choice('mainstream_field_')
      visible_fields <- if (is.null(selected_field) || identical(selected_field,'all')) campos_orden else selected_field
      dibujar_campos(actual$datos,grupos_visibles=grupos_orden,
                     campos_visibles=visible_fields,archivo=paste0('Figure_',actual$numero))
    })
    output[[paste0('regional_mainstream_',id)]] <- renderPlotly({
      selected <- choice('mainstream_region_b_')
      regions <- if (is.null(selected) || selected=='all') regiones_todas else intersect(regiones_todas,selected)
      validate(need(length(regions)>0,'No matching continent.'))
      dibujar_boxplot_seleccion(regionfig$mainstream,orden_figura[[key]]$mainstream,
                                regions,character(0),TRUE,'% of mainstream local journals',
                                paste0('Figure_',regionfig$mainstream_num))
    })
  })
}
shinyApp(ui,server)
