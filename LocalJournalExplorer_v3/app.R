library(shiny)
library(bslib)
library(plotly)
library(sf)
library(leaflet)
# Carga EXPLICITA de los resultados ANTES de ejecutar cualquier script.
# Evita que figure3A quede en un entorno diferente al de barras.R.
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

# datos.R prepara las tablas con los objetos ya cargados.
sys.source("R/datos.R", envir = app_env)
sys.source("R/boxplots.R", envir = app_env)
sys.source("R/barras.R", envir = app_env)
sys.source("R/mapas.R", envir = app_env)
sys.source("R/sensibilidad.R", envir = app_env)
sys.source("R/inicio.R", envir = app_env)
sys.source("R/filtro_geografico.R", envir = app_env)
# Separate exploratory analysis based on the reconstructed journal-country dataset.
sys.source("R/comparacion_paises.R", envir = app_env)


locality_lookup <- list(
  territory=list(key='Territory',title='Locally situated',figures='3 · 4 · 5',caption='Territory · Toponyms in article titles'),
  producers=list(key='Producers',title='Locally informed',figures='6 · 7 · 8',caption='Producers · Geographically concentrated references'),
  recipients=list(key='Recipients',title='Locally relevant',figures='9 · 10 · 11',caption='Recipients · Geographically concentrated citations')
)

# Each tile opens the corresponding original figure (or exploratory analysis).
# Panel mappings are kept explicit to avoid modifying published data or plot types.
gallery_specs <- function(id) {
  n <- if(id == 'territory') '3' else if(id == 'producers') '6' else '9'
  mainstream <- list(code=n, title=paste0('Figure ',n,' · Mainstream'),
                     label='Mainstream',
                     desc=if(id=='territory') 'Figures 3A–3B · Scientific fields and regional mainstream indexing, viewed together.'
                     else paste0('Figures ',n,'A–',n,'C · Scientific fields, regional distributions and threshold sensitivity, viewed together.'),
                     view='mainstream',thumb='mainstream',kind='Published')
  if(id == 'territory') return(list(
    mainstream,
    list(code='4',title='Figure 4 · A and B',label='Geographical patterns',
         desc='Two coordinated country maps with geographical highlighting',view='maps',thumb='map',kind='Published'),
    list(code='5',title='Figure 5',label='Non-English & Open Access',
         desc='Regional country-level distributions for both indicators',view='regional',regional='language_oa',thumb='box',kind='Published')
  ))
  f <- if(id=='producers') c('6','7','8') else c('9','10','11')
  list(
    mainstream,
    list(code=f[2],title=paste0('Figure ',f[2],' · A and B'),label='Geographical patterns',
         desc='Two coordinated country maps with interactive percentage thresholds',
         view='maps',thumb='map',kind='Published'),
    list(code=f[3],title=paste0('Figure ',f[3],' · A, B and C'),
         label='Non-English & Open Access',
         desc=paste0('Figures ',f[3],'A–C · Regional publication indicators and threshold sensitivity, shown together.'),
         view='publication',thumb='publication',kind='Published')
  )
}

# Every preview is rendered from the same R source data / plotting functions as
# its expanded version. No static illustration or image lookup is used.
preview_ui <- function(id, spec) {
  prefix <- paste0('preview_',id,'_',spec$code)
  if (identical(spec$view,'mainstream')) return(div(class='mainstream-preview-row',
                                                    div(class='mainstream-preview-panel',tags$span('A · Scientific fields'),
                                                        plotlyOutput(paste0(prefix,'_fields'),height='190px')),
                                                    div(class='mainstream-preview-panel',tags$span('B · Regional distributions'),
                                                        plotlyOutput(paste0(prefix,'_regional'),height='190px')),
                                                    if(id!='territory') div(class='mainstream-preview-panel',tags$span('C · Threshold sensitivity'),
                                                                            plotlyOutput(paste0(prefix,'_threshold'),height='190px'))
  ))
  if (identical(spec$view,'publication')) return(div(class='publication-preview-row publication-preview-grouped',
                                                     div(class='publication-preview-ab',
                                                         tags$div(class='publication-preview-group-title','A + B · Non-English & Open Access'),
                                                         div(class='publication-preview-ab-plots',
                                                             div(class='publication-preview-panel',tags$span('A · Non-English'),
                                                                 plotlyOutput(paste0(prefix,'_en'),height='195px')),
                                                             div(class='publication-preview-panel',tags$span('B · Open Access'),
                                                                 plotlyOutput(paste0(prefix,'_oa'),height='195px')))),
                                                     div(class='publication-preview-panel',tags$span('C · Threshold sensitivity'),
                                                         plotlyOutput(paste0(prefix,'_threshold_en'),height='100px'),
                                                         plotlyOutput(paste0(prefix,'_threshold_oa'),height='100px'))
  ))
  if (identical(spec$view,'maps')) return(div(class='figure-preview-pair',
                                              div(class='preview-pane',tags$span('Panel A'),leafletOutput(paste0(prefix,'_a'),height='175px')),
                                              div(class='preview-pane',tags$span('Panel B'),leafletOutput(paste0(prefix,'_b'),height='175px'))))
  if (identical(spec$regional,'language_oa') || identical(spec$sens,'language'))
    return(div(class='figure-preview-pair',
               div(class='preview-pane',tags$span('Non-English'),plotlyOutput(paste0(prefix,'_en'),height='175px')),
               div(class='preview-pane',tags$span('Open Access'),plotlyOutput(paste0(prefix,'_oa'),height='175px'))))
  div(class='figure-preview-single',plotlyOutput(prefix,height='190px'))
}

figure_tile <- function(id, spec) {
  div(class=if(spec$view %in% c('mainstream','publication')) 'figure-tile mainstream-tile' else 'figure-tile',
      div(class='live-preview',preview_ui(id,spec)),
      div(class='figure-tile-content',
          div(class='figure-tile-meta',span(class='figure-tile-id',spec$title),
              span(class=if(spec$kind=='Exploratory') 'figure-tile-kind kind-exploratory' else 'figure-tile-kind',spec$kind)),
          h3(spec$label),p(spec$desc),
          if(identical(spec$view,'fields')) span(class='figure-preview-scope','Published worldwide totals · geographic filter not applicable'),
          actionButton(paste0('open_',id,'_',spec$code),
                       label='Open figure  ↗',class='figure-tile-open-button')),
      # Transparent click surface for the chart itself; actual widget stays visible.
      actionButton(paste0('open_img_',id,'_',spec$code),label=span(class='visually-hidden',paste('Open',spec$title)),
                   class='figure-preview-open',title=paste('Open',spec$title)))
}

locality_panel <- function(id) {
  x <- locality_lookup[[id]]
  view <- paste0('view_',id)
  nav_panel(x$title,
            div(id=paste0('section_head_',id),class='compact-section-intro',
                div(class='compact-section-heading',h2(x$title),span(class='compact-figure-caption',paste('Figures',x$figures))),
                p(x$caption),
                tags$details(class='compact-methods',tags$summary('About the data and interpretation'),
                             p('The published visualisations reproduce the original paper figures and their original plotting colours.'),
                             p('Use the filters provided within each figure to explore its data.'))),
            div(class='locality-content',
                div(class='gallery-view-state',
                    selectInput(view,NULL,choices=c('All figures'='gallery','Mainstream'='mainstream',
                                                    'Geographical patterns'='maps',
                                                    'Non-English / Open Access'=if(id=='territory') 'regional' else 'publication'),selected='gallery')),
                conditionalPanel(sprintf("input['%s'] == 'gallery'",view),
                                 div(class='figure-gallery-header',
                                     div(h2('Explore the figures'),p('Select a grouped chart to enlarge it and use its own filters.')),
                                     span(class='figure-count',paste(length(gallery_specs(id)),'visualisations'))),
                                 div(class='figure-gallery-grid',lapply(gallery_specs(id),function(spec) figure_tile(id,spec)))),
                conditionalPanel(sprintf("input['%s'] != 'gallery'",view),
                                 div(class='figure-detail-toolbar',
                                     actionButton(paste0('back_',id),'←  All figures',class='figure-back-button'))),
                conditionalPanel(sprintf("input['%s'] == 'mainstream'",view),
                                 div(class='mainstream-detail-heading',
                                     h2(paste0('Mainstream · Figure ',if(id=='territory')'3' else if(id=='producers')'6' else '9')),
                                     p('Published panels shown together with independent scientific-field and continent filters.'),
                                     actionButton(paste0('mainstream_reset_',id),'Reset Mainstream filters',class='btn-outline-secondary')),
                                 card(card_header(paste0(if(id=='territory')'3A' else if(id=='producers')'6A' else '9A',
                                                         ' · Scientific fields')),
                                      div(class='global-filter-note','Worldwide scientific-field aggregates. Select a single field to show it enlarged; the regional filter does not recalculate this panel.'),
                                      div(class='mainstream-inline-field-filter',
                                          selectInput(paste0('mainstream_field_',id),'Scientific field',
                                                      choices=c('All fields'='all',setNames(campos_orden,campos_orden)),selected='all',width='300px')),
                                      plotlyOutput(paste0('fields_',id),height='530px')),
                                 card(card_header(paste0(if(id=='territory')'3B' else if(id=='producers')'6B' else '9B',
                                                         ' · Regional distribution of mainstream local journals')),
                                      div(class='mainstream-inline-region-filter',
                                          selectInput(paste0('mainstream_region_b_',id),'Continent · Figure B',
                                                      choices=c('All continents'='all',
                                                                setNames(regiones_todas,regiones_todas)),selected='all',width='310px')), 
                                      div(class='global-filter-note','Original regional boxes and medians are preserved.'),
                                      plotlyOutput(paste0('regional_mainstream_',id),height='570px')),
                                 if(id!='territory') card(
                                   card_header(paste0(if(id=='producers')'6C' else '9C',' · Threshold sensitivity · regional medians')),
                                   div(class='mainstream-inline-region-filter',
                                       selectInput(paste0('mainstream_region_c_',id),'Continent · Figure C',
                                                   choices=c('All continents'='all',
                                                             setNames(regiones_todas,regiones_todas)),selected='all',width='310px')), 
                                   div(class='global-filter-note','Published sensitivity medians are regional, not country-level.'),
                                   plotlyOutput(paste0('sens_reg_',id),height='450px'))),
                if(id=='territory') conditionalPanel(sprintf("input['%s'] == 'regional'",view),
                                                     div(class='section-view-title','Non-English and Open Access · Figure 5'),
                                                     layout_columns(card(card_header('Non-English'),plotlyOutput(paste0('regional_lang_',id),height='570px')),
                                                                    card(card_header('Open Access'),plotlyOutput(paste0('regional_oa_',id),height='570px')),col_widths=c(6,6))),
                if(id!='territory') conditionalPanel(sprintf("input['%s'] == 'publication'",view),
                                                     div(class='publication-detail-heading',
                                                         h2(paste0('Non-English & Open Access · Figure ',if(id=='producers') '8' else '11')),
                                                         p('Figures A and B share a continent selector. Figure C has an independent selector.'),
                                                         actionButton(paste0('publication_reset_',id),'Reset publication filters',class='btn-outline-secondary')),
                                                     card(class='publication-comparison-card',
                                                          card_header(paste0('Figures ',if(id=='producers') '8' else '11',
                                                                             'A + B · Regional comparison')),
                                                          div(class='publication-inline-region-filter publication-shared-region-filter',
                                                              selectInput(paste0('publication_region_ab_',id),'Continent · Figures A and B',
                                                                          choices=c('All continents'='all',
                                                                                    setNames(regiones_todas,regiones_todas)),selected='all',width='310px')), 
                                                          div(class='publication-comparison-two',
                                                              div(class='publication-comparison-plot',
                                                                  h4('A · Non-English'),
                                                                  plotlyOutput(paste0('publication_en_',id),height='460px')),
                                                              div(class='publication-comparison-plot',
                                                                  h4('B · Open Access'),
                                                                  plotlyOutput(paste0('publication_oa_',id),height='460px')))),
                                                     card(card_header(paste0(if(id=='producers') '8C' else '11C',' · Threshold sensitivity')),
                                                          div(class='publication-inline-region-filter',
                                                              selectInput(paste0('publication_region_c_',id),'Continent · Figure C',
                                                                          choices=c('All continents'='all',
                                                                                    setNames(regiones_todas,regiones_todas)),selected='all',width='310px')), 
                                                          div(class='global-filter-note','Published changes in regional medians (percentage points). These are not country-level estimates.'),
                                                          layout_columns(
                                                            div(class='publication-sensitivity-pane',h4('Non-English'),plotlyOutput(paste0('publication_sens_en_',id),height='390px')),
                                                            div(class='publication-sensitivity-pane',h4('Open Access'),plotlyOutput(paste0('publication_sens_oa_',id),height='390px')),
                                                            col_widths=c(6,6)))),
                conditionalPanel(sprintf("input['%s'] == 'maps'",view),
                                 div(class='section-view-title',paste('Figure',mapas_originales[[x$key]]$numero,'· Country-level maps')),
                                 div(class='map-country-filters',
                                     div(class='map-country-filter',
                                         selectInput(paste0('map_geo_mode_',id),'Show area',
                                                     choices=c('World'='all','Countries (up to 4)'='countries','Continents'='regions'),selected='all')),
                                     div(class='map-country-filter',
                                         conditionalPanel(sprintf("input['map_geo_mode_%s'] == 'countries'",id),
                                                          selectizeInput(paste0('map_geo_countries_',id),'Countries',choices=NULL,multiple=TRUE,
                                                                         options=list(maxItems=4,placeholder='Choose up to four countries'))),
                                         conditionalPanel(sprintf("input['map_geo_mode_%s'] == 'regions'",id),
                                                          selectizeInput(paste0('map_geo_regions_',id),'Continents',
                                                                         choices=regiones_todas,multiple=TRUE,selected='Europe'))),
                                     actionButton(paste0('map_geo_reset_',id),'Show world',class='btn-outline-secondary')),
                                 layout_columns(
                                   card(card_header('A · Articles in local journals'),
                                        leafletOutput(paste0('map_a_',id),height='430px'),
                                        map_range_control(paste0('map_min_a_',id),
                                                          '% of articles in local journals · minimum')),
                                   card(card_header('B · Mainstream articles within local output'),
                                        leafletOutput(paste0('map_b_',id),height='430px'),
                                        map_range_control(paste0('map_min_b_',id),
                                                          '% of articles in mainstream local journals · minimum')),
                                   col_widths=c(6,6)))
            ) # end figure-detail conditionalPanel
  )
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
  id = "lj_main_nav",
  selected = "home",
  fillable=FALSE,
  title='Local Journals Explorer',
  header=tags$head(tags$link(rel='stylesheet',href='dashboard.css'),tags$script(src='map-gradient.js'),
                   tags$script(HTML("Shiny.addCustomMessageHandler('lj_scroll_section', function(id) { window.setTimeout(function() { var h = document.getElementById('section_head_' + id); if (h) { h.scrollIntoView({behavior: 'smooth', block: 'start'}); } }, 130); });"))),
  
  theme=bs_theme(version=5,bg='#F3F6F8',fg='#253B49',primary='#247B85'),
  inicio_panel(),
  locality_panel('territory'),locality_panel('producers'),locality_panel('recipients'),
  country_comparison_ui(),
  nav_panel('About',div(class='about-placeholder',h2('About'),tags$div(class='about-paper',
                                                                       tags$a(href='https://doi.org/10.1007/s11192-026-05810-y',target='_blank',rel='noopener noreferrer',
                                                                              'Read the paper'))))
)

server <- function(input,output,session) {
  # Load the exploratory CSV only when Country comparison is first opened.
  observeEvent({
    if (identical(input$lj_main_nav, "country-comparison")) TRUE else NULL
  }, {
    country_comparison_server(input, output, session)
  }, ignoreNULL = TRUE, ignoreInit = FALSE, once = TRUE)
  for (id0 in names(locality_lookup)) local({
    id <- id0
    key <- locality_lookup[[id]]$key
    choice <- function(prefix) input[[paste0(prefix,id)]]
    specs <- gallery_specs(id)
    observeEvent(input[[paste0('back_',id)]], {
      updateSelectInput(session,paste0('view_',id),selected='gallery')
      session$sendCustomMessage('lj_scroll_section',id)
    })
    observeEvent(input[[paste0('mainstream_reset_',id)]], {
      updateSelectInput(session,paste0('mainstream_region_b_',id),selected='all')
      if (id != 'territory') updateSelectInput(session,paste0('mainstream_region_c_',id),selected='all')
      updateSelectInput(session,paste0('mainstream_field_',id),selected='all')
    })
    if (id != 'territory') observeEvent(input[[paste0('publication_reset_',id)]], {
      for(panel in c('ab','c'))
        updateSelectInput(session,paste0('publication_region_',panel,'_',id),selected='all')
    })
    for (spec0 in specs) local({
      spec <- spec0
      open_figure <- function() {
        if (!is.null(spec$regional))
          updateRadioButtons(session,paste0('regional_type_',id),selected=spec$regional)
        updateSelectInput(session,paste0('view_',id),selected=spec$view)
        session$sendCustomMessage('lj_scroll_section',id)
      }
      observeEvent(input[[paste0('open_',id,'_',spec$code)]], open_figure())
      observeEvent(input[[paste0('open_img_',id,'_',spec$code)]], open_figure())
    })
    maps <- mapas_originales[[key]]
    regionfig <- figuras_regionales[[key]]
    sens <- if (key!='Territory') figuras_sensibilidad[[key]] else NULL
    chart_region_context <- function(selector_prefix, panel) {
      selected <- choice(paste0(selector_prefix,panel,'_'))
      if (is.null(selected) || selected == 'all') return(list(regions=regiones_todas))
      list(regions=intersect(regiones_todas,selected))
    }
    mainstream_context <- function(which_panel) {
      list(regions=chart_region_context('mainstream_region_',which_panel)$regions,
           countries=character(0),highlight=FALSE,mode='regions')
    }
    mainstream_preview_regions <- reactive(regiones_todas)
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
      req(choice('view_')=='maps')
      g <- map_area()
      dibujar_mapa_filtrado(preparar_mapa(maps$A,'A'),'A',g$countries,g$all,
                            minimum=if (is.null(choice('map_min_a_'))) 0 else choice('map_min_a_'),regions=g$regions)
    })
    output[[paste0('map_b_',id)]] <- renderLeaflet({
      req(choice('view_')=='maps')
      g <- map_area()
      dibujar_mapa_filtrado(preparar_mapa(maps$B,'B'),'B',g$countries,g$all,
                            minimum=if (is.null(choice('map_min_b_'))) 0 else choice('map_min_b_'),regions=g$regions)
    })
    output[[paste0('fields_',id)]] <- renderPlotly({
      req(choice('view_')=='mainstream')
      actual <- figuras_campos[[key]]
      selected_field <- choice('mainstream_field_')
      visible_fields <- if (is.null(selected_field) || identical(selected_field,'all')) campos_orden else selected_field
      dibujar_campos(actual$datos,grupos_visibles=grupos_orden,
                     campos_visibles=visible_fields,archivo=paste0('Figure_',actual$numero))
    })
    output[[paste0('regional_caption_',id)]] <- renderText({
      paste('Original Figure',if(choice('regional_type_')=='mainstream')regionfig$mainstream_num else regionfig$language_num)
    })
    output[[paste0('regional_mainstream_',id)]] <- renderPlotly({
      req(choice('view_')=='mainstream')
      selection <- mainstream_context('b')
      validate(need(length(selection$regions)>0,'No matching continent for the selected countries.'))
      dibujar_boxplot_seleccion(regionfig$mainstream,orden_figura[[key]]$mainstream,
                                selection$regions,selection$countries,!selection$highlight,
                                '% of mainstream local journals',paste0('Figure_',regionfig$mainstream_num))
    })
    if (id == 'territory') for (metric0 in c('Non-English','Open Access')) local({
      metric <- metric0
      prefix <- if(metric=='Non-English') 'regional_lang_' else 'regional_oa_'
      output[[paste0(prefix,id)]] <- renderPlotly({
        req(choice('view_')=='regional')
        # Figure 5 is a REGIONAL comparison: ignore selected individual countries.
        regions <- mainstream_preview_regions()
        df <- regionfig$language_oa
        dibujar_boxplot_seleccion(df[df$metric==metric,,drop=FALSE],
                                  orden_figura[[key]]$language_oa,regions,character(0),TRUE,
                                  '% of articles in local journals',paste0('Figure_',regionfig$language_num,'_',gsub(' ','',metric)))
      })
    })
    if (id != 'territory') for(metric0 in c('Non-English','Open Access')) local({
      metric <- metric0
      # A and B deliberately use the same chart-local region selection.
      panel <- 'ab'
      prefix <- if(metric=='Non-English') 'publication_en_' else 'publication_oa_'
      output[[paste0(prefix,id)]] <- renderPlotly({
        req(choice('view_')=='publication')
        selected_regions <- chart_region_context('publication_region_',panel)$regions
        df <- regionfig$language_oa
        dibujar_boxplot_seleccion(df[df$metric==metric,,drop=FALSE],
                                  orden_figura[[key]]$language_oa,selected_regions,
                                  character(0),TRUE,'% of articles in local journals',
                                  paste0('Figure_',regionfig$language_num,'_',gsub(' ','',metric)))
      })
      sens_prefix <- if(metric=='Non-English') 'publication_sens_en_' else 'publication_sens_oa_'
      output[[paste0(sens_prefix,id)]] <- renderPlotly({
        req(choice('view_')=='publication')
        regions <- chart_region_context('publication_region_','c')$regions
        config_sens(grafico_sens_idioma(sens$language$datos,metric,regions,sens$condicion),
                    paste0('Figure_',sens$language$numero,'_',gsub(' ','',metric)))
      })
    })
    if (!is.null(sens)) {
      output[[paste0('sens_reg_',id)]] <- renderPlotly({
        req(choice('view_')=='mainstream')
        selection <- mainstream_context('c')
        validate(need(length(selection$regions)>0,'No matching continent for the selected countries.'))
        config_sens(grafico_sens_region(sens$regional$datos,selection$regions,sens$condicion),
                    paste0('Figure_',sens$regional$numero))
      })
    }
    thumbnail_plot <- function(p) {
      plotly::config(plotly::layout(p,
                                    font=list(size=9,family='Arial',color='#243746'),
                                    margin=list(l=55,r=10,t=15,b=55),
                                    showlegend=FALSE),displayModeBar=FALSE,displaylogo=FALSE)
    }
    for (spec0 in specs) local({
      spec <- spec0
      output_id <- paste0('preview_',id,'_',spec$code)
      if (identical(spec$view,'mainstream')) {
        output[[paste0(output_id,'_fields')]] <- renderPlotly({
          req(choice('view_')=='gallery')
          actual <- figuras_campos[[key]]
          thumbnail_plot(dibujar_campos(actual$datos,grupos_visibles='Overall',
                                        archivo=paste0('Preview_',actual$numero)))
        })
        output[[paste0(output_id,'_regional')]] <- renderPlotly({
          req(choice('view_')=='gallery')
          regions <- mainstream_preview_regions()
          thumbnail_plot(dibujar_boxplot_seleccion(regionfig$mainstream,
                                                   orden_figura[[key]]$mainstream,regions,character(0),TRUE,
                                                   '% of mainstream local journals','Preview_mainstream'))
        })
        if(!is.null(sens)) {
          output[[paste0(output_id,'_threshold')]] <- renderPlotly({
            req(choice('view_')=='gallery')
            regions <- mainstream_preview_regions()
            thumbnail_plot(grafico_sens_region(sens$regional$datos,regions,sens$condicion))
          })
        }
      } else if (identical(spec$view,'publication')) {
        for(metric0 in c('Non-English','Open Access')) local({
          metric <- metric0
          suffix <- if(metric=='Non-English') '_en' else '_oa'
          output[[paste0(output_id,suffix)]] <- renderPlotly({
            req(choice('view_')=='gallery')
            regions <- mainstream_preview_regions()
            df <- regionfig$language_oa
            thumbnail_plot(dibujar_boxplot_seleccion(df[df$metric==metric,,drop=FALSE],
                                                     orden_figura[[key]]$language_oa,regions,character(0),TRUE,
                                                     '% of articles','Preview_publication'))
          })
          output[[paste0(output_id,'_threshold',suffix)]] <- renderPlotly({
            req(choice('view_')=='gallery')
            regions <- mainstream_preview_regions()
            thumbnail_plot(grafico_sens_idioma(sens$language$datos,metric,regions,sens$condicion))
          })
        })
      } else if (identical(spec$view,'maps')) {
        for (panel0 in c('a','b')) local({
          panel <- panel0
          output[[paste0(output_id,'_',panel)]] <- renderLeaflet({
            req(choice('view_')=='gallery')
            source_map <- if(panel=='a') maps$A else maps$B
            dibujar_mapa_filtrado(preparar_mapa(source_map,toupper(panel)),toupper(panel))
          })
        })
      } else if (identical(spec$view,'regional')) {
        if (identical(spec$regional,'mainstream')) {
          output[[output_id]] <- renderPlotly({
            req(choice('view_')=='gallery')
            thumbnail_plot(dibujar_boxplot_seleccion(regionfig$mainstream,
                                                     orden_figura[[key]]$mainstream,regiones_todas,character(0),TRUE,
                                                     '% of mainstream local journals','Preview_boxplot'))
          })
        } else {
          for (metric0 in c('Non-English','Open Access')) local({
            metric <- metric0
            suffix <- if(metric=='Non-English')'_en' else '_oa'
            output[[paste0(output_id,suffix)]] <- renderPlotly({
              req(choice('view_')=='gallery')
              # The Figure 5 preview inherits regions only, not selected countries.
              regions <- mainstream_preview_regions()
              df <- regionfig$language_oa
              thumbnail_plot(dibujar_boxplot_seleccion(df[df$metric==metric,,drop=FALSE],
                                                       orden_figura[[key]]$language_oa,regions,character(0),TRUE,
                                                       '% of articles','Preview_language'))
            })
          })
        }
      }
    })
    
  })
}
shinyApp(ui,server)
