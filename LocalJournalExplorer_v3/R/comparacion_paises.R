# Country comparison: independent profiles for up to two countries

# Uses reconstructed exploratory data without modifying published figures
country_comparison_inline_styles <- function() {
  tags$style(htmltools::HTML("/* CSS embedded in the Country comparison panel to avoid stale stylesheet cache. */\n.ljcc {max-width:none!important;width:100%!important;margin:16px auto 36px!important;padding:0 10px 20px;}\n.ljcc .country-filter-card {background:#e8f2f4;border:1px solid #d5e5e9;border-radius:12px;padding:17px 19px;margin:12px 0 20px;}\n.ljcc .country-filter-grid {display:grid!important;grid-template-columns:repeat(3,minmax(0,1fr)) minmax(155px,.56fr);gap:14px;align-items:end;}\n.ljcc .country-control {min-width:0;}\n.ljcc .country-control .shiny-input-container {width:100%!important;margin:0!important;}\n.ljcc .country-reset .btn {width:100%;min-height:39px;}\n.ljcc .country-compare-context {font-size:12px;color:#527480;margin-top:12px;}\n.ljcc .country-v2-grid {display:grid!important;grid-template-columns:repeat(2,minmax(0,1fr))!important;gap:18px!important;align-items:start!important;width:100%!important;max-width:none!important;margin:16px 0 22px!important;}\n.ljcc .country-v2-grid.country-v2-single {grid-template-columns:minmax(0,1fr)!important;max-width:980px!important;margin-left:auto!important;margin-right:auto!important;}\n.ljcc .country-v2-column {display:flex!important;flex-direction:column!important;gap:15px!important;min-width:0!important;width:100%!important;max-width:100%!important;}\n.ljcc .country-v2-profile,.ljcc .country-v2-panel {display:block!important;background:#fff!important;border:1px solid #d7e5e9!important;border-radius:13px!important;box-shadow:0 3px 12px rgba(23,60,80,.075)!important;overflow:hidden!important;min-width:0!important;max-width:100%!important;}\n.ljcc .country-v2-hero-heading {display:flex!important;justify-content:space-between;align-items:center;gap:8px;flex-wrap:wrap;background:#173C50!important;color:#fff!important;padding:13px 18px!important;}\n.ljcc .country-v2-hero-heading h2 {margin:0!important;font-size:23px!important;line-height:1.15!important;color:#fff!important;font-weight:700!important;}\n.ljcc .country-v2-region {font-size:12px!important;color:#D6E8EA!important;}\n.ljcc .country-v2-hero-body {display:grid!important;grid-template-columns:minmax(0,1.35fr) minmax(145px,.8fr)!important;align-items:stretch!important;gap:12px!important;padding:15px!important;}\n.ljcc .country-v2-kpis {display:grid!important;grid-template-columns:repeat(2,minmax(0,1fr))!important;gap:9px!important;min-width:0!important;}\n.ljcc .country-v2-kpi {display:flex!important;flex-direction:column!important;justify-content:center;gap:6px!important;padding:12px 10px!important;border-radius:9px!important;border:1px solid #e0eaed!important;background:#f3f8f9!important;min-width:0!important;}\n.ljcc .country-v2-kpi span {color:#58717c!important;font-size:12px!important;line-height:1.25!important;}\n.ljcc .country-v2-kpi strong {display:block!important;color:#173c50!important;font-size:23px!important;line-height:1.08!important;overflow-wrap:anywhere;}\n.ljcc .country-v2-kpi strong.country-v2-kpi-field {font-size:15px!important;line-height:1.2!important;}\n.ljcc .country-v2-kpi small {color:#607987!important;font-size:11px!important;}\n.ljcc .country-v2-map-box {display:flex!important;align-items:center!important;justify-content:center!important;min-width:0!important;border-radius:9px!important;background:#f5fafb!important;overflow:hidden!important;padding:4px!important;}\n.ljcc .country-v2-map-box .shiny-plot-output {height:155px!important;width:100%!important;max-width:100%!important;}\n.ljcc .country-v2-footnote {font-size:11px!important;color:#667b84!important;padding:0 16px 12px!important;margin:0!important;}\n.ljcc .country-v2-panel {padding:16px!important;}\n.ljcc .country-v2-panel h3 {font-size:16px!important;color:#173c50!important;font-weight:700!important;margin:0 0 5px!important;line-height:1.25!important;}\n.ljcc .country-v2-help {font-size:12px!important;color:#607987!important;margin:0 0 9px!important;}\n.ljcc .country-v2-top-list {padding-left:23px!important;margin:4px 0 0!important;}\n.ljcc .country-v2-top-list li {padding:8px 0!important;border-bottom:1px solid #e5eef0!important;}\n.ljcc .country-v2-top-list li:last-child {border-bottom:0!important;}\n.ljcc .country-v2-top-list a {color:#247b85!important;text-decoration:none!important;font-weight:600!important;}\n.ljcc .country-v2-top-list strong {display:block!important;color:#58717c!important;font-size:12px!important;margin-top:2px!important;}\n.ljcc .country-v2-directory-tools {display:flex!important;justify-content:flex-start!important;}\n.ljcc .country-v2-directory-tools .shiny-input-container {width:min(270px,100%)!important;margin:0 0 10px!important;}\n.ljcc .country-v2-directory-tools label {font-size:12px!important;color:#587582!important;}\n.ljcc .country-v2-panel .dataTables_wrapper {padding:0!important;max-width:100%!important;}\n.ljcc .country-v2-panel .dataTables_filter input {max-width:155px!important;}\n.ljcc .country-v2-panel table {font-size:12px!important;width:100%!important;}\n.ljcc .country-v2-panel table td,.ljcc .country-v2-panel table th {white-space:normal!important;overflow-wrap:anywhere!important;}\n@media (max-width:1100px) {\n  .ljcc .country-v2-hero-body {grid-template-columns:1fr!important;}\n  .ljcc .country-v2-map-box .shiny-plot-output {height:125px!important;}\n  .ljcc .country-v2-kpi strong {font-size:20px!important;}\n  .ljcc .country-v2-kpi strong.country-v2-kpi-field {font-size:14px!important;}\n}\n@media (max-width:760px) {\n  .ljcc .country-filter-grid {grid-template-columns:repeat(2,minmax(0,1fr))!important;}\n  .ljcc .country-v2-grid {grid-template-columns:1fr!important;}\n  .ljcc .country-v2-grid.country-v2-single {max-width:none!important;}\n  .ljcc .country-v2-hero-body {grid-template-columns:minmax(0,1.4fr) minmax(120px,.8fr)!important;}\n}\n@media (max-width:520px) {\n  .ljcc .country-filter-grid {grid-template-columns:1fr!important;}\n  .ljcc .country-v2-hero-body {grid-template-columns:1fr!important;}\n  .ljcc .country-v2-kpi strong {font-size:20px!important;}\n}\n"))
}

# Read the original Paper 2 percentages, not reconstructed exploratory data
country_paper_metrics <- function(country, dimension) {
  aliases <- c(
    "Brunei" = "Brunei Darussalam",
    "Cabo Verde" = "Republic of Cabo Verde",
    "Czechia" = "Czech Republic",
    "East Timor" = "Timor-Leste",
    "Falkland Islands" = "Falkland Islands / Malvinas",
    "Faroe Islands" = "Faeroe Islands",
    "Gambia" = "The Gambia",
    "Hong Kong S.A.R." = "Hong Kong",
    "Ivory Coast" = "Côte d'Ivoire",
    "Laos" = "Lao PDR",
    "Macao S.A.R" = "Macao",
    "North Korea" = "Dem. Rep. Korea",
    "Republic of Serbia" = "Serbia",
    "Russia" = "Russian Federation",
    "South Korea" = "Republic of Korea",
    "São Tomé and Príncipe" = "São Tomé and Principe",
    "The Bahamas" = "Bahamas",
    "United Republic of Tanzania" = "Tanzania",
    "United States of America" = "United States",
    "eSwatini" = "Kingdom of eSwatini"
  )
  paper_country <- if (country %in% names(aliases)) unname(aliases[country]) else country
  figure <- switch(dimension, situated = figure5, informed = figure8, relevant = figure11)
  figure_num <- switch(dimension, situated = "5", informed = "8", relevant = "11")
  d <- quitar_geometria(figure)
  get_metric <- function(metric) {
    values <- d$percent[which(as.character(d$name_long) == paper_country &
                                as.character(d$metric) == metric)]
    if (length(values) > 1L) stop("Duplicate Paper 2 country/metric: ", paper_country, " / ", metric)
    available <- length(values) == 1L && is.finite(values[1])
    list(pct = if (available) sprintf("%.1f%%", values[1]) else "—",
         detail = paste0("Paper 2 · Figure ", figure_num,
                         if (!available) " · No data" else ""))
  }
  list(non_english = get_metric("Non-English"), open_access = get_metric("Open Access"))
}

# Filters, country columns and methodological notes
country_comparison_ui <- function() {
  bslib::nav_panel(
    "Country comparison", value = "country-comparison",
    div(class = "country-compare country-compare-v2 ljcc",
        country_comparison_inline_styles(),
        div(class = "compact-section-intro",
            div(class = "compact-section-heading",
                h2("Country comparison"),
                span(class = "compact-figure-caption")),
            p("Explore and compare up to two countries that published articles in local journals during 2023.")),
        div(class = "country-filter-card",
            div(class = "country-filter-grid",
                div(class = "country-control",
                    selectInput("cmp_dimension", "Locality dimension",
                                choices = c("Locally situated" = "situated",
                                            "Locally informed" = "informed",
                                            "Locally relevant" = "relevant"),
                                selected = "informed", width = "100%")),
                div(class = "country-control",
                    selectizeInput("cmp_country_1", "Country 1", choices = NULL,
                                   selected = "Spain", width = "100%")),
                div(class = "country-control",
                    selectizeInput("cmp_country_2", "Country 2 · optional", choices = NULL,
                                   selected = "", width = "100%")),
                div(class = "country-control country-reset",
                    actionButton("cmp_reset", "Reset comparison",
                                 icon = icon("rotate-ccw"), class = "btn-outline-secondary"))),
            div(class = "country-compare-context", textOutput("cmp_selection_note"))),
        uiOutput("cmp_country_columns"),
        #div(class = "country-methods",
        #tags$details(
        #tags$summary("Data sources, definitions and limitations"),
        #p("Source: reconstructed journal–country records from 2023 article counts, metadata and locality classifications. Non-English and Open Access percentages are taken directly from Paper 2 (Figures 5, 8 and 11), without recalculation. A dash indicates no published value."),
        #p("Country means the country associated with the articles, not necessarily the journal's publisher. Region is the geographical region of the selected country."),
        #p("Mainstream refers to indexing in Web of Science or Scopus. The percentage counts distinct journals, not articles. A journal may be both mainstream and locally classified.")))
    ))}

# Load country-journal records and update the selected countries
country_comparison_server <- function(input, output, session) {
  data_file <- "data/country_journals_exploratory.csv.gz"
  if (!file.exists(data_file)) {
    warning("Country comparison dataset not found: ", data_file)
    return(invisible(NULL))
  }
  cmp_data <- utils::read.csv(gzfile(data_file), stringsAsFactors = FALSE,
                              colClasses = c(OA_source_ID = "character"))
  cmp_data$articles_2023 <- suppressWarnings(as.numeric(cmp_data$articles_2023))
  cmp_data$mainstream <- suppressWarnings(as.numeric(cmp_data$mainstream))
  all_countries <- sort(unique(cmp_data$country[!is.na(cmp_data$country) & nzchar(cmp_data$country)]))
  start_1 <- if ("Spain" %in% all_countries) "Spain" else all_countries[1]
  start_2 <- ""
  
  observeEvent(TRUE, {
    updateSelectizeInput(session, "cmp_country_1", choices = all_countries,
                         selected = start_1, server = TRUE)
  }, once = TRUE)
  observeEvent(input$cmp_country_1, {
    allowed <- setdiff(all_countries, input$cmp_country_1)
    prev <- isolate(input$cmp_country_2)
    choice <- if (!is.null(prev) && prev %in% allowed) prev else ""
    updateSelectizeInput(session, "cmp_country_2",
                         choices = c("No second country" = "", allowed),
                         selected = choice, server = TRUE)
  }, ignoreInit = FALSE)
  observeEvent(input$cmp_reset, {
    updateSelectInput(session, "cmp_dimension", selected = "informed")
    updateSelectizeInput(session, "cmp_country_1", selected = start_1)
    updateSelectizeInput(session, "cmp_country_2", selected = start_2)
    for (i in 1:2) updateSelectInput(session, paste0("cmp_domain_", i), selected = "All fields")
  })
  
  country_for <- function(i) {
    c <- if (i == 1) input$cmp_country_1 else input$cmp_country_2
    if (is.null(c) || is.na(c) || !nzchar(c)) return(NULL)
    if (i == 2 && identical(c, input$cmp_country_1)) return(NULL)
    c
  }
  one_country <- function(i) {
    country <- country_for(i)
    dim <- input$cmp_dimension
    if (is.null(country) || is.null(dim)) return(cmp_data[FALSE, , drop = FALSE])
    cmp_data[cmp_data$country == country & cmp_data$dimension == dim, , drop = FALSE]
  }
  fmt <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
  journal_url <- function(id) {
    id <- as.character(id)
    ifelse(!is.na(id) & grepl("^[0-9]+$", id),
           paste0("https://openalex.org/S", id), NA_character_)
  }
  region_for <- function(country) {
    if (requireNamespace("countrycode", quietly = TRUE)) {
      r <- tryCatch(suppressWarnings(countrycode::countrycode(country,
                                                              origin = "country.name", destination = "un.regionsub.name", warn = FALSE)),
                    error = function(e) NA_character_)
      if (length(r) && !is.na(r[1]) && nzchar(r[1])) return(as.character(r[1]))
      r <- tryCatch(suppressWarnings(countrycode::countrycode(country,
                                                              origin = "country.name", destination = "continent", warn = FALSE)),
                    error = function(e) NA_character_)
      if (length(r) && !is.na(r[1]) && nzchar(r[1])) return(as.character(r[1]))
    }
    "Region unavailable"
  }
  map_name <- function(country) {
    aliases <- c("United States" = "USA", "United Kingdom" = "UK",
                 "Russian Federation" = "Russia", "South Korea" = "South Korea",
                 "Czechia" = "Czech Republic", "Türkiye" = "Turkey",
                 "Democratic Republic of the Congo" = "Democratic Republic of the Congo")
    if (country %in% names(aliases)) unname(aliases[country]) else country
  }
  output$cmp_selection_note <- renderText({
    d <- switch(input$cmp_dimension,
                situated = "Locally situated", informed = "Locally informed",
                relevant = "Locally relevant", "")
    countries <- c(country_for(1), country_for(2))
    paste0(d, " · ", paste(countries, collapse = " vs. "))})
  
  # Output of each country column 
  output$cmp_country_columns <- renderUI({
    req(input$cmp_country_1, input$cmp_dimension)
    ids <- if (is.null(country_for(2))) 1L else 1:2
    div(class = paste("country-v2-grid", if (length(ids) == 1) "country-v2-single" else ""),
        lapply(ids, function(i) {
          ctry <- country_for(i)
          div(class = "country-v2-column", key = paste0("country-", i),
              div(class = "country-v2-profile", uiOutput(paste0("cmp_profile_", i))),
              div(class = "country-v2-panel",
                  h3("Share of articles by field"),
                  #p(class = "country-v2-help", "Share of counted articles across the four domains"),
                  plotly::plotlyOutput(paste0("cmp_domain_plot_", i), height = "265px")),
              div(class = "country-v2-panel",
                  h3("Top 5 local journals"),
                  #p(class = "country-v2-help", "Most articles attributed to ", ctry, " in 2023"),
                  uiOutput(paste0("cmp_top_", i))),
              div(class = "country-v2-panel country-v2-directory",
                  h3("All local journals"),
                  div(class = "country-v2-directory-tools",
                      selectInput(paste0("cmp_domain_", i), "Filter by field",
                                  choices = c("All fields", "Social Sciences", "Physical Sciences",
                                              "Health Sciences", "Life Sciences"),
                                  selected = "All fields", width = "100%")),
                  DT::DTOutput(paste0("cmp_table_", i))))
        }))
  })
  
  for (k in 1:2) {
    local({
      i <- k
      df_for <- reactive({ one_country(i) })
      
      # Journal-level indicators and article-level totals.
      output[[paste0("cmp_profile_", i)]] <- renderUI({
        country <- country_for(i)
        req(country)
        one <- df_for()
        known <- one[!is.na(one$articles_2023), , drop = FALSE]
        total_articles <- sum(known$articles_2023)
        n_journals <- length(unique(one$OA_source_ID))
        indexed <- one$mainstream[!is.na(one$mainstream)]
        share <- if (length(indexed)) sprintf("%.1f%%", 100 * mean(indexed == 1)) else "—"
        paper_metrics <- country_paper_metrics(country, input$cmp_dimension)
        non_english <- paper_metrics$non_english
        open_access <- paper_metrics$open_access
        fields <- known[!is.na(known$domain) & known$domain != "Unknown", , drop = FALSE]
        dom <- if (nrow(fields)) {
          x <- stats::aggregate(articles_2023 ~ domain, data = fields, FUN = sum)
          x$domain[which.max(x$articles_2023)]
        } else "Not available"
        main_field_share <- if (nrow(fields) && total_articles > 0) {
          sprintf("%.1f%% of articles", 100 * max(x$articles_2023) / total_articles)
        } else "Insufficient data"
        missing_n <- sum(is.na(one$articles_2023))
        div(
          div(class = "country-v2-hero-heading",
              h2(country), span(class = "country-v2-region", paste("Region:", region_for(country)))),
          div(class = "country-v2-hero-body",
              div(class = "country-v2-kpis",
                  div(class = "country-v2-kpi", span("Distinct local journals"), strong(fmt(n_journals))),
                  div(class = "country-v2-kpi", span("Articles from 2023"), strong(fmt(total_articles))),
                  div(class = "country-v2-kpi", span("Indexed in WoS / Scopus"), strong(share)),
                  div(class = "country-v2-kpi", span("Non-English journals"), strong(non_english$pct)),
                  div(class = "country-v2-kpi", span("Open access journals"), strong(open_access$pct)),div(class = "country-v2-kpi", span("Most predominant field"), strong(class = "country-v2-kpi-field", dom), tags$small(main_field_share))),
              div(class = "country-v2-map-box", plotOutput(paste0("cmp_map_", i), height = "155px"))),
          if (missing_n > 0) p(class = "country-v2-footnote",
                               paste(fmt(missing_n), "journal–country records have an unavailable article count."))
        )
      })
      
      
      # Selected country outline's drawing
      output[[paste0("cmp_map_", i)]] <- renderPlot({
        
        country <- country_for(i)
        req(country)
        
        par(
          mar = c(0, 0, 0, 0),
          xaxs = "i",
          yaxs = "i",
          bg = "#F7FBFC"
        )
        
        if (!requireNamespace("maps", quietly = TRUE)) {
          
          plot.new()
          text(0.5, 0.5, "Install package 'maps'",
               col = "#607987", cex = 0.8)
          
        } else {
          
          geo <- tryCatch(
            maps::map(
              "world",
              regions = paste0("^", map_name(country), "(:|$)"),
              fill = TRUE,
              plot = FALSE
            ),
            error = function(e) NULL
          )
          
          if (is.null(geo) ||
              is.null(geo$x) ||
              !any(is.finite(geo$x))) {
            
            plot.new()
            text(0.5, 0.5, "Outline not available",
                 col = "#607987", cex = 0.8)
            
          } else {
            
            xr <- range(geo$x, na.rm = TRUE)
            yr <- range(geo$y, na.rm = TRUE)
            
            dx <- max(diff(xr) * 0.08, 0.1)
            dy <- max(diff(yr) * 0.08, 0.1)
            
            plot.new()
            
            plot.window(
              xlim = xr + c(-dx, dx),
              ylim = yr + c(-dy, dy),
              asp = 1
            )
            
            polygon(
              geo$x,
              geo$y,
              col = "#A8D6DA",
              border = "#247B85",
              lwd = 1
            )
            
          }
        }
        
      }, res = 96)
      
      # Distribution of counted articles across scientific domains
      output[[paste0("cmp_domain_plot_", i)]] <- plotly::renderPlotly({
        one <- df_for()
        fields <- c("Social Sciences", "Physical Sciences", "Health Sciences", "Life Sciences")
        good <- one[!is.na(one$articles_2023) & one$domain %in% fields, , drop = FALSE]
        if (!nrow(good)) return(plotly::plot_ly() |> plotly::layout(title = "No articles"))
        a <- stats::aggregate(articles_2023 ~ domain, data = good, FUN = sum)
        pct <- setNames(rep(0, length(fields)), fields)
        denominator <- sum(one$articles_2023, na.rm = TRUE)
        if (denominator > 0) pct[a$domain] <- 100 * a$articles_2023 / denominator
        chart <- data.frame(domain = factor(fields, levels = rev(fields)), percentage = as.numeric(pct[fields]))
        chart$hover <- paste0(as.character(chart$domain), ": ", sprintf("%.1f%%", chart$percentage))
        plotly::plot_ly(chart, x = ~percentage, y = ~domain,
                        type = "bar", orientation = "h", marker = list(color = "#247B85"),
                        text = ~sprintf("%.1f%%", percentage), textposition = "outside",
                        customdata = ~hover, hovertemplate = "%{customdata}<extra></extra>") |>
          plotly::layout(xaxis = list(title = "% of articles", range = c(0, 105)),
                         yaxis = list(title = ""), margin = list(l = 135, r = 47, b = 55, t = 8),
                         showlegend = FALSE) |>
          plotly::config(displaylogo = FALSE, responsive = TRUE)
      })
      
      # Five journals with the most counted articles in 2023
      output[[paste0("cmp_top_", i)]] <- renderUI({
        one <- df_for()
        valid <- one[!is.na(one$articles_2023), , drop = FALSE]
        valid <- head(valid[order(-valid$articles_2023, valid$journal_title), , drop = FALSE], 5)
        if (!nrow(valid)) return(p("No unambiguous article counts available."))
        tags$ol(class = "country-v2-top-list", lapply(seq_len(nrow(valid)), function(j) {
          url <- journal_url(valid$OA_source_ID[j])
          tags$li(
            if (!is.na(url)) tags$a(valid$journal_title[j], href = url,
                                    target = "_blank", rel = "noopener noreferrer") else span(valid$journal_title[j]),
            tags$strong(paste(fmt(valid$articles_2023[j]), "articles")))
        }))
      })
      
      # Independent domain filter to each journal directory
      output[[paste0("cmp_table_", i)]] <- DT::renderDT({
        one <- df_for()
        domain_filter <- input[[paste0("cmp_domain_", i)]]
        if (!is.null(domain_filter) && domain_filter != "All fields") {
          dom <- ifelse(is.na(one$domain) | !nzchar(one$domain), "Unknown", one$domain)
          one <- one[dom == domain_filter, , drop = FALSE]
        }
        one <- one[order(-one$articles_2023, one$journal_title, na.last = TRUE), , drop = FALSE]
        links <- vapply(seq_len(nrow(one)), function(j) {
          label <- htmltools::htmlEscape(as.character(one$journal_title[j]))
          link <- journal_url(one$OA_source_ID[j])
          if (is.na(link)) return(as.character(label))
          paste0('<a href="', link, '" target="_blank" rel="noopener noreferrer">',
                 label, '</a>')
        }, character(1))
        items <- data.frame(
          Journal = links,
          Articles = ifelse(is.na(one$articles_2023), NA, one$articles_2023),
          Domain = htmltools::htmlEscape(ifelse(is.na(one$domain), "Unknown", one$domain)),
          Indexing = ifelse(is.na(one$mainstream), "Unknown",
                            ifelse(one$mainstream == 1, "Mainstream", "Non-mainstream")),
          check.names = FALSE)
        DT::datatable(items, rownames = FALSE, escape = FALSE,
                      options = list(pageLength = 8, lengthMenu = c(8, 15, 30),
                                     scrollX = TRUE, order = list(list(1, "desc")),
                                     language = list(emptyTable = "No journals match this field"),
                                     autoWidth = FALSE,
                                     columnDefs = list(
                                       list(width = "48%", targets = 0),
                                       list(width = "13%", targets = 1),
                                       list(width = "19%", targets = 2),
                                       list(width = "20%", targets = 3)
                                     )),
                      class = "stripe hover compact")
      }, server = TRUE)
    })
  }
}
