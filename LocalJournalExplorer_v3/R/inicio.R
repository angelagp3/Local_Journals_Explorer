
# Landing page introducing the study and dashboard navigation

inicio_panel <- function() {
  bslib::nav_panel('Start here',value='home',
                   div(class='home-page',
                       tags$section(class='home-hero',
                                    div(class='home-eyebrow','Di Césare & Robinson-García · Scientometrics (2026)'),
                                    h1('Exploring local journals'),
                                    p(class='home-lead','Three dimensions of locality and the original interactive figures from the published study.'),
                                    p(class='home-hero-secondary','Explore the original published figures in the three locality dimensions, or use Country comparison to investigate reconstructed journal-country data for 2023.')),
                       tags$section(class='home-section',
                                    div(class='home-section-heading',div(class='home-section-kicker','THE CONCEPTUAL FRAMEWORK'),h2('Three complementary definitions')),
                                    div(class='home-definition-grid',
                                        div(class='home-definition',span(class='home-definition-label','TERRITORY'),h3('Locally situated'),p('Geographical place names in article titles. Original Figures 3–5.')),
                                        div(class='home-definition',span(class='home-definition-label','PRODUCERS'),h3('Locally informed'),p('Geographically concentrated references. Original Figures 6–8.')),
                                        div(class='home-definition',span(class='home-definition-label','RECIPIENTS'),h3('Locally relevant'),p('Geographically concentrated received citations. Original Figures 9–11.')))),
                       tags$section(class='home-section',
                                    div(class='home-section-heading',div(class='home-section-kicker','HOW TO READ THIS VERSION'),h2('Published results and geographical filters')),
                                    p('The original figure views use paper_2_results.RData, preserving the published charts and colours.'),
                                    p('The country selection controls the maps; the regional selection controls the published regional comparisons. Country selection does not filter Mainstream or Non-English & Open Access.'),
                                    p('The original regional medians and percentage-point changes are preserved when filtering by continent.'),
                                    p('Country comparison is an additional exploratory analysis based on reconstructed journal-level data; its estimates are not the published figure values.'),
                                    div(class='home-method-note',tags$strong('Important: '),
                                        'Mainstream means indexed in WoS or Scopus, not higher research quality. References associated with a country are not equivalent to articles published by that country.')),
                       tags$footer(class='home-footer',
                                   strong('Source article'),p('Presence and visibility of local journals in international scientific databases (2026).'),
                                   tags$a('Read the published methodology',href='https://doi.org/10.1007/s11192-026-05810-y',target='_blank',rel='noopener noreferrer'))))
}
