# Landing page introducing the study and dashboard navigation

inicio_panel <- function() {
  bslib::nav_panel('Start page',value='home',
                   div(class='home-page',
                       tags$section(class='home-hero',
                                    div(class='home-eyebrow','Based on the article by Di Césare & Robinson-García (2026)'),
                                    h1('Local Journals Explorer'),
                                    p(class='home-lead','Locality is addressed from the perspective of three complementary dimensions: Territory, Producers, and Recipients.'),
                                    p(class='home-hero-secondary','By measuring each dimension through their own operational approach, we capture what we call the locally situated, informed, and relevant journals.')),
                       tags$section(class='home-section',
                                    div(class='home-section-heading',h2('Our local research framework')),
                                    div(class='home-definition-grid',
                                        div(class='home-definition',span(class='home-definition-label','TERRITORY'),h3('Locally situated journals'),p("Identified through the presence of place names (toponyms) in their articles' titles.")),
                                        div(class='home-definition',span(class='home-definition-label','PRODUCERS'),h3('Locally informed journals'),p('Identified through the geographically concentrated references their articles list.')),
                                        div(class='home-definition',span(class='home-definition-label','RECIPIENTS'),h3('Locally relevant journals'),p('Identified through the geographically concentrated citations their articles receive.')))),
                       tags$section(class='home-section',
                                    div(class='home-section-heading',h2('Main results of our research')),
                                    p('Local journals circulate primarily outside the mainstream, in knowledge circuits that are particularly important for the Global South.'),
                                    p('Regardless of their field, language, or access type, most local journals are poorly represented in the mainstream (meaning Web of Science and Scopus).'),
                                    p('Countries publishing in non-English and open access local journals do not follow clear patterns when examined from different locality perspectives.'),
                                    p('Latin America’s limited mainstream presence is more consistently associated with local journals.'),
                                    div(class='home-method-note',tags$strong('Full article: '),tags$a('Read "Presence and visibility of local journals in international scientific databases" published in Scientometrics by Di Césare & Robinson-García (2026).',href='https://doi.org/10.1007/s11192-026-05810-y',target='_blank',rel='noopener noreferrer')))))
                       }
