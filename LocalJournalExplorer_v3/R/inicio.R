# Landing page introducing the study and dashboard navigation

inicio_panel <- function() {
  bslib::nav_panel('Home',value='home',
                   div(class='home-page',
                       tags$section(class='home-hero',
                                    div(class='home-eyebrow','Based on the article "Presence and visibility of local journals in international scientific databases" by Di Césare & Robinson-García (2026)'),
                                    h1('Local Journals Explorer'),
                                    #p(class='home-lead','Locality is addressed from the perspective of three complementary dimensions: Territory, Producers, and Recipients.'),
                                    p(class='home-hero-secondary','Mainstream databases present significant language, geographical, disciplinary, and thematic biases, particularly against research addressing local needs. Evaluation policies framed around mainstream-based indicators tend to reproduce these biases and, consequently, 
                                      underestimate local research. We address this issue empirically by merging four databases and conducting a large-scale analysis of local journals across mainstream (WOS and Scopus) and non-mainstream (OpenAlex and DOAJ) knowledge circuits. We aim to (1) determine the representation of local journals in the four databases, 
                                      (2) assess the visibility of the fields and countries publishing in them, and (3) examine their non-English and open access features. To achieve our goals, we built a dataset of more than 75,000 OpenAlex journals, which are enriched with WOS, Scopus, and DOAJ variables and characterised as local or global according to our 
                                      local research framework. Therefore, in this research locality is addressed from the perspective of three complementary dimensions: Territory, Producers, and Recipients. By measuring each dimension through their own operational approach, we capture what we call the locally situated, informed, and relevant journals, which 
                                      can be explored in this interactive dashboard.')),
                       tags$section(class='home-section',
                                    div(class='home-section-heading',h2('Our local research framework')),
                                    div(class='home-definition-grid',
                                        div(class='home-definition',span(class='home-definition-label','TERRITORY'),h3('Locally situated journals'),p("Identified through the presence of place names (toponyms) in their articles' titles.")),
                                        div(class='home-definition',span(class='home-definition-label','PRODUCERS'),h3('Locally informed journals'),p('Identified through the geographically concentrated references their articles list.')),
                                        div(class='home-definition',span(class='home-definition-label','RECIPIENTS'),h3('Locally relevant journals'),p('Identified through the geographically concentrated citations their articles receive.')))),
                       tags$section(class='home-section',
                                    div(class='home-section-heading',h2('Main results of our research')),
                                    tags$ul(
                                      class = 'home-results-list',
                                      
                                      tags$li('Local journals circulate primarily outside the mainstream, in knowledge circuits that are particularly important for the Global South.'),
                                      
                                      tags$li('Regardless of their field, language, or access type, most local journals are poorly represented in the mainstream (meaning Web of Science and Scopus).'),
                                      
                                      tags$li('Countries publishing in non-English and open access local journals do not follow clear patterns when examined from different locality perspectives.'),
                                      
                                      tags$li('Latin America’s limited mainstream presence is more consistently associated with local journals.'),
                                      
                                      tags$li('From a policy perspective, local research should not be discussed and evaluated solely from the content covered by WOS and Scopus.')
                                    ))))
}
