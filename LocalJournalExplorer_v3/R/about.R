
# About page introducing the dashboard and its authors

about_panel <- function() {
  
  bslib::nav_panel(
    'About',
    value = 'about',
    
    div(
      class = 'about-page',
      
      # General description
      tags$section(
        class = 'about-intro',
        
        h2('About'),
        
        p('')
      ),
      
      # Authors
      tags$section(
        class = 'about-authors-grid',
        
        # First author
        div(
          class = 'about-author-card',
          
          tags$img(
            src = 'images/vdc.jpg',
            class = 'about-author-photo',
            alt = 'VDC'
          ),
          
          h3('Victoria Di Césare'),
          
          p(
            class = 'about-author-description',
            'Victoria Di Césare is a PhD student in Social Sciences at the University of Granada. Her ongoing doctoral thesis focuses on the theoretical and empirical study of local research. She is currently supported by a FPI grant from the Spanish Ministry of Science (Ref: PRE2021-097022).'
          )
        ),
        
        # Second author
        div(
          class = 'about-author-card',
          
          tags$img(
            src = 'images/agp.png?v=2',
            class = 'about-author-photo',
            alt = 'AGP'
          ),
          
          h3('Ángela Gutiérrez-Paniza'),
          
          p(
            class = 'about-author-description',
            'Ángela Gutiérrez Paniza is a research assistant at the University of Granada (U-CHASS). She holds a degree in Information Management and Digital Content from Universidad Carlos III de Madrid. Her work focuses on supporting interdisciplinary research projects and the dissemination of scientific knowledge.'
          )
        )
      )
    )
  )
}
