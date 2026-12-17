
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
        
        p(
          'The visualizations and data presented here are part of the article ',
          
          a('"Presence and visibility of local journals in international scientific databases"',
            href = 'https://doi.org/10.1007/s11192-026-05810-y',
            target = "_blank"),
          
          ' published in Scientometrics by Di Césare & Robinson-García (2026). 
            This dashboard was developed within the project 
            Scientific Teams and InequaliTies: Collaboration and Heterogeneity in Science (',
          
          a('STITCH - PID2024-155412OB-I00)',
            href = 'https://uchass-ugr.github.io/stitch/',
            target = "_blank"),
          
          ' , funded by MICIU/AEI/10.13039/501100011033 and by ERDF/EU.'
        )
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
          
          h3(tags$a('Victoria Di Césare', href='https://vdicesare.com', target='_blank', rel='noopener noreferrer')),
          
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
          
          h3(tags$a('Ángela Gutiérrez-Paniza', href='https://uchass.ugr.es/miembro/angela-gutierrez-paniza/', target='_blank', rel='noopener noreferrer')),
          
          p(
            class = 'about-author-description',
            'Ángela Gutiérrez Paniza is a research assistant at the University of Granada (U-CHASS). She holds a degree in Information Management and Digital Content from Universidad Carlos III de Madrid. Her work focuses on supporting interdisciplinary research projects and the dissemination of scientific knowledge.'
          )
        )
      )
    )
  )
}
