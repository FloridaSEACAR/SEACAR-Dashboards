ui <- tagList(
  # Pseudo-navbar
  tags$div(
    class = "pseudo-navbar",
    tags$div(
      class = "pseudo-navbar-left",
      tags$a(
        href = "https://floridaseacar.github.io/",
        target = "_blank",
        class = "brand",
        
        tags$img(
          src = "https://floridaseacar.github.io/images/logo-dep-color-small.png",
          class = "logo"
        ),
        
        tags$div(
          class = "brand-text",
          tags$span(class = "title", "Florida SEACAR"),
          tags$br(),
          tags$span(class = "subtitle", "Continuous WQ Dashboard")
        )
      )
    ),
    tags$div(
      class = "pseudo-navbar-right",
      tags$a(actionButton("feedbackButton", "Feedback", icon("plus"), class = "btn btn-primary", style = "background-color:#53B7E8;"),
             href = "mailto:SEACAR@FloridaDEP.gov?subject=Feedback for SEACAR Continuous WQ Dashboard", style = "padding-right:20px;"),
      tags$a(
        href = "https://github.com/FloridaSEACAR",
        target = "_blank",
        
        tags$img(
          src = "https://floridaseacar.github.io/images/GitHub_Invertocat_Light.png",
          class = "icon"
        )
      )
    )
  ),
  fluidPage(
    title = "SEACAR Continuous WQ Dashboard",
    tags$style(
      HTML(
        "
          .pseudo-navbar {
            display: flex;
            justify-content: space-between;
            align-items: center;
            background-color: #045273;
            padding: 8px 16px;
            color: white;
            margin-bottom:20px;
          }
          
          .pseudo-navbar .brand {
            display: flex;
            align-items: center;
            text-decoration: none;
            color: white;
          }
          
          .pseudo-navbar .logo {
            height: 55px;
            margin-right: 10px;
          }
          
          .brand-text .title {
            font-size: 18px;
            font-weight: 500;
          }
          
          .brand-text .subtitle {
            font-size: 12px;
            color: #C8EAFB;
            font-weight: 200;
          }
          
          .pseudo-navbar .icon {
            height: 30px;
            width: 30px;
          }
          
          .pseudo-navbar a:hover {
            opacity: 0.85;
          }
        "
      )
    ),
    useShinyjs(),
    tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "www/style.css")),
    # tags$head(includeHTML("www/google-analytics.html")),
    fluidRow(
      column(4,
             leafletOutput("map")),
      column(8,
             plotOutput("gantt_plot", height = "500px")),
    ),
    fluidRow(
      column(5,
             checkboxGroupInput("habitat", 
                                label = "Toggle species habitat sampling",
                                choiceValues = habs,
                                choiceNames = c("Submerged Aquatic Vegetation","Nekton",
                                                "Coral/Coral Reef","Oyster/Oyster Reef",
                                                "Coastal Wetlands"),
                                selected = NULL, inline = TRUE)
      )
    ),
    fluidRow(
      column(4,
             wellPanel(
               selectInput(inputId = "entitySelect",
                           label = "Select Entity to view",
                           choices = entities,
                           selected = "All"),
               checkboxGroupInput(inputId = "activeSelect",
                                  label = "View Historical or Active sites",
                                  choices = c("Active","Historical"),
                                  selected = c("Active","Historical")),
               shinyjs::hidden(
                 textOutput("activeSelectText"))
             )
             
      ),
      column(8,
             shinyjs::hidden(
               wellPanel(id="hide_text",
                         htmlOutput("skt_text")
               ))
      )
    ),
    
    fluidRow(
      column(12,
             DT::DTOutput("entity_overview_table")),
    ),
    
    fluidRow(
      column(3),
      column(6,
             wellPanel(
               htmlOutput("funding")
             )
             ,
             # wellPanel(
             #   htmlOutput("refs")
             # )
             ),
      column(3)
      
    )
  )  
)
