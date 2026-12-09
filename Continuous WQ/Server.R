server <- function(input, output, session){
  
  e <- reactive({input$entitySelect})
  
  active <- reactive({input$activeSelect})
  
  type <- reactive({if(e()=="All"){"All"}else{"Entity"}})
  
  stations <- reactive({
    if(e()!="All"){
      unique(display_long_table(e(), activeStatus=active())$ProgramLocationID)
    }
  })
  
  params <- reactive({
    if(e()!="All"){
      display_long_table(e(), activeStatus=active()) %>% 
        filter(ProgramLocationID==input$stationSelect,
               SufficientData==TRUE) %>% 
        pull(Parameter)
    }
  })
  
  output$map <- renderLeaflet({
    leaflet_map %>%
      hideGroup(habs)
  })
  
  output$gantt_plot <- renderPlot(plot_gantt(type=type(), ent=e(),
                                             activeStatus=active()))
  
  output$entity_overview_table <- DT::renderDT({
    
    data <- setDT(display_table(e(), activeStatus=active()))
    
    DT::datatable(
      data,
      escape = FALSE,
      selection = "none",
      rownames = FALSE,
      style = "bootstrap",
      class = "table-bordered table-condensed",
      options = list(
        paging=TRUE,
        pageLength=nrow(data),
        autoWidth = TRUE
      ))
  })
  
  observeEvent(input$select_button, {
    param <- strsplit(input$select_button, "_")[[1]][[2]]
    plid <- strsplit(input$select_button, "_")[[1]][[3]]
    # Exception for station names that contain "_" within their names (1 prog)
    if(plid=="FKNMS"){
      plid <- paste0("FKNMS",strsplit(input$select_button, "FKNMS")[[1]][2])
    }
    
    table_data <- skt_combined[ParameterName==param & ProgramLocationID==plid, ] %>% 
      mutate(`Period of Record` = paste0(EarliestYear, " - ", LatestYear),
             Median = round(Median, 2),
             tau = round(tau, 3),
             SenIntercept = round(SenIntercept, 2),
             SenSlope = round(SenSlope, 2),
             p = round(p, 4),
             `No. of Samples` = N_Data,
             `No. Years with Data` = N_Years,
             `Trend Status` = apply_trend_icons(TrendIcon, TrendText)) %>%
      select(ProgramLocationID, `Trend Status`, `No. of Samples`, `No. Years with Data`, `Period of Record`, Median, tau, SenIntercept, SenSlope, p)
    
    showModal(modalDialog(
      title = paste0(
        "Seasonal Kendall-Tau trend analysis for ", param, " - ", plid),
      # Plot loc
      renderPlot(plot_cont(plid = plid, param = param)),
      tags$div(tags$p(FigCaps[ParameterName==param, FigureCaptions], 
                      style = "color: #6c757d; text-align: left; font-size: 1.3rem; line-height: 1.1; font-weight:bold;")),
      DT::renderDT(DT::datatable(
        data = table_data,
        escape = FALSE,
        selection = "none",
        rownames = FALSE,
        style = "bootstrap",
        class = "table-condensed",
        options = list(
          autoWidth = TRUE,
          columnDefs = list(list(className = 'dt-center', targets = "_all"))
        )
      )),
      easyClose = TRUE,
      size="l"))
    
  })
  
  output$skt_text <- renderUI({
    HTML(explanatory_text)
  })
  
  output$funding <- renderUI({
    HTML(funding_text)
  })
  
  output$refs <- renderUI({
    HTML(references)
  })
  
  activeChoices <- reactive({
    unique(display_table(e(), activeStatus=c("Active","Historical"))$Status)
  })
  
  
  observeEvent(input$entitySelect, {
    updateCheckboxGroupInput(session = session,
                             inputId = "activeSelect",
                             choices = activeChoices(),
                             selected = activeChoices())
  })
  
  output$activeSelectText <- renderText(active())
  
  observe({
    if(e()=="All"){
      
      active_groups <- character()
      inactive_groups <- c(entities_plus,"All_Active","All_Historical")
      remove <- character()
      
      if("Active" %in% active()){
        active_groups <- c(active_groups, "All_Active")
        remove <- c(remove,"All_Active")
      }
      
      if("Historical" %in% active()){
        active_groups <- c(active_groups, "All_Historical")
        remove <- c(remove,"All_Historical")
      }
      
      if(length(active_groups) > 0){
        leafletProxy("map") %>% showGroup(active_groups)
      }
      
      if(length(inactive_groups) > 0){
        leafletProxy("map") %>% hideGroup(inactive_groups[!inactive_groups %in% remove])
      }
      
      shinyjs::hideElement(id="hide_text")
      shinyjs::showElement(id="activeSelect")
    } else {
      
      active_groups <- character()
      inactive_groups <- entities_plus
      
      if("Active" %in% active()){
        active_groups <- c(active_groups, paste0(e(), "_by_entity_Active"))
        inactive_groups <- setdiff(inactive_groups, paste0(e(), "_by_entity_Active"))
      }
      
      if("Historical" %in% active()){
        active_groups <- c(active_groups, paste0(e(), "_by_entity_Historical"))
        inactive_groups <- setdiff(inactive_groups, paste0(e(), "_by_entity_Historical"))
      }
      
      if(length(active_groups) > 0){
        leafletProxy("map") %>% showGroup(active_groups) %>% 
          hideGroup(c("All_Historical","All_Active"))
      }
      
      if(length(inactive_groups) > 0){
        leafletProxy("map") %>% hideGroup(inactive_groups) %>% 
          hideGroup(c("All_Historical","All_Active"))
      }
      
      shinyjs::showElement(id="hide_text")
      shinyjs::showElement(id="activeSelect")
    }
  })
  
  observe({
    leafletProxy("map") %>%
      showGroup(input$habitat) %>%
      hideGroup(habs[!habs %in% input$habitat])
  })
}