library(data.table)
library(dplyr)
library(stringr)
library(leaflet)
library(leaflet.providers)
library(rstudioapi)
library(shiny)
library(tidyr)
library(ggplot2)
library(DT)
library(forcats)
library(lubridate)
library(shinyjs)

carto_key <- Sys.getenv("carto_key")

seacar_sp_palette <- c("#005396","#0088B1","#00ADAE","#65CCB3","#AEE4C1",
                       "#FDEBA8","#F8CD6D","#F5A800","#F17B00")

habs <- c("SAV", "NEKTON", "CORAL", "OYSTER", "CW")
# Set habitat palette using unique SP palette
hab_pal <- colorFactor(seacar_sp_palette, habs)

# Entities to highlight
highlights <- c("Aquatic Preserve Continuous Water Quality Program", 
                "National Estuarine Research Reserve SWMP")

entities <- c("All",highlights,
              "National Water Information System",
              "Water Temperature on Coral Reefs in the Florida Keys",
              "AOML South Florida Program Moored Instrument Array",
              "FKNMS Seagrass Monitoring Project",
              "FDEP Bureau of Survey and Mapping Continuous WQ Program",
              "National Data Buoy Center",
              "St. Johns River Water Management District Continuous WQ Programs",
              "USGS Coral Reef Ecosystem Studies (CREST) Project",
              "Pensacola Bay WQ Monitoring Program",
              "Continuous Bottom Temperature Measurements along the Florida Reef Tract")

# use the following lines to load objects created in process_data.R
files_to_load <- c("df_gaps", "df_gaps_by_entity", "map_df",
                   "table_display", "table_display_by_entity", "pal",
                   "species_sample_locations_pt", "publish_date", 
                   "skt_combined", "YM_combined", "FigCaps", "cont_param_df")

for(file in files_to_load){
  eval(call("<-", as.name(file), readRDS(paste0("rds/",file,".rds"))))
}

explanatory_text <- paste(
  "<b>Seasonal Kendall-Tau</b> analysis has been used to test for significant 
  trends in each Water Quality parameter where applicable.",
  
  "To view a graphical plot of a parameter over time, choose a <b>Station ID</b> and 
  then click on a <b>Parameter</b> of interest.",
  
  "<i>Indicators must have at least 5 years of data to be included in the analysis.</i>",
  
  sep="<br><br>"
)

addResourcePath(prefix="www", directoryPath = "www")

funding_text <- paste(
  "<b>Funding Acknowledgement</b>",
  
  "SEACAR is funded, in part, through a grant agreement from the 
  Florida Department of Environmental Protection, Florida Coastal Management 
  Program, by a grant provided by the Office for Coastal Management 
  under the <a href='https://coast.noaa.gov/czm/act/' target='_blank'>
  Coastal Zone Management Act of 1972</a>, as amended, 
  National Oceanic and Atmospheric Administration. 
  The views, statements, findings, conclusions, and recommendations expressed 
  herein are those of the author(s) and do not necessarily reflect the views 
  of the State of Florida, NOAA or any of their subagencies.",
  
  tags$div(
    tags$img(
      src = "www/dep-logos.png",
      alt = "Funding logos",
      height = "100",
      width = "290"
    ),style="text-align:center;"
  ),
  
  tags$div(paste0("Published: ", publish_date), style="text-align:center;"),
  
  sep="<br><br>"
)

references <- paste(
  tags$div(
    HTML("<b>References</b>"),
    style="text-align:center;"
  ),
  
  tags$p(
    class="hangingindent",
    HTML("
    Radabaugh KR, Moyer RP, Geiger SP, editors. 2019. 
    Oyster integrated mapping and monitoring program report for the state of Florida. 
    St. Petersburg, FL: Fish and Wildlife Research Institute, 
    Florida Fish and Wildlife Conservation Commission. FWRI Technical Report 22.
    ")
  ),
  
  tags$p(
    class="hangingindent",
    HTML("
    Radabaugh, Kara R., Christina E. Powell, and Ryan P. Moyer (eds.). 2017. 
    Coastal Habitat Integrated Mapping and Monitoring Program Report for the State of Florida. 
    Florida Fish and Wildlife Conservation Commission, Fish and Wildlife Research Institute Technical Report No. 21.
    ")
  ),
  
  sep = "<br><br>"
)

# Function to apply trend icons
apply_trend_icons <- function(trendIcon, text){
  if(trendIcon==2){
    icon <- "insuff-data.png"
  } else if(trendIcon==3){
    icon <- "no-analysis-medium-icon.png"
  } else if(trendIcon==1){
    icon <- "increase-medium-icon.png"
  } else if(trendIcon==-1){
    icon <- "decrease-medium-icon.png"
  } else if(trendIcon==0){
    icon <- "no-trend-medium-icon.png"
  } else {
    icon <- "no-analysis-medium-icon.png"
  }
  icon_loc <- paste0("trendarrows/", icon)
  # tags$img(src = icon_loc, alt = text)
  paste0(
    '<img src = "', icon_loc, '" height = "30px" width = "30px" alt = "', text, '">'
  )
}

# SEACAR Plot theme
plot_theme <- theme_bw() +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill="#FFFFFF"),
        text=element_text(family="Arial"),
        plot.title=element_text(hjust=0.5, size=12, color="#314963"),
        plot.subtitle=element_text(hjust=0.5, size=10, color="#314963"),
        legend.title=element_text(size=14),
        legend.text = element_text(size=12, hjust=0),
        axis.title.x = element_text(size=12, margin = margin(t = 5, r = 0,
                                                             b = 10, l = 0)),
        axis.title.y = element_text(size=12, margin = margin(t = 0, r = 10,
                                                             b = 0, l = 0)),
        axis.text=element_text(size=11),
        axis.text.x=element_text(angle = -45, hjust = 0))

# Custom SEACAR palette
seacar_palette <- c(
  "#964059",
  "#E05E7B",
  "#E98C86",
  "#F1B8AB",
  "#F8CAAA",
  "#F8E6B9",
  "#FEEEE1",
  "#DAE9DA",
  "#8BE4C2",
  "#7EE7E8",
  "#8FD0EC",
  "#6FA1DD",
  "#889BD1",
  "#8F83D3",
  "#6B59AB"
)

## Functions for use within Shiny
# Variable table display
display_table <- function(entity,activeStatus){
  if(entity=="All"){
    table_display %>% filter(Status %in% activeStatus) %>% ungroup() %>%
      select(-c(link2)) %>%
      select(Entity, NumStations, Data_N, Status, dateRange, IncludedParams) %>%
      rename(Parameters = IncludedParams,
             "Number of Stations" = NumStations,
             "Number of Observations" = Data_N,
             "Period of Record" = dateRange)
  } else {
    table_display_by_entity %>% filter(Entity==entity,
                                       Status %in% activeStatus) %>%
      ungroup() %>% select(-Entity) %>%
      group_by(ProgramLocationID, ProgramNameLink, Status) %>%
      summarise(
        dateRange = paste0(min(minYear), " - ", max(maxYear)),
        "Parameters (Number of Years)" = paste(sort(unique(Button),
                                                    decreasing=FALSE), 
                                               collapse=", "),
        .groups = "keep") %>%
      rename("Program Name" = ProgramNameLink,
             "Station ID" = ProgramLocationID,
             "Period of Record" = dateRange) %>%
      select("Program Name", "Station ID", Status, "Period of Record", 
             "Parameters (Number of Years)") %>%
      arrange(`Program Name`)
  }
}

display_long_table <- function(entity, activeStatus){
  table_display_by_entity %>% filter(Entity==entity,
                                     Status %in% activeStatus) %>% 
    ungroup() %>% select(-c(Entity, ProgramName, link)) %>%
    rename(ProgramName = ProgramNameLink) %>%
    select(ProgramName, ProgramLocationID, Data_N, Status, Parameter, SufficientData)
}

# Ensure proper order of Entity display
df_gaps$Entity <- fct_rev(factor(df_gaps$Entity))

# Function to serve gannt plots
plot_gantt <- function(type, ent="Aquatic Preserve Continuous Water Quality Program",
                       activeStatus = "Active"){
  if(type=="All"){
    if(length(activeStatus)>0){
      df_gaps <- df_gaps %>% filter(Status %in% activeStatus)
    }
    min_year <- min(df_gaps$startYear)
    max_year <- max(df_gaps$endYear)
    
    plot <- ggplot(df_gaps, 
                   aes(x=startYear, xend=endYear, y=Entity, yend=Entity)) +
      geom_segment(linewidth=4, colour=pal(df_gaps$Entity)) +
      labs(title="Years of data for each Entity",
           x="Years",
           y="Entity") + 
      scale_x_continuous(limits=c(min_year, max_year),
                         breaks=seq(max_year, min_year, -2)) +
      plot_theme + 
      theme(panel.background = element_rect(fill="gray97"),
            plot.margin = margin(0, 0, 0, 0, "pt"))  
    
  } else if(type=="Entity"){
    if(length(activeStatus)>0){
      # Filter by entity
      # Shorten APCWQ and NERR SWMP for display in Gantt plot
      pal_df <- df_gaps_by_entity %>% 
        arrange(Entity, ProgramName) %>%
        filter(Entity==ent) %>%
        mutate(ProgramName = str_replace_all(ProgramName, c(
          "Aquatic Preserves Continuous Water Quality Monitoring" = "APCWQ",
          "Aquatic Preserve Continuous Water Quality Monitoring" = "APCWQ",
          "National Estuarine Research Reserve System-Wide Monitoring Program" = "NERR SWMP")))
      
      # Filter further by Status
      # filtered_df and pal_df separate to keep palette intact
      # Active_locs ensures that data gaps are shown for locations which are active but have gaps in coverage
      if("Active" %in% activeStatus){
        active_locs <- pal_df[Status %in% activeStatus, unique(ProgramLocationID)]
        filtered_df <- pal_df %>% filter(ProgramLocationID %in% active_locs)
      } else {
        active_locs <- pal_df[Status=="Active", unique(ProgramLocationID)]
        filtered_df <- pal_df %>% filter(!ProgramLocationID %in% active_locs)
      }
      
      # Allows color palette to display for unique programs in APCWQ and NERR SWMP
      # Set secondary color palette (by Program instead of Entity)
      pal2 <- colorFactor(seacar_palette, unique(pal_df$ProgramName))
      
      if(ent %in% highlights){
        program_pal <- pal2(unique(filtered_df$ProgramName))
      } else {
        program_pal <- pal(unique(filtered_df$Entity))
      }
      
      names(program_pal) <- unique(filtered_df$ProgramName)
      
      filtered_df$ProgramName <- factor(filtered_df$ProgramName)
      
      # Add buffer to sites with 1 year of data, allowing them to show on timeline
      filtered_df <- filtered_df %>% mutate(
        startYear = ifelse(startYear==endYear, startYear-0.25, startYear),
        endYear = ifelse(endYear==startYear, endYear+0.25, endYear)
      )
      
      min_year <- floor(min(filtered_df$startYear))
      max_year <- ceiling(max(filtered_df$endYear))
      
      plot <- ggplot(filtered_df,
                     aes(x=startYear, xend=endYear, 
                         y=ProgramLocationID, yend=ProgramLocationID)) +
        geom_segment(linewidth=4, aes(color=filtered_df$ProgramName)) +
        labs(title=paste0(ent, " - Years of data for each Station"),
             x="Years",
             y="ProgramLocationID",
             color="Program") +
        scale_y_discrete(limits = unique(filtered_df$ProgramLocationID)) +
        scale_color_manual(values = program_pal,
                           breaks = names(program_pal)) +
        scale_x_continuous(limits=c(min_year, max_year),
                           breaks=seq(max_year, min_year, -2)) +
        plot_theme + 
        theme(panel.background = element_rect(fill="gray97"),
              plot.margin = margin(0, 0, 0, 0, "pt"),
              axis.text.y = element_text(size = 9))
    }
  }
  return(plot)
}

# Create leaflet map
# Create map object to load in shiny app
leaflet_map <- leaflet(map_df) %>%
  # addProviderTiles(
  #   providers$CartoDB.PositronNoLabels,
  #   group = "Positron by CartoDB"
  # ) %>%
  addTiles(
    urlTemplate = paste0("https://basemaps.cartocdn.com/rastertiles/light_nolabels/{z}/{x}/{y}.png?key=", carto_key),
    attribution = '&copy; <a href="https://openstreetmap.org">OpenStreetMap</a> contributors &copy; <a href="https://carto.com">CARTO</a>',
    group = "Positron by CartoDB"
  )

ents <- unique(map_df$Entity)

for(e in ents){
  filtered_data <- map_df[Entity==e, ]
  for(stat in unique(filtered_data$Status)){
    leaflet_map <- leaflet_map %>%
      addCircleMarkers(data = filtered_data[Status==stat, ], 
                       lat=~Lat, lng=~Lon, fillColor=~pal(Entity),
                       weight=0.5, radius=~rad,
                       fillOpacity=0.4, opacity=0.4, color="black",
                       popup = ~popup,
                       label = ~label,
                       group = paste0("All_",stat))
  }
  
  pal2 <- colorFactor(seacar_palette, unique(filtered_data$ProgramName))
  program_pal <- pal2(unique(filtered_data$ProgramName))
  names(program_pal) <- unique(filtered_data$ProgramName)
  
  if(e %in% highlights){
    # Active vs. Historical
    for(stat in unique(filtered_data$Status)){
      stat_data <- filtered_data[Entity %in% highlights & Status==stat, ]
      
      leaflet_map <- leaflet_map %>%
        addCircleMarkers(data = stat_data,
                         lat=~Lat, lng=~Lon, fillColor=~pal2(ProgramName),
                         weight=0.5, radius=~rad, 
                         fillOpacity=0.6, opacity=0.6, color="black",
                         popup = ~popup,
                         label = ~label, 
                         group=paste0(e, "_by_entity","_",stat))
    }
    
  } else if(!e %in% highlights){
    # Active vs. Historical
    for(stat in unique(filtered_data$Status)){
      stat_data <- filtered_data[!Entity %in% highlights & Status==stat, ]
      
      leaflet_map <- leaflet_map %>%
        addCircleMarkers(data = stat_data,
                         lat=~Lat, lng=~Lon, fillColor=~pal(Entity),
                         weight=0.5, radius=~rad, 
                         fillOpacity=0.6, opacity=0.6, color="black",
                         popup = ~popup,
                         label = ~label, 
                         group=paste0(e, "_by_entity","_",stat))
    }
  }
}

for(hab in habs){
  data <- species_sample_locations_pt %>% filter(habitat==hab)
  leaflet_map <- leaflet_map %>% addCircleMarkers(
    data=data,
    lng = ~OriginalLongitude, lat = ~OriginalLatitude,
    fillColor = hab_pal(hab), rad = 2.5,
    weight=0.6, fillOpacity=0.6, group=hab, color="black",
    opacity = 0.4, popup = data$popup, label = hab)
}

# Adds the control option in map to control layers
# Comment out to remove, layers are manipulated in-line within the Shiny app

# leaflet_map <- leaflet_map %>%
#   addLayersControl(baseGroups = c("Positron by CartoDB"),
#                    overlayGroups = c("All_Historical","All_Active",
#                                      paste0(entities[entities!="All"], "_by_entity_Active"),
#                                      paste0(entities[entities!="All"], "_by_entity_Historical"),
#                                      habs),
#                    options = layersControlOptions(collapsed=TRUE))

# Function to plot continuous plots
plot_cont <- function(plid, param){
  # Parameter names to lowercase, except for "pH" and "Secchi depth"
  parameter_lower <- ifelse(param=="pH", param, str_to_lower(param))
  
  # Defining labels for y-axis
  unit <- cont_param_df[ParameterName==param, ParameterUnits]
  y_labels <- ifelse(param=="pH", paste0("Monthly average ", parameter_lower), 
                     paste0("Monthly average ", parameter_lower, " (", unit, ")"))
  
  skt_stats <- skt_combined %>% 
    filter(ProgramLocationID==plid, ParameterName==param)
  # Exception for when multiple results are return (AP & NERR), select 1st val
  if(nrow(skt_stats>2)){
    skt_stats <- skt_stats[1]
  }
  
  plot_data <- YM_combined %>% 
    filter(ProgramLocationID==plid, ParameterName==param) %>%
    mutate(label = paste0(ProgramLocationID, " - ", stringr::str_to_title(RelativeDepth)))
  
  cont_plot_data <- plot_data %>% 
    merge(skt_stats %>% select(c("p","ProgramID","ProgramLocationID","ParameterName",
                                 "ManagedAreaName", "SufficientData", "TrendText", 
                                 "start_x", "start_y", "end_x", "end_y"))) %>%
    as.data.table()
  
  cont_plot_data[SufficientData==TRUE, `:=` (
    sig = ifelse(str_detect(TrendText, "Increasing|Decreasing"), 
                 "Significant trend", "Non-significant trend")
  )]
  
  
  t_min <- min(cont_plot_data$Year)
  t_max <- max(cont_plot_data$YearMonthDec)
  t_max_brk <- as.integer(ceiling(t_max))
  t <- t_max_brk - t_min
  min_RV <- min(cont_plot_data$Mean)
  if(t>=30){
    # Set breaks to every 10 years if more than 30 years of data
    brk <- -10
  }else if(t<30 & t>=10){
    # Set breaks to every 4 years if between 30 and 10 years of data
    brk <- -4
  }else if(t<10 & t>=4){
    # Set breaks to every 2 years if between 10 and 4 years of data
    brk <- -2
  }else if(t<4 & t>=2){
    # Set breaks to every year if between 4 and 2 years of data
    brk <- -1
  }else if(t<2){
    # Set breaks to every year if less than 2 years of data
    brk <- -1
    # Sets t_max to be 1 year greater and t_min to be 1 year lower
    # Forces graph to have at least 3 tick marks
    t_max <- t_max+1
    t_min <- t_min-1
  }
  
  p1 <- ggplot(data=cont_plot_data, aes(x=YearMonthDec, y=Mean)) +
    geom_point(shape=21, size=3, color="#444444" ,fill="#cccccc", alpha=0.9) +
    geom_segment(aes(x = start_x, y = start_y, xend = end_x, yend = end_y, 
                     color = sig),
                 linewidth = 1.2, alpha = 0.7, show.legend = TRUE) +
    labs(title=param,
         subtitle=paste0("Station ID: ", plid),
         x="Year", y=y_labels) +
    scale_x_continuous(limits=c(t_min-0.25, t_max+0.25),
                       breaks=seq(t_max_brk, t_min, brk)) +
    plot_theme +
    scale_color_manual(name = "Trend type",
                       values = c("Significant trend" = "#000099",
                                  "Non-significant trend" = "#900667"),
                       limits = c("Significant trend", "Non-significant trend"),
                       na.translate = TRUE,
                       drop = FALSE)
  return(p1)
}

dep_colors <- c("#2E5270","#6D869B","#C8EAFB")

entities_plus <- c(paste0(entities[entities!="All"], "_by_entity_Active"),
                   paste0(entities[entities!="All"], "_by_entity_Historical"))

# rsconnect::deployApp(appFiles = c("global.R", "UI.R", "Server.R",
#                                   "rds", "README.md", "www", ".Renviron"))