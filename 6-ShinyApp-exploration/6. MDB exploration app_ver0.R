# ============================================================
# SoilTemp MDB - Full Database Explorer
# Standalone Shiny App with Expanded Sidebar Filters
# ============================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(DBI)
library(RPostgres)
library(leaflet)
library(DT)
library(sf)
library(rnaturalearth)
library(countrycode)
library(shinyWidgets)

# ============================================================
# 1. DATABASE CONNECTION
# ============================================================
dsn_database = "MDB"   
dsn_hostname = "postgres02.srv.idiv.de"
dsn_port     = 5432
dsn_uid      = "dbfKN5Xyr1"
dsn_pwd      = "z%Ri84s%$s<_8GU^"

drv <- RPostgres::Postgres()

connexion <- dbConnect(
  drv, 
  dbname   = dsn_database,
  host     = dsn_hostname, 
  port     = dsn_port,
  user     = dsn_uid, 
  password = dsn_pwd
)

# Safely close connection when stopping app
onStop(function() {
  dbDisconnect(connexion)
})


listlicence = c("CC-Zero", "CC-BY", "CC-BY-SA", "CC-BY-ND", "CC-BY-NC", "CC-BY-NC-SA", "CC-BY-NC-ND", "C")


# ============================================================
# 2. READ BASE TABLES
# ============================================================
location_data <- dbGetQuery(connexion, "SELECT * FROM locations") %>%
  as_tibble() %>%
  mutate(
    loc_long = as.numeric(loc_long),
    loc_lat  = as.numeric(loc_lat),
    loc_alt  = as.numeric(loc_alt),
    loc_country = toupper(trimws(as.character(loc_country)))
  ) %>%
  filter(
    is.finite(loc_long), is.finite(loc_lat),
    loc_long >= -180, loc_long <= 180,
    loc_lat >= -90, loc_lat <= 90
  )

site_data <- dbGetQuery(connexion, "SELECT * FROM sites") %>%
  as_tibble() %>%
  mutate(
    site_long = as.numeric(site_long),
    site_lat  = as.numeric(site_lat),
    site_alt  = as.numeric(site_alt)
  ) %>%
  filter(
    is.finite(site_long), is.finite(site_lat),
    site_long >= -180, site_long <= 180,
    site_lat >= -90, site_lat <= 90
  )

experiment_data <- dbGetQuery(connexion, "SELECT * FROM experiments") %>% as_tibble()
loggers_data    <- dbGetQuery(connexion, "SELECT * FROM loggers") %>% as_tibble()
timeseries_data <- dbGetQuery(connexion, "SELECT * FROM meta_ts") %>% as_tibble()
vegetation_data <- dbGetQuery(connexion, "SELECT * FROM meta_veg_surveys") %>% as_tibble()


# ============================================================
# 3. SPATIAL & CONTINENT ENRICHMENT
# ============================================================
world <- ne_countries(scale = "medium", returnclass = "sf") %>%
  mutate(iso_a2 = toupper(as.character(iso_a2)))

location_data <- location_data %>%
  mutate(continent = countrycode(loc_country, origin = "iso2c", destination = "continent"))

country_lookup <- world %>%
  st_drop_geometry() %>%
  dplyr::select(iso_a2, country_name = name) %>%
  filter(!is.na(iso_a2), iso_a2 != "-99") %>%
  distinct(iso_a2, .keep_all = TRUE)

site_points_sf <- st_as_sf(site_data, coords = c("site_long", "site_lat"), crs = 4326, remove = FALSE)
site_points_country <- st_join(
  site_points_sf,
  world %>% dplyr::select(iso_a2, country_name = name),
  join = st_within,
  left = TRUE
)

site_data <- site_points_country %>%
  st_drop_geometry() %>%
  mutate(
    loc_country = toupper(as.character(iso_a2))
  ) %>%
  filter(loc_country != "-99") %>%
  mutate(
    continent = countrycode(
      loc_country,
      origin = "iso2c",
      destination = "continent"
    )
  ) %>%
  dplyr::select(-iso_a2)

# ============================================================
# 4. FILTER CHOICES & BOUNDS (CORRECTED COLUMN NAMES)
# ============================================================
lat_min <- floor(min(location_data$loc_lat, na.rm = TRUE))
lat_max <- ceiling(max(location_data$loc_lat, na.rm = TRUE))
lon_min <- floor(min(location_data$loc_long, na.rm = TRUE))
lon_max <- ceiling(max(location_data$loc_long, na.rm = TRUE))

all_altitudes <- c(location_data$loc_alt, site_data$site_alt)
all_altitudes <- all_altitudes[is.finite(all_altitudes)]
alt_min <- if (length(all_altitudes) > 0) floor(min(all_altitudes, na.rm = TRUE)) else 0
alt_max <- if (length(all_altitudes) > 0) ceiling(max(all_altitudes, na.rm = TRUE)) else 1

continent_choices <- sort(unique(na.omit(location_data$continent)))
continent_choices <- continent_choices[continent_choices != ""]

country_choices <- location_data %>%
  filter(!is.na(loc_country), loc_country != "") %>%
  left_join(country_lookup, by = c("loc_country" = "iso_a2")) %>%
  distinct(loc_country, country_name) %>%
  arrange(country_name)

# Dropdown choice lists with exact database column names
site_choices  <- sort(unique(na.omit(as.character(site_data$site_owner_id))))
exp_choices  <- sort(unique(na.omit(as.character(experiment_data$exp_name))))
logger_types <- sort(unique(na.omit(as.character(loggers_data$log_type))))
ts_variables <- sort(unique(na.omit(as.character(timeseries_data$mts_clim_variable))))

# ============================================================
# 5. UI DEFINITION
# ============================================================
library(shiny)
library(shinydashboard)
library(leaflet)
library(DT)

ui <- dashboardPage(
  skin = "green",
  
  dashboardHeader(title = "MDB"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Map & Spatial Explorer", tabName = "map_tab", icon = icon("globe")),
      menuItem("Data Tables", tabName = "tables_tab", icon = icon("table"))
    ),
    # br(),
    # h4("Global Filters", style = "padding-left: 15px; font-weight: bold;"),
    
    # Geographic & Site Filters
    box(
      title = "Locations",
      width = 12,
      status = "primary",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = TRUE,
    selectInput("continent", "Continent", choices = c("All" = "ALL", continent_choices), selected = "ALL", width = "90%"),
    selectInput("country", "Country", choices = c("All" = "ALL", setNames(country_choices$loc_country, country_choices$country_name)), selected = "ALL", width = "90%"),
    
    # Spatial Sliders
    sliderInput("lat_range", "Latitude", min = lat_min, max = lat_max, value = c(lat_min, lat_max), step = 0.01, width = "90%"),
    sliderInput("lon_range", "Longitude", min = lon_min, max = lon_max, value = c(lon_min, lon_max), step = 0.01, width = "90%"),
    sliderInput("alt_range", "Altitude (m)", min = alt_min, max = alt_max, value = c(alt_min, alt_max), step = 1, width = "90%"),
    
    selectizeInput("site", "Site Owner ", choices = c("All" = "ALL", site_choices), selected = "ALL", multiple = FALSE, width = "90%")),
    
    box(
      title = "Temporal coverage",
      width = 12,
      status = "primary",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = TRUE,
      sliderInput(inputId = "tempres",
                  label = "Temporal resolution",
                  min = min(timeseries_data%>%pull(mts_clim_temporal_res) |> as.numeric(), na.rm = TRUE),
                  max = max(timeseries_data%>%pull(mts_clim_temporal_res) |> as.numeric(), na.rm = TRUE),
                  value = c(min(timeseries_data%>%pull(mts_clim_temporal_res) |> as.numeric(), na.rm = TRUE), max(timeseries_data%>%pull(mts_clim_temporal_res) |> as.numeric(), na.rm = TRUE))),
      
      dateRangeInput(inputId = "daterangets",
                     label = "Temporal coverages: yyyy-mm-dd",
                     start = min(timeseries_data%>%pull(mts_date_start), na.rm = TRUE), 
                     end = max(timeseries_data%>%pull(mts_date_stop), na.rm = TRUE))),
    # Extended Table Filters
    # --- Insert into dashboardSidebar under Extended Table Filters ---
    
    box(
      title = "Design",
      width = 12,
      status = "primary",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = TRUE,
      selectizeInput("ts_filter", "Climate variables", choices = c("All" = "ALL", ts_variables), selected = "ALL", multiple = FALSE, width = "90%"),
      
    selectizeInput("exp_filter", "Experiment name", choices = c("All" = "ALL", exp_choices), selected = "ALL", multiple = FALSE, width = "90%"),
    awesomeCheckboxGroup(
      inputId = "manip", 
      label = "Manip :", 
      choices = list("Yes" = "TRUE", "No" = "FALSE"),
      selected = c("TRUE", "FALSE"),
      status = "warning",
      inline = TRUE
    ),
    awesomeCheckboxGroup(
      inputId = "insitu",
      label = "In situ :",
      choices = list("Yes" = "TRUE", "No" = "FALSE"),
      selected = c("TRUE", "FALSE"),
      status = "warning",
      inline = TRUE
    ),
    
    
    awesomeCheckboxGroup(
      inputId = "varmanip",
      label = "Climate variable manipulated :",
      choices = list("Yes" = "TRUE", "No" = "FALSE"),
      selected = c("TRUE", "FALSE"),
      status = "warning",
      inline = TRUE
    ),
    awesomeCheckboxGroup(
      inputId = "citizens",
      label = "Citizen science sampling :",
      choices = list("Yes" = "TRUE", "No" = "FALSE"),
      selected = c("TRUE", "FALSE"),
      status = "warning",
      inline = TRUE
    )
    ),
    
    # --- EXPERIMENT FEATURE FILTERS ---
    # tags$div(
    #   style = "padding-left: 15px; padding-right: 15px;",
    # 
    #   
    # 
    box(
      title = "Experimental details",
      width = 12,
      status = "primary",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = TRUE,
    selectizeInput("logger_filter", "Logger Type", choices = c("All" = "ALL", logger_types), selected = "ALL", multiple = FALSE, width = "90%"),
    awesomeCheckboxGroup(
      inputId = "agelog",
      label = "Logger's age:", 
      choices = c("Less than 1 year", "1-5 years", "5-10 years", "More than 10 years"),
      selected = c("Less than 1 year", "1-5 years", "5-10 years", "More than 10 years"),
      status = "warning"
    ),
    
    awesomeCheckboxGroup(
      inputId = "shield",
      label = "Sensor covered by a shield?",
      choices = list("Yes" = "TRUE", "No" = "FALSE"),
      selected = c("TRUE", "FALSE"),
      status = "warning",
      inline = TRUE
    ),
    
    sliderInput(inputId = "climacc",
                label = "Accuracy of the measurements :",
                min = min(timeseries_data%>%pull(mts_clim_accuracy) |> as.numeric(), na.rm = TRUE)*100, max = max(timeseries_data%>%pull(mts_clim_accuracy) |> as.numeric(), na.rm = TRUE)*100, 
                value = c(min(timeseries_data%>%pull(mts_clim_accuracy) |> as.numeric(), na.rm = TRUE)*100,max(timeseries_data%>%pull(mts_clim_accuracy) |> as.numeric(), na.rm = TRUE)*100)),
    
    
    sliderInput(inputId = "sensheight",
                label = "Height of measurements (cm) :",
                min = min(timeseries_data%>%pull(mts_sensor_height) |> as.numeric(), na.rm = TRUE), max = max(timeseries_data%>%pull(mts_sensor_height) |> as.numeric(), na.rm = TRUE), 
                value = c(min(timeseries_data%>%pull(mts_sensor_height) |> as.numeric(), na.rm = TRUE),max(timeseries_data%>%pull(mts_sensor_height) |> as.numeric(), na.rm = TRUE))),
    sliderInput(inputId = "sensrange",
                label = "Range of height measured (cm) :",
                min = min(timeseries_data%>%pull(mts_sensor_height_range) |> as.numeric(), na.rm = TRUE), max = max(timeseries_data%>%pull(mts_sensor_height_range) |> as.numeric(), na.rm = TRUE), 
                value = c(min(timeseries_data%>%pull(mts_sensor_height_range) |> as.numeric(), na.rm = TRUE),max(timeseries_data%>%pull(mts_sensor_height_range) |> as.numeric(), na.rm = TRUE)))
    
    ),
    
    # 
    
    
    
    tags$div(
      style = "padding-left: 15px; padding-right: 15px;",
      
      # # Logger Brand Selector
      # pickerInput(
      #   inputId = "brandlog", 
      #   label = "Logger's brand:",
      #   choices = if (exists("loggers")) sort(unique(loggers_data$log_brand)) else NULL,
      #   selected = if (exists("loggers")) sort(unique(loggers_data$log_brand)) else NULL,
      #   options = list(
      #     `actions-box` = TRUE,
      #     dropup = FALSE,
      #     width = "100%",
      #     `live-search` = TRUE
      #   ),
      #   multiple = TRUE
      # ),
      # 
      # # Logger Type Selector
      # pickerInput(
      #   inputId = "typelog", 
      #   label = "Logger's type:",
      #   choices = if (exists("loggers")) sort(unique(loggers_data$log_type)) else NULL,
      #   selected = if (exists("loggers")) sort(unique(loggers$log_type)) else NULL,
      #   options = list(
      #     `actions-box` = TRUE,
      #     dropup = FALSE,
      #     width = "100%",
      #     `live-search` = TRUE
      #   ),
      #   multiple = TRUE
      # ),
      
      # Logger Age
   
      
      # Sensor Shield
    
      
      # Dynamic sub-options output for shield type/details
      uiOutput("ophomeshield")
    ),
    
   
      selectInput(
        inputId = "licts",
        label = "Licence:",
        choices = c(
          "All" = "ALL",
          sort(listlicence)
        ),
        selected = "ALL",
        width = "90%"
    ),
    br(),
    checkboxInput("veg_filter", "Only Sites with Veg Surveys", value = FALSE),
    
    br(),
    actionButton("reset", "Reset All Filters", icon = icon("refresh"), width = "90%")
  ),
  
  dashboardBody(
    # Custom CSS for the bottom toolbar and badges
    
    tags$style(HTML("
  .main-sidebar .box-body {
    background-color: #222d32 !important;
  }
")),
    tags$head(
      tags$style(HTML("
        .map-bottom-toolbar {
          background-color: #ffffff;
          border: 1px solid #d2d6de;
          border-top: none;
          border-radius: 0 0 4px 4px;
          padding: 12px 18px;
          box-shadow: 0 2px 4px rgba(0,0,0,0.05);
          display: flex;
          flex-wrap: wrap;
          justify-content: space-between;
          align-items: center;
          gap: 12px;
        }

        .summary-badge {
          background-color: #f4f6f9;
          border: 1px solid #d2d6de;
          border-radius: 3px;
          padding: 4px 10px;
          font-size: 0.85em;
          color: #333333;
          white-space: nowrap;
        }

        @media (max-width: 767px) {
          .map-bottom-toolbar {
            flex-direction: column;
            align-items: stretch;
          }
          .map-bottom-toolbar .action-buttons {
            width: 100%;
            justify-content: space-between;
          }
          .map-bottom-toolbar .action-buttons .btn {
            flex: 1;
          }
        }
      "))
    ),
    tabItems(
      
      # ============================================================
      # TAB 1: MAP
      # ============================================================
      tabItem(
        tabName = "map_tab",
        
        fluidRow(
          valueBoxOutput("n_locations", width = 2),
          valueBoxOutput("n_sites", width = 2),
          valueBoxOutput("n_experiments", width = 2),
          valueBoxOutput("n_loggers", width = 2),
          valueBoxOutput("n_timeseries", width = 2),
          valueBoxOutput("n_vegetation", width = 2)
        ),
        
        fluidRow(
          box(
            title = "Spatial Map",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            # Leaflet Map
            leafletOutput("map", height = "550px"),
            
            # Map Bottom Bar
            div(
              class = "map-bottom-toolbar-left",
              
              # Summary Statistics
              div(
                style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
                icon(
                  "chart-pie",
                  style = "font-size: 1.25em; color: #00a65a;"
                ),
                uiOutput(
                  "summary_bottom_bar",
                  inline = TRUE
                )
              ),
              
              # Action Buttons
              div(
                class = "action-buttons",
                
                actionButton(
                  inputId = "submissionreport",
                  label = "Ask for Data",
                  icon = icon("paper-plane"),
                  class = "btn-success btn-sm",
                  style = "font-weight: 600;"
                ),
                
                downloadButton(
                  outputId = "summaryreport",
                  label = "Summary PDF",
                  class = "btn-default btn-sm"
                )
              )
            )
          )
        )
      ),
      
      
      # ============================================================
      # TAB 2: DATA TABLES
      # ============================================================
      tabItem(
        tabName = "tables_tab",
        
        # ----------------------------------------------------------
        # Download All Filtered Data
        # ----------------------------------------------------------
        fluidRow(
          box(
            width = 12,
            status = "success",
            solidHeader = TRUE,
            
            div(
              style = "
            display: flex;
            align-items: center;
            justify-content: space-between;
            flex-wrap: wrap;
            gap: 10px;
          ",
              
              div(
                h4(
                  "Filtered Data",
                  style = "margin: 0; font-weight: 600;"
                ),
                p(
                  "Download all currently filtered micro-climate.",
                  style = "margin: 5px 0 0 0; color: #777;"
                )
              ),
              
              downloadButton(
                outputId = "download_all_data",
                label = "Download All Filtered Data",
                class = "btn-success",
                icon = icon("download"),
                style = "font-weight: 600;"
              )
            )
          )
        ),
        
        # ----------------------------------------------------------
        # Data Tables
        # ----------------------------------------------------------
        tabsetPanel(
          type = "tabs",
          
          tabPanel(
            "Locations",
            br(),
            DTOutput("location_table")
          ),
          
          tabPanel(
            "Sites",
            br(),
            DTOutput("site_table")
          ),
          
          tabPanel(
            "Experiments",
            br(),
            DTOutput("experiment_table")
          ),
          
          tabPanel(
            "Loggers",
            br(),
            DTOutput("logger_table")
          ),
          
          tabPanel(
            "Time Series Metadata",
            br(),
            DTOutput("timeseries_table")
          ),
          
          tabPanel(
            "Vegetation Surveys",
            br(),
            DTOutput("vegetation_table")
          )
        )
      )
    )
    # tabItems(
    #   # TAB 1: MAP
    #   tabItem(
    #     tabName = "map_tab",
    #     fluidRow(
    #       valueBoxOutput("n_locations", width = 2),
    #       valueBoxOutput("n_sites", width = 2),
    #       valueBoxOutput("n_experiments", width = 2),
    #       valueBoxOutput("n_loggers", width = 2),
    #       valueBoxOutput("n_timeseries", width = 2),
    #       valueBoxOutput("n_vegetation", width = 2)
    #     ),
    #     fluidRow(
    #       box(
    #         title = "Spatial Map", status = "primary", solidHeader = TRUE, width = 12,
    #         
    #         # 1. Leaflet Map Output
    #         leafletOutput("map", height = "550px"),
    #         
    #         # 2. Map Bottom Bar (Left Aligned Directly Under Map)
    #         div(
    #           class = "map-bottom-toolbar-left",
    #           
    #           # Summary Statistics Output (Top/Left)
    #           div(
    #             style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
    #             icon("chart-pie", style = "font-size: 1.25em; color: #00a65a;"),
    #             uiOutput("summary_bottom_bar", inline = TRUE)
    #           ),
    #           
    #           # Action Buttons (Bottom/Left)
    #           div(
    #             class = "action-buttons",
    #             actionButton(
    #               inputId = "submissionreport",
    #               label = "Ask for Data",
    #               icon = icon("paper-plane"),
    #               class = "btn-success btn-sm",
    #               style = "font-weight: 600;"
    #             ),
    #             downloadButton(
    #               outputId = "summaryreport",
    #               label = "Summary PDF",
    #               class = "btn-default btn-sm"
    #             )
    #           )
    #         ) # End of bottom toolbar
    #       )
    #     )
    #   ),
    #   
    #   # TAB 2: DATA TABLES
    #   tabItem(
    #     tabName = "tables_tab",
    #     tabsetPanel(
    #       type = "tabs",
    #       tabPanel("Locations", br(), DTOutput("location_table")),
    #       tabPanel("Sites", br(), DTOutput("site_table")),
    #       tabPanel("Experiments", br(), DTOutput("experiment_table")),
    #       tabPanel("Loggers", br(), DTOutput("logger_table")),
    #       tabPanel("Time Series Metadata", br(), DTOutput("timeseries_table")),
    #       tabPanel("Vegetation Surveys", br(), DTOutput("vegetation_table"))
    #     )
    #   )
    # )
  )
)
# ============================================================
# 6. SERVER LOGIC
# ============================================================
server <- function(input, output, session) {
  
  # ==========================================================
  # 1. DYNAMIC DROPDOWN OBSERVERS (CASCADING UI UPDATES)
  # ==========================================================
  # ==========================================================
  # 1. DYNAMIC DROPDOWN OBSERVERS (CASCADING UI UPDATES)
  # ==========================================================
  
  # A. Update Countries when Continent changes
  observeEvent(input$continent, {
    req(input$continent)
    
    available_countries <- site_data %>%
      { if (input$continent != "ALL") filter(., continent == input$continent) else . } %>%
      pull(loc_country) %>%
      unique() %>%
      sort()
    
    updateSelectInput(
      session = session,
      inputId = "country",
      choices = c("ALL", available_countries),
      selected = if (!is.null(input$country) && input$country %in% available_countries) input$country else "ALL"
    )
  }, ignoreInit = TRUE)
  
  # B. Update Sites & Experiments based on active Continent & Country selections
  observeEvent(c(input$continent, input$country), {
    geo_sites <- site_data
    if (!is.null(input$continent) && input$continent != "ALL") {
      geo_sites <- geo_sites %>% filter(continent == input$continent)
    }
    if (!is.null(input$country) && input$country != "ALL") {
      geo_sites <- geo_sites %>% filter(loc_country == input$country | country_name == input$country)
    }
    
    available_sites <- unique(sort(geo_sites$site_owner_id))
    
    available_exp_ids <- unique(geo_sites$exp_id[!is.na(geo_sites$exp_id)])
    available_exps <- experiment_data %>%
      filter(exp_id %in% available_exp_ids) %>%
      pull(exp_name) %>%
      unique() %>%
      sort()
    
    updateSelectInput(
      session = session,
      inputId = "site",
      choices = c("ALL", available_sites),
      selected = if (!is.null(input$site) && input$site %in% available_sites) input$site else "ALL"
    )
    
    updateSelectInput(
      session = session,
      inputId = "exp_filter",
      choices = c("ALL", available_exps),
      selected = if (!is.null(input$exp_filter) && input$exp_filter %in% available_exps) input$exp_filter else "ALL"
    )
  }, ignoreInit = TRUE)
  
  # C. Update Loggers & Time Series based on active Site / Experiment / Geo selections
  observeEvent(c(input$continent, input$country, input$site, input$exp_filter), {
    active_sites <- filtered_sites()
    active_site_ids <- unique(active_sites$site_id)
    
    active_ts <- timeseries_data %>% filter(site_id %in% active_site_ids)
    available_ts_vars <- unique(sort(active_ts$mts_clim_variable))
    
    active_log_ids <- unique(active_ts$log_id)
    available_loggers <- loggers_data %>%
      filter(log_id %in% active_log_ids) %>%
      pull(log_type) %>%
      unique() %>%
      sort()
    
    updateSelectInput(
      session = session,
      inputId = "logger_filter",
      choices = c("ALL", available_loggers),
      selected = if (!is.null(input$logger_filter) && input$logger_filter %in% available_loggers) input$logger_filter else "ALL"
    )
    
    updateSelectInput(
      session = session,
      inputId = "ts_filter",
      choices = c("ALL", available_ts_vars),
      selected = if (!is.null(input$ts_filter) && input$ts_filter %in% available_ts_vars) input$ts_filter else "ALL"
    )
  }, ignoreInit = TRUE)
  
  
  # ==========================================================
  # 2. PRIMARY RELATIONAL NODE: FILTERED SITES
  # Drives site selection via geography, exp_id, and sensors
  # ==========================================================
  filtered_sites <- reactive({
    data <- site_data
    
    # Geographic & Site Owner Filters
    if (!is.null(input$continent) && input$continent != "ALL") {
      data <- data %>% filter(continent == input$continent)
    }
    if (!is.null(input$country) && input$country != "ALL") {
      data <- data %>% filter(loc_country == input$country | country_name == input$country)
    }
    if (!is.null(input$site) && input$site != "ALL") {
      data <- data %>% filter(site_owner_id == input$site | site_id == input$site)
    }
    
    # Dynamic Experiment Filter (exp_id / exp_name)
    if (!is.null(input$exp_filter) && input$exp_filter != "ALL") {
      target_exp_ids <- experiment_data %>%
        filter(as.character(exp_id) == as.character(input$exp_filter) | 
                 as.character(exp_name) == as.character(input$exp_filter)) %>%
        pull(exp_id)
      
      data <- data %>% filter(as.character(exp_id) %in% as.character(target_exp_ids))
    }
    
    # Logger Type Filter (Loggers -> Timeseries -> Sites)
    if (!is.null(input$logger_filter) && input$logger_filter != "ALL") {
      valid_log_ids <- loggers_data %>% filter(log_type == input$logger_filter) %>% pull(log_id)
      valid_s_ids   <- timeseries_data %>% filter(log_id %in% valid_log_ids) %>% pull(site_id)
      data <- data %>% filter(site_id %in% valid_s_ids)
    }
    
    # Climate variables Filter (Timeseries -> Sites)
    if (!is.null(input$ts_filter) && input$ts_filter != "ALL") {
      valid_s_ids <- timeseries_data %>% filter(mts_clim_variable == input$ts_filter) %>% pull(site_id)
      data <- data %>% filter(site_id %in% valid_s_ids)
    }
    
    # Vegetation Survey Filter
    if (isTRUE(input$veg_filter)) {
      valid_s_ids <- unique(vegetation_data$site_id)
      data <- data %>% filter(site_id %in% valid_s_ids)
    }
    
    # Spatial Coordinate Sliders
    if (!is.null(input$lat_range) && length(input$lat_range) == 2) {
      data <- data %>% filter(site_lat >= input$lat_range[1], site_lat <= input$lat_range[2])
    }
    if (!is.null(input$lon_range) && length(input$lon_range) == 2) {
      data <- data %>% filter(site_long >= input$lon_range[1], site_long <= input$lon_range[2])
    }
    if (!is.null(input$alt_range) && length(input$alt_range) == 2) {
      data <- data %>% filter(is.na(site_alt) | (site_alt >= input$alt_range[1] & site_alt <= input$alt_range[2]))
    }
    
    data
  })
  
  
  # ==========================================================
  # 3. FILTERED LOCATIONS REACTIVE
  # Uses exact location_data columns: loc_long, loc_lat, loc_country, continent
  # ==========================================================
  filtered_locations <- reactive({
    data <- location_data
    sites <- filtered_sites()
    
    # Direct Geography Filters on location_data
    if (!is.null(input$continent) && input$continent != "ALL") {
      data <- data %>% filter(continent == input$continent)
    }
    if (!is.null(input$country) && input$country != "ALL") {
      data <- data %>% filter(loc_country == input$country)
    }
    
    # If specific non-geographic filters are active (Site, Experiment, Loggers, TS),
    # restrict locations strictly to coordinates present in active sites
    non_geo_active <- (!is.null(input$site) && input$site != "ALL") ||
      (!is.null(input$exp_filter) && input$exp_filter != "ALL") ||
      (!is.null(input$logger_filter) && input$logger_filter != "ALL") ||
      (!is.null(input$ts_filter) && input$ts_filter != "ALL") ||
      isTRUE(input$veg_filter)
    
    if (non_geo_active) {
      if (nrow(sites) > 0) {
        # Match using loc_long/loc_lat present in site_data with decimal tolerance
        site_loc_keys <- paste(round(sites$loc_long, 5), round(sites$loc_lat, 5), sep = "_")
        loc_keys      <- paste(round(data$loc_long, 5), round(data$loc_lat, 5), sep = "_")
        
        data <- data %>% filter(loc_keys %in% site_loc_keys)
      } else {
        data <- data %>% filter(FALSE)
      }
    }
    
    # Spatial Coordinate Sliders
    if (!is.null(input$lat_range) && length(input$lat_range) == 2) {
      data <- data %>% filter(loc_lat >= input$lat_range[1], loc_lat <= input$lat_range[2])
    }
    if (!is.null(input$lon_range) && length(input$lon_range) == 2) {
      data <- data %>% filter(loc_long >= input$lon_range[1], loc_long <= input$lon_range[2])
    }
    if (!is.null(input$alt_range) && length(input$alt_range) == 2) {
      data <- data %>% filter(is.na(loc_alt) | (loc_alt >= input$alt_range[1] & loc_alt <= input$alt_range[2]))
    }
    
    data
  })
  
  
  # ==========================================================
  # 4. SUB-TABLE REACTIVES
  # ==========================================================
  filtered_experiments <- reactive({
    sites <- filtered_sites()
    if (nrow(sites) > 0 && "exp_id" %in% names(sites)) {
      active_exp_ids <- unique(sites$exp_id[!is.na(sites$exp_id)])
      experiment_data %>% filter(as.character(exp_id) %in% as.character(active_exp_ids))
    } else {
      experiment_data %>% filter(FALSE)
    }
  })
  
  filtered_timeseries <- reactive({
    s_ids <- unique(filtered_sites()$site_id)
    timeseries_data %>% filter(site_id %in% s_ids)
  })
  
  filtered_loggers <- reactive({
    valid_log_ids <- unique(filtered_timeseries()$log_id)
    loggers_data %>% filter(log_id %in% valid_log_ids)
  })
  
  filtered_vegetation <- reactive({
    s_ids <- unique(filtered_sites()$site_id)
    vegetation_data %>% filter(site_id %in% s_ids)
  })
  
  
  # ==========================================================
  # 5. VALUE BOXES
  # ==========================================================
  output$n_locations   <- renderValueBox({ valueBox(nrow(filtered_locations()), "Locations", icon = icon("globe"), color = "blue") })
  output$n_sites       <- renderValueBox({ valueBox(nrow(filtered_sites()), "Sites", icon = icon("location-dot"), color = "green") })
  output$n_experiments <- renderValueBox({ valueBox(nrow(filtered_experiments()), "Experiments", icon = icon("vial"), color = "purple") })
  output$n_loggers     <- renderValueBox({ valueBox(nrow(filtered_loggers()), "Loggers", icon = icon("microchip"), color = "teal") })
  output$n_timeseries  <- renderValueBox({ valueBox(nrow(filtered_timeseries()), "Time Series", icon = icon("chart-line"), color = "orange") })
  output$n_vegetation  <- renderValueBox({ valueBox(nrow(filtered_vegetation()), "Veg Surveys", icon = icon("tree"), color = "maroon") })
  
  
  # ==========================================================
  # 6. LEAFLET MAP OBSERVER
  # ==========================================================
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$OpenStreetMap) %>%
      setView(lng = 10, lat = 20, zoom = 0.5)
  })
  
  
  
  observe({
    locations <- filtered_locations()
    sites     <- filtered_sites()
    
    site_is_selected <- !is.null(input$site) && input$site != "ALL"
    if (site_is_selected) locations <- locations %>% filter(FALSE)
    
    proxy <- leafletProxy("map") %>% clearShapes() %>% clearMarkers() %>% clearControls()
    
    proxy %>% addPolygons(data = world, fillColor = "transparent", fillOpacity = 0.05, color = "grey", weight = 1, label = ~name)
    
    # Render location markers (blue)
    if (nrow(locations) > 0) {
      proxy %>% addCircleMarkers(
        lng = locations$loc_long, lat = locations$loc_lat,
        radius = 6, color = "green", stroke = TRUE, weight = 1, fillOpacity = 0.7,
        popup = paste0("<b>Country:</b> ", ifelse(is.na(locations$loc_country), "Unknown", locations$loc_country),
                       "<br><b>Continent:</b> ", ifelse(is.na(locations$continent), "Unknown", locations$continent))
      )
    }
    
    # Render site markers (green)
    if (nrow(sites) > 0) {
      popup_text <- paste0(
        "<b>Site ID:</b> ", sites$site_id,
        "<br><b>Owner ID:</b> ", sites$site_owner_id,
        "<br><b>Exp ID:</b> ", ifelse(is.na(sites$exp_id), "N/A", sites$exp_id),
        "<br><b>Habitat:</b> ", ifelse(is.na(sites$site_habitat), "N/A", sites$site_habitat)
      )
      
      proxy %>% addCircleMarkers(
        lng = sites$site_long, lat = sites$site_lat,
        radius = ifelse(site_is_selected, 9, 6), color = "green", stroke = TRUE, weight = 2, fillOpacity = 0.9,
        popup = popup_text,
      )
    }
  })
  
  
  ## download all filtered data as one CSV
  
  output$download_all_data <- downloadHandler(
    
    filename = function() {
      paste0(
        "SoilTemp_filtered_data_",
        format(Sys.Date(), "%Y%m%d"),
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      # Your filtered data frames
      tableloc_download <- filtered_locations()
      tableexp_download <- filtered_experiments()
      tablesit_download <- filtered_sites()
      tablelog_download <- filtered_loggers()
      tablets_download <-  filtered_timeseries()
      tableveg_download <- filtered_vegetation()
      
      
      # Create workbook
      wb <- openxlsx::createWorkbook()
      
      
      # Add Locations
      openxlsx::addWorksheet(wb, "Locations")
      openxlsx::writeData(
        wb,
        "Locations",
        tableloc_download,
        withFilter = TRUE
      )
      openxlsx::freezePane(wb, "Locations", firstRow = TRUE)
      
      
      # Add Experiments
      openxlsx::addWorksheet(wb, "Experiments")
      openxlsx::writeData(
        wb,
        "Experiments",
        tableexp_download,
        withFilter = TRUE
      )
      openxlsx::freezePane(wb, "Experiments", firstRow = TRUE)
      
      
      # Add Sites
      openxlsx::addWorksheet(wb, "Sites")
      openxlsx::writeData(
        wb,
        "Sites",
        tablesit_download,
        withFilter = TRUE
      )
      openxlsx::freezePane(wb, "Sites", firstRow = TRUE)
      
      
      # Add Loggers
      openxlsx::addWorksheet(wb, "Loggers")
      openxlsx::writeData(
        wb,
        "Loggers",
        tablelog_download,
        withFilter = TRUE
      )
      openxlsx::freezePane(wb, "Loggers", firstRow = TRUE)
      
      
      # Add Time Series
      openxlsx::addWorksheet(wb, "Time Series")
      openxlsx::writeData(
        wb,
        "Time Series",
        tablets_download,
        withFilter = TRUE
      )
      openxlsx::freezePane(wb, "Time Series", firstRow = TRUE)
      
      
      # Add Vegetation
      openxlsx::addWorksheet(wb, "Vegetation")
      openxlsx::writeData(
        wb,
        "Vegetation",
        tableveg_download,
        withFilter = TRUE
      )
      openxlsx::freezePane(wb, "Vegetation", firstRow = TRUE)
      
      
      # Save workbook
      openxlsx::saveWorkbook(
        wb,
        file,
        overwrite = TRUE
      )
    }
  )
  
  
  
  # ==========================================================
  # 5. RECAP SUMMARY & REPORTS SECTION
  # ==========================================================
  output$summary <- renderUI({
    total_sit <- filtered_sites() %>% summarize(count = n()) %>% pull(count)
    total_exp <- filteres_experiments() %>% summarize(count = n()) %>% pull(count)
    total_log <- filtered_loggers() %>% summarize(count = n()) %>% pull(count)
    total_clim_measures <- filtered_timeseries() %>% summarize(count = n()) %>% pull(count)
    total_veg_survey <- filtered_vegetation() %>% summarize(count = n()) %>% pull(count)
    nbexperiments = nrow(filtered_experiments())
    nbloggers = filtered_loggers() %>% count(id)
    nbclimmeasure = filtered_timeseries() %>% count(id)
    nbvegsurvey = filtered_vegetation() %>% count(id)
    
    HTML(paste0("<div class = 'recap' >
    Number of differents sites :", total_sit, "<br>
    Number of differents experiments :", total_exp, "<br>
    Number of differents loggers :", total_log, "<br>
    Number of differents climatic measures :", total_clim_measures,"<br>
    Number of differents vegetation survey :", total_veg_survey, "<br>
          </div>"))
  }) 
  
  # # ---- 2.6 SQL Queries ----
  # query_loc <- reactive({
  #   query_loc <- sql_render(filtered_locations())
  #   return(query_loc)
  # })
  # 
  # query_exp <- reactive({
  #   query_exp <- sql_render(filtered_experiments())
  #   return(query_exp)
  # })
  # 
  # query_sit <- reactive({
  #   query_sit <- sql_render(filtered_sites())
  #   return(query_sit)
  # })
  # 
  # query_log <- reactive({
  #   query_log <- sql_render(filtered_loggers())
  #   return(query_log)
  # })
  # 
  # query_ts <- reactive({
  #   query_ts <- sql_render(filtered_timeseries())
  #   return(query_ts)
  # })
  # 
  # query_veg <- reactive({
  #   query_veg <- sql_render(filtered_vegetation())
  #   return(query_veg)
  # })
  # 
  
  # ---- 2.6 Filtered Data ----
  
  query_loc <- reactive(filtered_locations())
  
  query_exp <- reactive(filtered_experiments())
  
  query_sit <- reactive(filtered_sites())
  
  query_log <- reactive(filtered_loggers())
  
  query_ts <- reactive(filtered_timeseries())
  
  query_veg <- reactive(filtered_vegetation())
  
  # ---- 2.7 Reports ----
  user_info <- reactiveValues(name = NULL, surname = NULL, email = NULL, projectname = NULL, projectsummary = NULL)
  
  # pop up for entering the users infos
  observeEvent(input$submissionreport, {
    showModal(modalDialog(
      title = "Please fill in your information",
      tagList(
        textInput("name", "Last name:"),
        textInput("surname", "Name:"),
        textInput("email", "Email:"),
        textInput("projectname", "Name of your project:"),
        textInput("summaryproject", "Summary of your project:"),
        actionButton("cancel_button", "Cancel"),
        actionButton("confirm_button", "OK")
      ),
      easyClose = FALSE,
      footer = NULL
    ))
  })
  
  observeEvent(input$confirm_button, {
    user_info$name <- input$name
    user_info$surname <- input$surname
    user_info$email <- input$email
    user_info$projectname <- input$projectname
    user_info$projectsummary <- input$summaryproject
    
    removeModal()
    
    # download pop up
    showModal(modalDialog(
      title = "Submission report",
      downloadButton("submissionreport", "Download Now"),
      easyClose = TRUE
    ))
  })
  
  # ---- 2.7.1 Summary Report ----
  output$summaryreport <- downloadHandler(
    filename = "summary_report.pdf",
    content = function(file) {
      if (is.null(filtered_timeseries()) || is.null(filtered_vegetation())){# || is.null(scale_factor())) {
        showNotification("Cannot generate report: Missing data for visualization", type = "error")
        return(NULL)
      }
      
      tempReport <- file.path(tempdir(), "summary_report.Rmd")
      file.copy("summary_report.Rmd", tempReport, overwrite = TRUE)
      
      params <- list(
        #location
        choiceconcoor = input$choiceconcoor,
        continent = input$locationglob,
        country = input$country,
        alt = input$alt,
        lat = input$lat,
        long = input$long,
        #experiments
        expname = input$expname,
        manip = input$manip,
        insitu = input$insitu,
        climvarmanip = input$varmanip,
        citizens = input$citizens,
        #sites
        sitname = input$sitename,
        habitat = input$habitat,
        #loggers
        logbrand = input$brandlog,
        logtype = input$typelog,
        logage = input$agelog,
        logshield = input$shield,
        loghomeshield = input$homeshield,
        #timeseries
        climvar = input$climvar,
        accuracy = input$climacc,
        tempres = input$tempres,
        sensheight = input$sensheight,
        sensrange = input$sensrange,
        daterangets = input$daterangets,
        licts = input$licts,
        #vegetation
        sampmeth = input$method,
        multilayers = input$multilayers,
        plotsize = input$plotsize,
        daterangeveg = input$daterangeveg,
        licveg = input$licveg,
        #sqlqueries
        queryloc = query_loc(),
        queryexp = query_exp(),
        querysit = query_sit(),
        querylog = query_log(),
        queryts = query_ts(),
        queryveg = query_veg(),
        #table 
        tableloc = filtered_locations(),
        tableexp = filtered_experiments(),
        tablesit = filtered_sites(),
        tablelog = filtered_loggers(),
        tablets = filtered_timeseries(),
        tableveg = filtered_vegetation()
        # tableloc = location_data() %>% collect(),
        # tableexp = experiments_filtered() %>% collect(),
        # tablesit = sites_filtered() %>% collect(),
        # tablelog = loggers_filtered() %>% collect(),
        # tablets = filtered_timeseries() ,
        # tableveg = vegetation_filtered() %>% collect()
      )
      
      #   rmarkdown::render(
      #     input = tempReport,
      #     output_file = file,
      #     params = params,
      #     output_format = rmarkdown::pdf_document(latex_engine = "xelatex"),
      #     envir = new.env(parent = globalenv())
      #   )
      # }
      rmarkdown::render(
        input = tempReport, 
        output_file = file.path(tempdir(), "file_output.tex"), # Temporary .tex file
        params = params,
        output_format = rmarkdown::pdf_document(
          latex_engine = "pdflatex",
          keep_tex = TRUE
        ),
        envir = new.env(parent = globalenv())
      )
      
      # Define path to the generated LaTeX file
      tex_file_path <- file.path(tempdir(), "file_output.tex")
      Sys.setenv(PATH = paste(Sys.getenv("PATH"), "C:/Program Files/MiKTeX/miktex/bin/x64", sep = ";"))
      
      # Use normalizePath to ensure correct absolute path handling
      tex_file_path <- normalizePath(tex_file_path)
      tempdir_path <- normalizePath(tempdir())  # Ensure temp directory is also fully qualified
      
      # Use double quotes around file paths to handle spaces correctly
      latex_command <- paste('"C:/Program Files/MiKTeX/miktex/bin/x64/pdflatex.exe"', shQuote(tex_file_path), "--output-directory", shQuote(tempdir_path))
      
      # Log the LaTeX command for debugging
      cat("Running LaTeX command:\n", latex_command, "\n")
      
      # Use system() to compile the LaTeX file with pdflatex
      latex_output <- system(latex_command, intern = TRUE)
      
      # Check if the LaTeX compilation was successful
      if (length(latex_output) > 0) {
        cat("LaTeX output:\n", latex_output, "\n")
      }
      
      # Define path to the compiled PDF file
      compiled_pdf_path <- file.path(tempdir(), "file_output.pdf")
      
      # If LaTeX compilation is successful, move the PDF to the output file location
      if (file.exists(compiled_pdf_path)) {
        file.rename(compiled_pdf_path, file)
      } else {
        warning("PDF file not generated!")
      }
      
      # Optionally, check LaTeX log file for errors
      log_file <- file.path(tempdir(), "file_output.log")
      if (file.exists(log_file)) {
        log_contents <- readLines(log_file)
        cat("LaTeX Log:\n", log_contents, "\n")
      }
    }
  )
  
  # ---- 2.7.2 Submission Report ----
  output$submissionreport <- downloadHandler(
    filename = "submission_report.pdf",
    content = function(file) {
      tempReport <- file.path(tempdir(), "submission_report.Rmd")
      file.copy("submission_report.Rmd", tempReport, overwrite = TRUE)
      
      params <- list(
        peoplename = user_info$name,
        surname = user_info$surname,
        email = user_info$email,
        projectname = user_info$projectname,
        projectsummary = user_info$projectsummary,
        #location
        choiceconcoor = input$choiceconcoor,
        continent = input$locationglob,
        country = input$country,
        alt = input$alt,
        lat = input$lat,
        long = input$long,
        #experiments
        expname = input$expname,
        manip = input$manip,
        insitu = input$insitu,
        climvarmanip = input$varmanip,
        citizens = input$citizens,
        #sites
        sitname = input$sitename,
        habitat = input$habitatname,
        #loggers
        logbrand = input$brandlog,
        logtype = input$typelog,
        logage = input$agelog,
        logshield = input$shield,
        loghomeshield = input$homeshield,
        #timeseries
        climvar = input$climvar,
        accuracy = input$climacc,
        tempres = input$tempres,
        sensheight = input$sensheight,
        sensrange = input$sensrange,
        daterangets = input$daterangets,
        licts = input$licts,
        #vegetation
        sampmeth = input$method,
        multilayers = input$multilayers,
        plotsize = input$plotsize,
        daterangeveg = input$daterangeveg,
        licveg = input$licveg,
        #sqlqueries
        queryloc = query_loc(),
        queryexp = query_exp(),
        querysit = query_sit(),
        querylog = query_log(),
        queryts = query_ts(),
        queryveg = query_veg(),
        #table 
        tableloc = filtered_locations() %>% collect(),
        tableexp = filtered_experiments() %>% collect(),
        tablesit = filtered_sites() %>% collect(),
        tablelog = filtered_loggers() %>% collect(),
        tablets = filtered_timeseries() %>% collect(),
        tableveg = filtered_vegetation() %>% collect()
      )
      
      #   rmarkdown::render(
      #     input = tempReport,
      #     output_file = file,
      #     params = params,
      #     output_format = rmarkdown::pdf_document(latex_engine = "xelatex"),
      #     envir = new.env(parent = globalenv())
      #   )
      # }
      rmarkdown::render(
        input = tempReport, 
        output_file = file.path(tempdir(), "file_output.tex"), # Temporary .tex file
        params = params,
        output_format = rmarkdown::pdf_document(
          latex_engine = "pdflatex",
          keep_tex = TRUE
        ),
        envir = new.env(parent = globalenv())
      )
      
      # Define path to the generated LaTeX file
      tex_file_path <- file.path(tempdir(), "file_output.tex")
      Sys.setenv(PATH = paste(Sys.getenv("PATH"), "C:/Program Files/MiKTeX/miktex/bin/x64", sep = ";"))
      
      # Use normalizePath to ensure correct absolute path handling
      tex_file_path <- normalizePath(tex_file_path)
      tempdir_path <- normalizePath(tempdir())  # Ensure temp directory is also fully qualified
      
      # Use double quotes around file paths to handle spaces correctly
      latex_command <- paste('"C:/Program Files/MiKTeX/miktex/bin/x64/pdflatex.exe"', shQuote(tex_file_path), "--output-directory", shQuote(tempdir_path))
      
      # Log the LaTeX command for debugging
      cat("Running LaTeX command:\n", latex_command, "\n")
      
      # Use system() to compile the LaTeX file with pdflatex
      latex_output <- system(latex_command, intern = TRUE)
      
      # Check if the LaTeX compilation was successful
      if (length(latex_output) > 0) {
        cat("LaTeX output:\n", latex_output, "\n")
      }
      
      # Define path to the compiled PDF file
      compiled_pdf_path <- file.path(tempdir(), "file_output.pdf")
      
      # If LaTeX compilation is successful, move the PDF to the output file location
      if (file.exists(compiled_pdf_path)) {
        file.rename(compiled_pdf_path, file)
      } else {
        warning("PDF file not generated!")
      }
      
      # Optionally, check LaTeX log file for errors
      log_file <- file.path(tempdir(), "file_output.log")
      if (file.exists(log_file)) {
        log_contents <- readLines(log_file)
        cat("LaTeX Log:\n", log_contents, "\n")
      }
    }
  )
  
  # ==========================================================
  # DT RENDERERS
  # ==========================================================
  render_dt <- function(data) {
    renderDT({
      datatable(
        data, rownames = FALSE, filter = "top", extensions = "Buttons",
        options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"))
      )
    })
  }
  
  render_dt <- function(data_reactive) {
    renderDT({
      datatable(
        data_reactive(),
        rownames = FALSE,
        filter = "top",
        extensions = "Buttons",
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = "Bfrtip",
          buttons = c("copy", "csv", "excel")
        )
      )
    })
  }
  
  output$location_table <- render_dt(filtered_locations)
  
  output$site_table <- render_dt(filtered_sites)
  
  output$experiment_table <- render_dt(filtered_experiments)
  
  output$logger_table <- render_dt(filtered_loggers)
  
  output$timeseries_table <- render_dt(filtered_timeseries)
  
  output$vegetation_table <- render_dt(filtered_vegetation)
  
  # output$location_table   <- render_dt(filtered_locations())
  # output$site_table       <- render_dt(filtered_sites())
  # output$experiment_table <- render_dt(filtered_experiments())
  # output$logger_table     <- render_dt(filtered_loggers())
  # output$timeseries_table <- render_dt(filtered_timeseries())
  # output$vegetation_table <- render_dt(filtered_vegetation())
  
  # ==========================================================
  # RESET ACTION
  # ==========================================================
  observeEvent(input$reset, {
    updateSelectInput(session, "continent", selected = "ALL")
    updateSelectInput(session, "country", selected = "ALL")
    updateSelectizeInput(session, "site", selected = "ALL")
    updateSelectizeInput(session, "exp_filter", selected = "ALL")
    updateSelectizeInput(session, "logger_filter", selected = "ALL")
    updateSelectizeInput(session, "ts_filter", selected = "ALL")
    updateCheckboxInput(session, "veg_filter", value = FALSE)
    updateSliderInput(session, "lat_range", value = c(lat_min, lat_max))
    updateSliderInput(session, "lon_range", value = c(lon_min, lon_max))
    updateSliderInput(session, "alt_range", value = c(alt_min, alt_max))
  })
}
# Run the Shiny App
shinyApp(ui = ui, server = server)