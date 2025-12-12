## Modified app by Tanner Senti

### IMPORTANT: DATA SOURCE INFO ###############################################
# Data come from "LakeProfiles_Cleaning_Graphing" project at
# E:\LAKES\Quarterly Lakes Study\LakeProfiles_Cleaning_Graphing
###############################################################################
library(magrittr)
library(dplyr)
library(leaflet)
library(markdown)
library(ggplot2)
library(gridExtra)
library(bslib)
library(ggiraph)
library(cowplot)
library(shinycssloaders)

# Custom map function for AR instead of Utah's map function in wqTools:
source("map_fun_redo.R")
# Custom plot functions (each tab in app has it's own function here):
source("ADEQ_plot_fun.R")

## UI -----------------------------------------------------------------------------
ui <- page_fluid(
  theme = bs_theme(
    version = 5, # Bootstrap 5
    bootswatch = "flatly", # Modern, clean look
    primary = "#0DA5B5", # Match ADEQ teal
    base_font = font_google("Roboto"),
    heading_font = font_google("Roboto Slab")
  ),

  tags$head(
    tags$style(HTML(
      "
    /* Panel styling */
    .panel-shadow {
      background: white;
      border-radius: 8px;
      box-shadow: 0 2px 8px rgba(0, 0, 0, 0.08);
      padding: 20px;
      margin-bottom: 20px;
    }
  "
    ))
  ),

  div(
    style = "display: flex; justify-content: center;",
    div(
      style = "max-width: 1400px; width: 100%; margin: 15px;",

      #Header - Logo and Title side by side
      fluidRow(
        column(
          12,
          div(
            style = "display: flex; flex-wrap: wrap; align-items: center; margin-bottom: 20px;",
            # Logo
            tags$a(
              href = 'https://www.adeq.state.ar.us/water/',
              tags$img(
                src = 'adeq_logo.png',
                height = 125,
                width = 100 * 2.85 * 1.75,
                style = "margin-right: 10px;"
              ),
              target = "_blank"
            ),
            # Title and Disclaimer
            div(
              style = "margin-top: 10px;", # Move text down
              h3(
                # Changed from h4 to h2 for larger text
                "Lake Vertical Profiles Dashboard",
                style = "margin: 0; color: #0DA5B5;"
              ),
              p(
                "Disclaimer: Data are provisional and not for official use",
                style = "margin: 5px 0 0 0; font-size: 90%; color: #D9534F;"
              )
            )
          )
        )
      ),
      # User guide button:
      fluidRow(column(
        2,
        actionButton(
          "show_guide",
          "Show User Guide",
          style = "margin-top: 10px;"
        )
      )),

      br(),

      # Input widgets
      fluidRow(
        column(
          5,
          # Map/Table card
          div(
            class = "panel-shadow",
            conditionalPanel(
              condition = "input.plot_tabs!='User guide'",
              tabsetPanel(
                id = "ui_tab",
                tabPanel(
                  "Map",
                  column(
                    12,
                    h5(
                      "Click a site to display plots",
                      style = "color: #666666; margin-top: 10px;"
                    )
                  ),
                  column(
                    12,
                    shinycssloaders::withSpinner(
                      leaflet::leafletOutput("map", height = "440px"),
                      size = 2,
                      color = "#0080b7"
                    )
                  )
                ),
                tabPanel(
                  "Table",
                  column(
                    12,
                    h5(
                      "Click a site to display plots",
                      style = "color: #666666; margin-top: 10px;"
                    ),
                    div(
                      DT::dataTableOutput("table_input"),
                      style = "font-size:70%"
                    )
                  )
                )
              )
            )
          ),

          # Separate Profile Table card
          div(
            class = "panel-shadow",
            h5(
              "Profile data table:",
              style = "color: #666666; margin-top: 10px;"
            ),
            div(
              DT::dataTableOutput("profile_table"),
              style = "font-size:80%;"
            ),
            downloadButton(
              "download_profile_csv",
              "Download CSV",
              style = "margin-top: 5px;  background-color: #0080b7; color: white;"
            )
          )
        ),
        column(
          7,
          div(
            class = "panel-shadow",
            tabsetPanel(
              id = "plot_tabs",
              tabPanel(
                "Individual profiles",
                fluidRow(column(
                  4,
                  div(
                    uiOutput("date_select"),
                    style = "font-family: 'Roboto Slab', serif; font-size: 22px; color: #666666; margin-top: 10px;"
                  )
                )),
                fluidRow(
                  column(
                    12,
                    #h4("Profile plot:", style = "color: #666666;"),
                    div(
                      shinycssloaders::withSpinner(
                        girafeOutput("ind_prof_plot_test", height = "500px")
                      ),
                      style = "max-width: 600px; margin-top: -8px;"
                    ),
                    downloadButton(
                      "download_profile_plot",
                      "Download Plot",
                      style = "margin-top: 5px; margin-left: 10px; background-color: #0080b7; color: white;"
                    )
                  )
                ),
                br()
              ),
              tabPanel(
                "Site profiles (all dates)",
                # fluidRow(column(4, uiOutput("date_slider"))),
                fluidRow(
                  column(
                    4,
                    div(
                      uiOutput("start_date_select"),
                      style = "font-family: 'Roboto Slab', serif; font-size: 22px; color: #666666; margin-top: 10px;"
                    )
                  ),
                  column(
                    4,
                    div(
                      uiOutput("end_date_select"),
                      style = "font-family: 'Roboto Slab', serif; font-size: 22px; color: #666666; margin-top: 10px;"
                    )
                  )
                ),
                fluidRow(column(
                  12,
                  #h4("Parameter profiles:", style = "color: #666666;"),
                  div(
                    shinycssloaders::withSpinner(
                      girafeOutput("site_prof_plot", height = "620px")
                    ),
                    style = "max-width: 800px;"
                  ),
                  downloadButton(
                    "download_site_plot",
                    "Download Plots",
                    style = "margin-top: 5px; margin-left: 10px; background-color: #0080b7; color: white;"
                  )
                )),
                br()
              ),
              tabPanel(
                "Site profiles by year",
                fluidRow(
                  column(
                    4,
                    div(
                      uiOutput("year_select"),
                      style = "font-family: 'Roboto Slab', serif; font-size: 22px; color: #666666; margin-top: 10px;"
                    )
                  )
                ),
                fluidRow(
                  column(
                    12,
                    #h4("Parameter profiles (by year):", style = "color: #666666;"),
                    div(
                      shinycssloaders::withSpinner(
                        girafeOutput("site_prof_plot_year", height = "620px")
                      ),
                      style = "max-width: 800px"
                    ),
                    downloadButton(
                      "download_site_plot_year",
                      "Download Yearly Plots",
                      style = "margin-top: 5px; margin-left: 10px; background-color: #0080b7; color: white;"
                    )
                  )
                ),
                br()
              ),
              # tabPanel(
              #   "Site profiles by parameter-year",
              #   fluidRow(
              #     column(
              #       4,
              #       div(
              #         uiOutput("param_select"),
              #         style = "font-family: 'Roboto Slab', serif; font-size: 22px; color: #666666; margin-top: 10px;"
              #       )
              #     )
              #   ),
              #   fluidRow(
              #     column(
              #       12,
              #       h4("Parameter profiles (by year):", style = "color: #666666;"),
              #       div(
              #         plotOutput("site_prof_plot_param_year", height = "600px"),
              #         style = "max-width: 800px"
              #       ),
              #       downloadButton(
              #         "download_site_plot_param_year",
              #         "Download Yearly Plots",
              #         style = "margin-top: 5px; margin-left: 10px; background-color: #0080b7; color: white;"
              #       )
              #     )
              #   ),
              #   br()
              # ),
            )
          )
        )
      ),

      uiOutput("data_notice"),

      tags$footer(
        "Made by Tanner Senti for Arkansas E&E - Division of Environmental Quality",
        style = "text-align: center; padding: 10px; font-size: 80%; color: #777;"
      )
    )
  )
)
# end UI, Server below -----------------------------------------------------------------

server <- function(input, output, session) {
  # Loading modal to keep user out of trouble while map draws...
  showModal(
    modalDialog(
      title = "MAP LOADING - PLEASE WAIT...",
      "Please wait for map to draw before proceeding.",
      size = "l",
      footer = NULL
    )
  )

  # Remove modal when app is ready
  observe({
    req(map, sites_table)
    removeModal()
  })

  # Observer for the user guide button
  observeEvent(input$show_guide, {
    showModal(modalDialog(
      title = "User Guide",
      includeMarkdown('./user_guide/user_guide.rmd'),
      size = "l",
      easyClose = TRUE
    ))
  })

  # Data work ---------------------------------------------------------------

  ### Data note ###
  # Profiles are currently stored in 'wide' format all together in one
  # .csv file. This works well for now for deployed shiny apps, however
  # once this file gets larger than 10 MB, convert to a duck.db file
  ######################################################################

  # Find the latest file ending with date pattern _YYYY-MM-DD.csv
  latest_file <- list.files(
    path = "./data/",
    pattern = "_\\d{4}-\\d{2}-\\d{2}\\.csv$",
    full.names = TRUE
  ) %>%
    sort(decreasing = TRUE) %>% # Sort in descending order (latest first)
    head(1) # Take the first (most recent) file

  # Load the latest file
  profiles_wideAR <- read.csv(latest_file)

  # Fix AR wide data
  profiles_wideAR <- profiles_wideAR %>%
    mutate(SiteID = toupper(SiteID)) %>%
    mutate(ActivityIdentifier = paste(SiteID, Date, sep = "-")) %>%
    mutate(Date = as.Date(Date)) %>%
    rename(
      `DO (mg/L)` = DO_Inst,
      `pH` = pH_Inst,
      `Temp (°C)` = Temp_Inst
    )

  # Add a row ID for table <-> figure point selections
  profiles_wideAR$row_id <- seq_len(nrow(profiles_wideAR))

  # Create AR long data
  profiles_longAR <- profiles_wideAR %>%
    tidyr::pivot_longer(
      cols = c("Temp (°C)", "DO (mg/L)", "pH", "Depth"),
      names_to = "Parameter",
      values_to = "IR_Value"
    ) %>%
    mutate(
      Parameter = case_when(
        Parameter == "Depth" ~ "Depth (m)",
        #Parameter == "DO_Inst" ~ "DO (mg/L)",
        #Parameter == "pH_Inst" ~ "pH",
        # Parameter == "Temp_Inst" ~ "Temp (°C)",
        TRUE ~ Parameter
      )
    )

  # Temporary fix to issues with plotting and reactive_objects$selectActID -
  # Long term solution needed to preserve tibble and make code work:
  profiles_longAR <- as.data.frame(profiles_longAR)
  profiles_longAR$ActivityIdentifier <-
    as.factor(profiles_longAR$ActivityIdentifier)

  # Load Arkansas sites data:
  # (used in buildMapAR function):
  all_sitesAR <- read.csv("./data/all_site_info.csv")

  filtered_sitesAR <- all_sitesAR %>%
    filter(MonitoringLocationIdentifier %in% profiles_wideAR$SiteID)

  # List of locations with no data (for optional map layer):
  sites_nodataAR <- all_sitesAR %>%
    filter(!(MonitoringLocationIdentifier %in% profiles_wideAR$SiteID))

  # New map/site table:
  sites_table <- filtered_sitesAR %>%
    rename(
      StationID = MonitoringLocationIdentifier,
      Lake_Name = MonitoringLocationName,
      Type = MonitoringLocationTypeName,
      Latitude = LatitudeMeasure,
      Longitude = LongitudeMeasure
    )

  # Add in lake name to long and wide data files:
  profiles_longAR <- profiles_longAR %>%
    left_join(
      sites_table %>% select(StationID, Lake_Name),
      join_by("SiteID" == "StationID")
    )

  profiles_wideAR <- profiles_wideAR %>%
    left_join(
      sites_table %>% select(StationID, Lake_Name),
      join_by("SiteID" == "StationID")
    )

  # Complete data work ------------------------------------------------------

  # Empty reactive values object
  reactive_objects = reactiveValues(
    sel_mlid = NULL,
    selectedActID = NULL,
    sel_profiles = NULL,
    profile_dates = NULL,
    sel_profs_wide = NULL
  )
  observe({
    req(filtered_sitesAR) # Ensure sites data is available
    if (is.null(reactive_objects$sel_mlid)) {
      # Set default site to the first site in the list
      default_site <-
        filtered_sitesAR$MonitoringLocationIdentifier[1]
      reactive_objects$sel_mlid <- default_site
    }
  })

  # Resources for returning site info on click:
  ## https://stackoverflow.com/questions/28938642/marker-mouse-click-event-in-r-leaflet-for-shiny
  ## https://stackoverflow.com/questions/42613984/how-to-implement-inputmap-marker-click-correctly?noredirect=1&lq=1

  # Select map set up
  map = leaflet::createLeafletMap(session, 'map')

  # Here, buildMapAR() is a function customized from buildMap() in Utah's
  # wqTools package that will build a map from prof_sites data using
  # au_poly polygons (here these are lake polygons)
  session$onFlushed(once = T, function() {
    output$map <- leaflet::renderLeaflet({
      buildMapAR_redo(sites = filtered_sitesAR, sites_nodataAR)
    })
  })

  # Table interface:
  output$table_input <- DT::renderDataTable({
    req(sites_table) # Ensure data is available
    DT::datatable(
      sites_table,
      selection = 'single',
      rownames = FALSE,
      filter = 'top',
      options = list(
        scrollY = '500px',
        paging = FALSE,
        scrollX = TRUE,
        dom = "ltipr"
      )
    )
  })

  # Ensure that when switching to the Table tab, the selected site is set
  observeEvent(input$ui_tab, {
    if (input$ui_tab == "Table") {
      # This triggers the selection from the map again (if applicable)
      if (!is.null(input$map_marker_click)) {
        site_click <- input$map_marker_click
        siteid = site_click$id
        reactive_objects$sel_mlid = siteid
      }
    }
  })

  # Map marker click (to identify selected site)
  observe({
    req(profiles_longAR)
    site_click <- input$map_marker_click
    if (is.null(site_click)) {
      return()
    }
    siteid = site_click$id
    reactive_objects$sel_mlid = siteid
  })

  # Observer for table row selection to update plots
  observeEvent(input$table_input_rows_selected, {
    req(sites_table) # Ensure data is available
    selected_row <- input$table_input_rows_selected

    if (length(selected_row) > 0) {
      # Get the SiteID of the selected row
      selected_site <- sites_table[selected_row, "StationID"]
      # Update reactive state to reflect selected site
      reactive_objects$sel_mlid <- selected_site
    }
  })

  # Observer to zoom map to the selected site when a row is clicked in the table
  observeEvent(input$table_input_rows_selected, {
    req(sites_table) # Ensure data is available
    selected_row <- input$table_input_rows_selected

    if (length(selected_row) > 0) {
      # Get the selected site's latitude and longitude
      selected_site <- sites_table[selected_row, ]
      lat <- selected_site$Latitude
      lon <- selected_site$Longitude

      # Zoom the map to the selected site
      leafletProxy("map") %>%
        setView(lng = lon, lat = lat, zoom = 12) # Adjust zoom level as needed
    }
  })

  # Select profiles & date options based on selected site ID
  observe({
    req(reactive_objects$sel_mlid)
    reactive_objects$sel_profiles = profiles_longAR[
      profiles_longAR$SiteID == reactive_objects$sel_mlid,
    ]
    profile_dates = unique(reactive_objects$sel_profiles$Date)
    profile_dates = profile_dates[order(profile_dates)]
    reactive_objects$profile_dates = profile_dates
  })

  # Profile date selection
  output$date_select <- renderUI({
    req(reactive_objects$profile_dates)
    selectInput(
      "date_select",
      "Profile date:",
      choices = reactive_objects$profile_dates,
      selected = max(reactive_objects$profile_dates)
    )
  })

  # NEW date drop downs instead of slider:
  # Render start date dropdown
  output$start_date_select <- renderUI({
    req(reactive_objects$profile_dates)
    date_choices <- reactive_objects$profile_dates
    selectInput(
      "start_date",
      "Start date:",
      choices = date_choices,
      selected = min(date_choices)
    )
  })

  # Render end date dropdown with filtered choices
  output$end_date_select <- renderUI({
    req(reactive_objects$profile_dates, input$start_date)
    date_choices <- reactive_objects$profile_dates

    # Filter dates to only show those after start_date
    valid_end_dates <- date_choices[date_choices >= input$start_date]

    selectInput(
      "end_date",
      "End date:",
      choices = valid_end_dates,
      selected = max(valid_end_dates)
    )
  })

  # Year selection input for site profiles by year
  output$year_select <- renderUI({
    req(reactive_objects$sel_profiles)
    year_choices <- sort(unique(format(
      reactive_objects$sel_profiles$Date,
      "%Y"
    )))
    selectInput(
      "sel_year",
      "Year:",
      choices = year_choices,
      selected = max(year_choices)
    )
  })

  # Parameter selection input for site profiles by parameter-year
  # output$param_select <- renderUI({
  #   req(reactive_objects$sel_profiles)
  #   param_choices <- c("DO (mg/L)", "Temp (°C)", "pH")
  #   selectInput(
  #     "sel_param",
  #     "Parameter:",
  #     choices = param_choices,
  #     selected = "DO (mg/L)"
  #   )
  # })

  # Generate selected aid
  observe({
    req(input$date_select)
    reactive_objects$selectedActID = reactive_objects$sel_profiles[
      reactive_objects$sel_profiles$Date == input$date_select,
      "ActivityIdentifier"
    ][1]
  })

  # Observer for year selection
  observe({
    req(reactive_objects$sel_mlid, input$sel_year)
    reactive_objects$sel_profs_year <- profiles_wideAR[
      profiles_wideAR$SiteID == reactive_objects$sel_mlid &
        format(profiles_wideAR$Date, "%Y") == input$sel_year,
    ]
  })

  # Observer for parameter-year selection
  # observe({
  #   req(reactive_objects$sel_mlid, input$sel_param)
  #   reactive_objects$sel_profs_paramyear <- profiles_wideAR[
  #     profiles_wideAR$SiteID == reactive_objects$sel_mlid,
  #   ]
  # })

  # Profile plot output (uses long data) ----------------------------------------
  output$ind_prof_plot_test <- renderGirafe({
    req(reactive_objects$sel_profiles, reactive_objects$selectedActID)

    one_profile <- reactive_objects$sel_profiles[
      reactive_objects$sel_profiles$ActivityIdentifier ==
        reactive_objects$selectedActID,
    ]

    one_profile <- unique(one_profile[, c(
      "ActivityIdentifier",
      "Date",
      "Parameter",
      "IR_Value",
      "SiteID",
      "Time",
      "Lake_Name",
      "row_id"
    )])

    girafe(
      ggobj = profilePlotAR_test(
        data = one_profile,
        parameter = "Parameter",
        depth = "Depth (m)",
        do = "DO (mg/L)",
        temp = "Temp (°C)",
        pH = "pH",
        value_var = "IR_Value",
        line_no = "Time",
        selected_date = input$date_select
      ),
      options = list(
        opts_toolbar(saveaspng = FALSE),
        opts_hover(css = "fill:red;stroke:black;stroke-width:2px;"),
        opts_selection(type = "multiple")
      )
    )
  })

  # Download plot button for single plot
  # Render and save as a non-interactive ggplot (not ggiraph) for download button:
  output$download_profile_plot <- downloadHandler(
    filename = function() {
      paste0(reactive_objects$sel_mlid, "_", input$date_select, ".png")
    },
    content = function(file) {
      req(reactive_objects$sel_profiles, reactive_objects$selectedActID)
      one_profile <- reactive_objects$sel_profiles[
        reactive_objects$sel_profiles$ActivityIdentifier ==
          reactive_objects$selectedActID,
      ]

      p <- profilePlotAR_test(
        data = one_profile,
        parameter = "Parameter",
        depth = "Depth (m)",
        do = "DO (mg/L)",
        temp = "Temp (°C)",
        pH = "pH",
        value_var = "IR_Value",
        line_no = "Time",
        selected_date = input$date_select
      )

      ggplot2::ggsave(file, plot = p, width = 7, height = 5, dpi = 300)
    }
  )

  # --------------------------------------------------
  # Data table output (uses profiles_Wide)
  # -------------------------------------------------
  observe({
    req(reactive_objects$selectedActID)

    table_data = profiles_wideAR[
      profiles_wideAR$ActivityIdentifier == reactive_objects$selectedActID,
      c(
        "SiteID",
        "Lake_Name",
        "Date",
        "Depth",
        "DO (mg/L)",
        "pH",
        "Temp (°C)",
        "row_id"
      )
    ]
    reactive_objects$table_data = table_data[order(table_data$Depth), ]
  })

  output$profile_table = DT::renderDataTable({
    if (input$plot_tabs == "Individual profiles") {
      req(reactive_objects$table_data)
      dat <- reactive_objects$table_data
      filename <- paste0(reactive_objects$sel_mlid, "_", input$date_select)
    } else if (input$plot_tabs == "Site profiles (all dates)") {
      req(reactive_objects$sel_profs_wide)
      dat <- reactive_objects$sel_profs_wide[, c(
        "SiteID",
        "Lake_Name",
        "Date",
        "Depth",
        "DO (mg/L)",
        "pH",
        "Temp (°C)",
        "row_id"
      )]
      filename <- paste0(reactive_objects$sel_mlid, "_all_dates")
    } else if (input$plot_tabs == "Site profiles by year") {
      req(reactive_objects$sel_profs_year)
      dat <- reactive_objects$sel_profs_year[, c(
        "SiteID",
        "Lake_Name",
        "Date",
        "Depth",
        "DO (mg/L)",
        "pH",
        "Temp (°C)",
        "row_id"
      )]
    } else {
      return(NULL)
    }
    DT::datatable(
      dat,
      selection = 'multiple',
      rownames = TRUE, # Must leave this
      options = list(
        scrollY = '500px',
        paging = FALSE,
        scrollX = TRUE,
        searching = FALSE,
        columnDefs = list(list(visible = FALSE, targets = ncol(dat))) # Hide .row_id
      )
    )
  })

  # Download CSV button for profile data table (uses profiles wide):
  output$download_profile_csv <- downloadHandler(
    filename = function() {
      if (input$plot_tabs == "Individual profiles") {
        paste0(reactive_objects$sel_mlid, "_", input$date_select, ".csv")
      } else if (input$plot_tabs == "Site profiles (all dates)") {
        paste0(reactive_objects$sel_mlid, "_all_dates.csv")
      } else if (input$plot_tabs == "Site profiles by year") {
        paste0(reactive_objects$sel_mlid, "_", input$sel_year, ".csv")
      }
    },
    content = function(file) {
      if (input$plot_tabs == "Individual profiles") {
        dat <- reactive_objects$table_data %>%
          select(-row_id)
      } else if (input$plot_tabs == "Site profiles (all dates)") {
        dat <- reactive_objects$sel_profs_wide[, c(
          "SiteID",
          "Date",
          "Depth",
          "DO (mg/L)",
          "pH",
          "Temp (°C)"
        )]
      } else if (input$plot_tabs == "Site profiles by year") {
        dat <- reactive_objects$sel_profs_year[, c(
          "SiteID",
          "Date",
          "Depth",
          "DO (mg/L)",
          "pH",
          "Temp (°C)"
        )]
      }
      write.csv(dat, file, row.names = FALSE)
    }
  )

  # Site profiles (all dates) plotting - uses profiles wide: ------------------------
  observe({
    req(reactive_objects$sel_mlid, input$start_date, input$end_date)

    reactive_objects$sel_profs_wide = profiles_wideAR[
      profiles_wideAR$SiteID == reactive_objects$sel_mlid &
        profiles_wideAR$Date >= input$start_date &
        profiles_wideAR$Date <= input$end_date,
    ]
  })

  output$site_prof_plot <- renderGirafe({
    req(reactive_objects$sel_profs_wide)
    site_data_wide <- reactive_objects$sel_profs_wide

    girafe(
      ggobj = site_plottingAR_interactive(site_data_wide),
      options = list(
        opts_toolbar(saveaspng = FALSE),
        opts_hover(css = "fill:red;stroke:black;r:3px;")
      )
    )
  })

  # Download plots button for all dates plots
  output$download_site_plot <- downloadHandler(
    filename = function() {
      paste0(reactive_objects$sel_mlid, "_all_dates_plot.png")
    },
    content = function(file) {
      req(reactive_objects$sel_profs_wide)
      site_data_wide <- reactive_objects$sel_profs_wide
      p <- site_plottingAR(site_data_wide) # returns ggplot object
      ggsave(file, plot = p, width = 7, height = 5, dpi = 300)
    }
  )

  # Profiles by year plots ------------------------------------------------------
  output$site_prof_plot_year <- renderGirafe({
    req(reactive_objects$sel_profs_year)
    site_data_wide <- reactive_objects$sel_profs_year

    # TESTING:
    # if (any(site_data_wide$SiteID == "LWHI028")) {
    #   browser()
    # }

    girafe(
      ggobj = site_plottingAR_year_interactive(site_data_wide),
      options = list(
        opts_toolbar(saveaspng = FALSE),
        opts_hover(css = "fill:red;stroke:black;r:3px;")
      )
    )
  })

  # Download plots button for profiles by year
  output$download_site_plot_year <- downloadHandler(
    filename = function() {
      paste0(reactive_objects$sel_mlid, "_", input$sel_year, "_plot.png")
    },
    content = function(file) {
      req(reactive_objects$sel_profs_year)
      site_data_wide <- reactive_objects$sel_profs_year
      p <- site_plottingAR_year(site_data_wide) # static version
      ggsave(file, plot = p, width = 7, height = 5, dpi = 300)
    }
  )

  # Profiles by PARAMETER-Year plots ----------------------------------------------
  # output$site_prof_plot_param_year <- renderPlot({
  #   req(reactive_objects$sel_profs_paramyear, input$sel_param)
  #   site_data_wide <- reactive_objects$sel_profs_paramyear
  #   site_plottingAR_paramyear(site_data_wide, input$sel_param)
  # })

  # Download plots button
  # output$download_site_plot_param_year <- downloadHandler(
  #   filename = function() {
  #     paste0(reactive_objects$sel_mlid, "_", input$sel_param, "_byyear.png")
  #   },
  #   content = function(file) {
  #     req(reactive_objects$sel_profs_paramyear, input$sel_param)
  #     site_data_wide <- reactive_objects$sel_profs_paramyear
  #     png(file, width = 1000, height = 800)
  #     site_plottingAR_paramyear(site_data_wide, input$sel_param)
  #     dev.off()
  #   }
  # )

  #---------------------------------------------------------------
  # Plot point selection observers to highlight table
  #---------------------------------------------------------------
  #---------------------------------------------------------------
  # Plot point selection observers to highlight table
  #---------------------------------------------------------------
  # For individual profiles - plot to table
  observeEvent(input$ind_prof_plot_test_selected, ignoreNULL = FALSE, {
    req(reactive_objects$table_data)
    # If user cleared selection on the plot
    if (
      is.null(input$ind_prof_plot_test_selected) ||
        length(input$ind_prof_plot_test_selected) == 0
    ) {
      DT::dataTableProxy("profile_table") %>%
        DT::selectRows(NULL)
      return()
    }
    # Normal selection behavior
    clicked_row_ids <- as.numeric(input$ind_prof_plot_test_selected)
    table_rows <- which(reactive_objects$table_data$row_id %in% clicked_row_ids)
    DT::dataTableProxy("profile_table") %>%
      DT::selectRows(table_rows)
  })

  # For individual profiles - table to plot
  observeEvent(input$profile_table_rows_selected, ignoreNULL = FALSE, {
    req(reactive_objects$table_data, input$plot_tabs == "Individual profiles")
    clicked_rows <- input$profile_table_rows_selected
    # If user deselects all rows in the table
    if (is.null(clicked_rows) || length(clicked_rows) == 0) {
      session$sendCustomMessage(
        type = "ind_prof_plot_test_set",
        message = character(0)
      )
      return()
    }
    # Normal selection behavior
    selected_row_ids <- reactive_objects$table_data$row_id[clicked_rows]
    session$sendCustomMessage(
      type = "ind_prof_plot_test_set",
      message = as.character(selected_row_ids)
    )
  })

  # For all dates profiles - plot to table
  observeEvent(input$site_prof_plot_selected, ignoreNULL = FALSE, {
    req(reactive_objects$sel_profs_wide)
    # If user cleared selection on the plot
    if (
      is.null(input$site_prof_plot_selected) ||
        length(input$site_prof_plot_selected) == 0
    ) {
      DT::dataTableProxy("profile_table") %>%
        DT::selectRows(NULL)
      return()
    }
    # Normal selection behavior
    clicked_row_ids <- as.numeric(input$site_prof_plot_selected)
    table_rows <- which(
      reactive_objects$sel_profs_wide$row_id %in% clicked_row_ids
    )
    DT::dataTableProxy("profile_table") %>%
      DT::selectRows(table_rows)
  })

  # For all dates profiles - table to plot
  observeEvent(input$profile_table_rows_selected, ignoreNULL = FALSE, {
    req(
      reactive_objects$sel_profs_wide,
      input$plot_tabs == "Site profiles (all dates)"
    )
    clicked_rows <- input$profile_table_rows_selected
    # If user deselects all rows in the table
    if (is.null(clicked_rows) || length(clicked_rows) == 0) {
      session$sendCustomMessage(
        type = "site_prof_plot_set",
        message = character(0)
      )
      return()
    }
    # Normal selection behavior
    selected_row_ids <- reactive_objects$sel_profs_wide$row_id[clicked_rows]
    session$sendCustomMessage(
      type = "site_prof_plot_set",
      message = as.character(selected_row_ids)
    )
  })

  # For yearly profiles - plot to table
  observeEvent(input$site_prof_plot_year_selected, ignoreNULL = FALSE, {
    req(reactive_objects$sel_profs_year)
    # If user cleared selection on the plot
    if (
      is.null(input$site_prof_plot_year_selected) ||
        length(input$site_prof_plot_year_selected) == 0
    ) {
      DT::dataTableProxy("profile_table") %>%
        DT::selectRows(NULL)
      return()
    }
    # Normal selection behavior
    clicked_row_ids <- as.numeric(input$site_prof_plot_year_selected)
    table_rows <- which(
      reactive_objects$sel_profs_year$row_id %in% clicked_row_ids
    )
    DT::dataTableProxy("profile_table") %>%
      DT::selectRows(table_rows)
  })

  # For yearly profiles - table to plot
  observeEvent(input$profile_table_rows_selected, ignoreNULL = FALSE, {
    req(
      reactive_objects$sel_profs_year,
      input$plot_tabs == "Site profiles by year"
    )
    clicked_rows <- input$profile_table_rows_selected
    # If user deselects all rows in the table
    if (is.null(clicked_rows) || length(clicked_rows) == 0) {
      session$sendCustomMessage(
        type = "site_prof_plot_year_set",
        message = character(0)
      )
      return()
    }
    # Normal selection behavior
    selected_row_ids <- reactive_objects$sel_profs_year$row_id[clicked_rows]
    session$sendCustomMessage(
      type = "site_prof_plot_year_set",
      message = as.character(selected_row_ids)
    )
  })

  # ---------------------------------------------------
  # Data notice at bottom of app
  # ----------------------------------------------------
  output$data_notice <- renderUI({
    req(profiles_wideAR)
    latest_date <- max(profiles_wideAR$Date, na.rm = TRUE)
    p(
      paste0(
        "Data available through ",
        latest_date,
        ". Data are typically uploaded on a quarterly basis."
      ),
      style = "text-align: center; font-size: 80%; color: #666666; margin-bottom: 2px;"
    )
  })
}


# Run the application
shinyApp(ui = ui, server = server)
