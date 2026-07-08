#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)
library(tidyverse)
library(here)
library(dbplyr)
library(tidync)
library(DT)
library(stars)
library(shinyjs)
library(shinyFiles)


#Configuration
#sqlDB <- file.choose()
sqlDB <- "/dmidata/projects/klimaatlas/KAPy/testing/KAPy_outputs.sqlite"

#Setup ------------------------------------------------------------------
#Import data tables and close
thisDB <- DBI::dbConnect(RSQLite::SQLite(),
                         dbname=sqlDB,
                         flags=RSQLite::SQLITE_RO)

indList <- 
  thisDB %>% 
  tbl("Indicators") %>% 
  collect() %>% 
  mutate(IndicatorLabel=sprintf("%s - %s",IndicatorCode,IndicatorDescription)) 

areaTbl <- 
  thisDB %>% 
  tbl("Areas") %>% 
  collect() %>% 
  st_as_sf(wkt = "geom_wkt", crs = unique(.$geom_crs)[1])

griddedTbl <- 
  thisDB %>% 
  tbl("view_GriddedFiles") %>% 
  collect() 




# UI ----------------------------------------------------------------------

ui <- fluidPage(
  useShinyjs(),  # Enable shinyjs
  
  titlePanel("KiaPai - A viewer for KAPy"),
  
  div(
    style = "display: flex; align-items: center; gap: 15px;",
    shinyFilesButton("selectDB", "Select Database", 
                     title = "Choose a database file",
                     multiple = FALSE,
                     icon = icon("folder-open")),
    textOutput("filename")
  ),
  
  hr(),
  
  
  fluidRow(
    # Sidebar: Indicator Selection (always visible)
    column(
      width = 3,
      wellPanel(
        h4("Indicator Selection"),
        selectInput("IndicatorCode",
                    "Indicator",
                    choices = setNames(indList$IndicatorCode, nm = indList$IndicatorLabel)),
        selectInput("DatasetCode", "Dataset", choices = ""),
        selectInput("SeasonCode", "Season", choices = ""),
        radioButtons("Delta",
                     "Delta",
                     choices = c("Absolute" = 0, "Change" = 1),
                     selected = 0,
                     inline = TRUE),
        # In your UI, wrap the inputs:
        div(
          id = "scenarioDiv",
          selectInput("ScenarioCode", "Emissions scenario", "")
        ),
        div(
          id = "timeBinDiv",
          selectInput("TimeBinCode", "Time Bin", choices = "")
        )
      ),
      # Wrap area selection in a hidden div
      shinyjs::hidden(
        div(
          id = "areaSelectionDiv",
          wellPanel(
            h4("Area Selection"),
            DTOutput("areaTable"),
            plotOutput("areaplot", width = "100%", height = "300px")
            
          )
        )
      )
    ),
    
    # Main panel: Tabbed content
    column(
      width = 9,
      tabsetPanel(
        id = "mainTabs",  # Give the tabset an ID
        
        # Tab 1: Time series
        tabPanel(
          "Time Series",
          value = "timeseries",  # Give each tab a value
          fluidRow(
            column(
              width = 2,
              wellPanel(
                h4("Plotting options"),
                selectInput("PctLower", "Lower Percentile", choices = ""),
                selectInput("PctMiddle", "Middle Percentile", choices = ""),
                selectInput("PctUpper", "Upper Percentile", choices = "")
                
                # hr(),
                # h4("Download Map"),
                # fluidRow(
                #   column(6, numericInput("downloadWidth", "Width (cm)", value = 20, min = 5, max = 50)),
                #   column(6, numericInput("downloadHeight", "Height (cm)", value = 15, min = 5, max = 50))
                # ),
                # selectInput("downloadFormat", "Format",
                #             choices = c("PNG" = "png", "PDF" = "pdf", "SVG" = "svg")),
                # downloadButton("downloadMap", "Download Map")
              )
              
            ),
            column(
              width = 10,
              plotOutput("timeseries", width = "100%", height = "600px")
            )
          ),
        ),
        
        # Tab 2: Map
        tabPanel(
          "Map",
          value = "map",  # Give each tab a value
          
          fluidRow(
            column(
              width = 2,
              wellPanel(
                h4("Plotting options"),
                radioButtons("DataType",
                             "Plot type",
                             choices = c("Areal data" = "areal",
                                         "Gridded" = "gridded",
                                         "Gridded + Polygons" = "gridpolygons"),
                             selected = "areal",
                             inline = TRUE),
                
                selectInput("ColorPalette",
                            "Colour Palette",
                            choices = c("Viridis" = "viridis",
                                        "Plasma" = "plasma",
                                        "Inferno" = "inferno",
                                        "Magma" = "magma",
                                        "Cividis" = "cividis"))
                
                # hr(),
                # h4("Download Map"),
                # fluidRow(
                #   column(6, numericInput("downloadWidth", "Width (cm)", value = 20, min = 5, max = 50)),
                #   column(6, numericInput("downloadHeight", "Height (cm)", value = 15, min = 5, max = 50))
                # ),
                # selectInput("downloadFormat", "Format",
                #             choices = c("PNG" = "png", "PDF" = "pdf", "SVG" = "svg")),
                # downloadButton("downloadMap", "Download Map")
              )
            ),
            column(
              width = 10,
              plotOutput("map", width = "100%", height = "600px")
            )
          )
        )
        
        
      )
    )
  )
)

# Server ------------------------------------------------------------------

# Define server logic required to draw plot
server <- function(input, output, session) {
  
  # Reactive value for database path ----------------------------------------
  dbPath <- reactiveVal(sqlDB)  # Initialize with default
  
  # Open file dialog when button clicked
  volumes <- c(
    Root = "/",
    Home = fs::path_home(),
    "Working Directory" = getwd(),
    getVolumes()()
  )
  
  shinyFileChoose(input, 
                  "selectDB",
                  roots=volumes,
                  defaultRoot = "Root",
                  defaultPath = dirname(sqlDB),
                  filetypes = c("sqlite", "db"))
  
  observeEvent(input$selectDB, {
    req(is.list(input$selectDB))
    fileSelected <- parseFilePaths(volumes, input$selectDB)
    if (nrow(fileSelected) > 0) {
      dbPath(as.character(fileSelected$datapath))
    }
  })
  
  
  # Display path
  output$filename <- renderText({
    paste("Current database:", dbPath())
  })
  
  # Reactive database connection --------------------------------------------
  thisDB <- reactive({
    DBI::dbConnect(RSQLite::SQLite(),
                   dbname = dbPath(),
                   flags = RSQLite::SQLITE_RO)
  })
  
  # Reactive data tables (re-fetch when DB changes) -------------------------
  indList <- reactive({
    thisDB() %>% 
      tbl("Indicators") %>% 
      collect() %>% 
      mutate(IndicatorLabel = sprintf("%s - %s", IndicatorCode, IndicatorDescription))
  })
  
  griddedTbl <- reactive({
    thisDB() %>% 
      tbl("view_GriddedFiles") %>% 
      collect()
  })
  
  # Reactive to check if Areas table exists
  hasAreasTable <- reactive({
    tables <- DBI::dbListTables(thisDB())
    "Areas" %in% tables
  })
  
  # Safe areaTbl reactive
  areaTbl <- reactive({
    req(hasAreasTable())  # Only proceed if table exists
    
    if (!hasAreasTable()) {
      return(NULL)
    }
    
    thisDB() %>% 
      tbl("Areas") %>% 
      collect() %>% 
      st_as_sf(wkt = "geom_wkt", crs = unique(.$geom_crs)[1])
  })
  
  # Observer to disable areal-related features when Areas table is missing -------------------------
  observe({
    if (!hasAreasTable()) {
      # Update DataType radio buttons to remove areal options
      updateRadioButtons(session, "DataType",
                         choices = c("Gridded" = "gridded"),
                         selected = "gridded")
      
      # Optionally show a notification
      showNotification("Areas table not found - areal features disabled", 
                       type = "warning", duration = 5)
    } else {
      # Restore full functionality
      updateRadioButtons(session, "DataType",
                         choices = c("Areal data" = "areal",
                                     "Gridded" = "gridded",
                                     "Gridded + Polygons" = "gridpolygons"),
                         selected = "areal")
      
      
    }
  })
  
  
  
  # Update indicator choices when DB changes --------------------------------
  observe({
    req(indList())
    updateSelectInput(session, "IndicatorCode",
                      choices = setNames(indList()$IndicatorCode, 
                                         nm = indList()$IndicatorLabel))
  })
  
  # Indicator metadata ------------------------------------------------------
  indMetadat <- eventReactive(input$IndicatorCode, {
    req(input$IndicatorCode)
    thisDB() %>%
      tbl("view_ArealEnsembleStatistics") %>%
      filter(IndicatorCode == input$IndicatorCode) %>%
      collect()
  })
  
  # Observers for indicator selection updates ------------------------------------------
  observeEvent(input$IndicatorCode, {
    md <- indMetadat()
    updateSelectInput(inputId = "DatasetCode", choices = unique(md$DatasetCode))
    updateSelectInput(inputId = "SeasonCode", choices = unique(md$SeasonCode))
    updateSelectInput(inputId = "ScenarioCode", choices = unique(md$ScenarioCode))
    updateSelectInput(inputId = "TimeBinCode", choices = unique(md$TimeBinCode))
  })
  
  observeEvent(input$DatasetCode, {
    req(input$DatasetCode)
    md <- indMetadat() %>% 
      filter(DatasetCode == input$DatasetCode)
    updateSelectInput(inputId = "SeasonCode", choices = unique(md$SeasonCode))
    updateSelectInput(inputId = "ScenarioCode", choices = unique(md$ScenarioCode))
    updateSelectInput(inputId = "TimeBinCode", choices = unique(md$TimeBinCode))
  })
  
  # Area table --------------------------------------------------------------
  output$areaTable <- renderDT({
    datatable(areaTbl() %>% 
                st_drop_geometry() %>% 
                select(-geom_crs),
              selection = list(mode = "single", selected = 1),
              options = list(scrollY = "300px",
                             scrollX = TRUE,
                             paging = FALSE))
  })
  
  output$areaplot <- renderPlot(bg="transparent",{
    req(input$areaTable_rows_selected)
    allAreas <- areaTbl()
    selectedArea <- allAreas[input$areaTable_rows_selected, ]
    ggplot()+
      geom_sf(data=allAreas)+
      geom_sf(data=selectedArea,fill="red")+
      theme_void()+
      theme(panel.background = element_rect(fill = "transparent",colour=NA))       
  })
  
  
  # Tab switching logic -----------------------------------------------------
  observeEvent(input$mainTabs, {
    if (input$mainTabs == "timeseries") {
      shinyjs::hide("scenarioDiv")
      shinyjs::hide("timeBinDiv")
      if (hasAreasTable()) {
        shinyjs::show("areaSelectionDiv")
      }
    } else {
      shinyjs::show("scenarioDiv")
      shinyjs::show("timeBinDiv")
      shinyjs::hide("areaSelectionDiv")
    }
  })
  
  # Gridded NC reactive -----------------------------------------------------
  griddedNc <- reactive({
    req(input$DatasetCode, input$ScenarioCode, input$IndicatorCode)
    
    thisPath <- griddedTbl() %>% 
      filter(DatasetCode == input$DatasetCode,
             ScenarioCode == input$ScenarioCode,
             IndicatorCode == input$IndicatorCode,
             PipelineStepCode == "ensstats") %>% 
      pull(Path)
    
    req(length(thisPath) == 1)
    
    tidync(file.path(dirname(dbPath()), thisPath))
  })
  
  # Caption text reactive -----------------------------------
  captionText <- reactive({
    # Line 1: Indicator, Dataset, Season
    line1_parts <- c(
      paste("Indicator:", input$IndicatorCode),
      paste("Dataset:", input$DatasetCode),
      paste("Season:", input$SeasonCode)
    )
    
    line1 <- paste(line1_parts, collapse = "  |  ")
    
    # Line 2: Delta, Area (timeseries only), Scenario/Time bin or Percentiles
    if (input$Delta == 1) {
      line2_parts <- c("Change from baseline")
    } else {
      line2_parts <- c("Absolute values")
    }
    
    if (input$mainTabs == "map") {
      line2_parts <- c(line2_parts,
                       paste("Scenario:", input$ScenarioCode),
                       paste("Time period:", input$TimeBinCode))
    }
    
    if (input$mainTabs == "timeseries") {
      if (hasAreasTable() && !is.null(input$areaTable_rows_selected)) {
        selectedArea <- areaTbl()[input$areaTable_rows_selected, ]$AreaKey
        line2_parts <- c(line2_parts, paste("AreaKey:", selectedArea))
      }
      
      line2_parts <- c(line2_parts,
                       paste("Percentiles:", input$PctLower, "/", input$PctMiddle, "/", input$PctUpper))
    }
    
    line2 <- paste(line2_parts, collapse = "  |  ")
    
    # Line 3: Database path (always separate)
    line3 <- paste("Database:", dbPath())
    
    # Combine: timeseries merges line1+line2, map keeps all separate
    if (input$mainTabs == "timeseries") {
      paste(paste(line1, line2, sep = "  |  "), line3, sep = "\n")
    } else {
      paste(line1, line2, line3, sep = "\n")
    }
  })
  
  
  
  # Map plot reactive -------------------------------------------------------
  mapPlot <- reactive({
    
    if (input$DataType == "areal") {
      # Areal data to plot
      indDat <-
        indMetadat() %>% 
        filter(DatasetCode == input$DatasetCode,
               SeasonCode == input$SeasonCode,
               ScenarioCode == input$ScenarioCode,
               TimeBinCode == input$TimeBinCode,
               Delta == input$Delta,
               Percentile == 50,
               StatisticTypeCode == "mean")
      
      pltDat <- full_join(areaTbl(), indDat, by = "AreaKey")
      
      g <- ggplot() +
        geom_sf(pltDat, mapping = aes(fill = Value)) +
        scale_fill_viridis_b(option = input$ColorPalette, n.breaks = 5) +
        theme(panel.grid = element_blank(),
              axis.ticks = element_blank(),
              axis.text = element_blank(),
              legend.position = "right",
              legend.title = element_text(hjust = 0, face = "bold"),
              legend.title.position = "top") +
        labs(x = "", y = "", fill = "",caption=captionText())
      
    } else {
      # Gridded data to plot
      thisGridded <- 
        griddedTbl() %>% 
        filter(DatasetCode == input$DatasetCode,
               ScenarioCode == input$ScenarioCode,
               IndicatorCode == input$IndicatorCode,
               PipelineStepCode == "ensstats") %>% 
        pull(Path)
      
      nc <- griddedNc()
      
      
      spatial.names <- hyper_dims(nc) %>% 
        filter(!(name %in% c("percentiles", "seasonID", "periodID"))) %>% 
        pull(name)
      
      if(input$Delta==0) {
        variable.name="indicator_percentiles"
      } else {
        variable.name="delta_percentiles"
      }
      ncDat <- 
        nc %>% 
        activate(variable.name) %>% 
        hyper_tibble() %>% 
        filter(seasonID == input$SeasonCode,
               periodID == input$TimeBinCode,
               percentiles == 50) %>% 
        select(-seasonID, -percentiles, -periodID) %>% 
        mutate(across(where(is.character), as.numeric))
      
      g <- ggplot() +
        geom_raster(ncDat, mapping = aes(x = .data[[spatial.names[1]]],
                                         y = .data[[spatial.names[2]]],
                                         fill = .data[[variable.name]])) +
        scale_fill_viridis_c(option = input$ColorPalette, n.breaks = 5) +
        theme(panel.grid = element_blank(),
              axis.ticks = element_blank(),
              axis.text = element_blank(),
              legend.position = "right",
              legend.title = element_text(hjust = 0, face = "bold"),
              legend.title.position = "top") +
        labs(x = "", y = "", fill = "",caption=captionText())
      
      if (input$DataType == "gridpolygons") {
        g <- g +
          geom_sf(data = areaTbl(), fill = NA, colour = "black", linewidth = 0.3) 
      }
      if(hasAreasTable()) {
        g <- g +
          coord_sf(crs = st_crs(areaTbl()), expand = FALSE) 
      } else {
        g <- g +
          coord_quickmap(expand = FALSE)
        
      }
      
    }
    
    g
  })
  
  output$map <- renderPlot(height = "auto", res = 96, {
    mapPlot()
  })
  
  # Observators and setup for time series plot---------------------------
  
  observeEvent(indMetadat(), {
    pcts <- indMetadat() %>%
      pull(Percentile) %>%
      unique() %>%
      sort()
    
    # Set sensible defaults if available
    lower_default <- if (10 %in% pcts) 10 else min(pcts)
    middle_default <- if (50 %in% pcts) 50 else median(pcts)
    upper_default <- if (90 %in% pcts) 90 else max(pcts)
    
    updateSelectInput(session, "PctLower", choices = pcts, selected = lower_default)
    updateSelectInput(session, "PctMiddle", choices = pcts, selected = middle_default)
    updateSelectInput(session, "PctUpper", choices = pcts, selected = upper_default)
  })
  
  
  
  # Time series plot--------------------------------------------------------
  output$timeseries <- renderPlot(res=96,{
    # Only require area selection if Areas table exists
    if (hasAreasTable()) {
      req(input$areaTable_rows_selected)
      selectedArea <- areaTbl()[input$areaTable_rows_selected, ]$AreaKey
    } else {
      selectedArea <- NULL
    }
    
    req(input$PctLower, input$PctMiddle, input$PctUpper)
    
    # Get selected areas and percentiles
    pctLower <- as.numeric(input$PctLower)
    pctMiddle <- as.numeric(input$PctMiddle)
    pctUpper <- as.numeric(input$PctUpper)
    
    #Filter data
    thisDat <-
      indMetadat() %>%
      filter(DatasetCode == input$DatasetCode,
             SeasonCode == input$SeasonCode,
             Delta == input$Delta,
             StatisticTypeCode == "mean",
             Percentile %in% c(pctLower, pctMiddle, pctUpper))
    
    # Only filter by area if one is selected
    if (!is.null(selectedArea)) {
      thisDat <- thisDat %>% filter(AreaKey == selectedArea)
    }
    
    req(nrow(thisDat) > 0)
    
    #Then pivot to a long format
    thisDat <-
      thisDat %>% 
      select(-id) %>% 
      pivot_wider(names_from = "Percentile",
                  names_prefix = "Pct",
                  values_from = "Value")
    
    
    # Build column names dynamically
    colLower <- paste0("Pct", pctLower)
    colMiddle <- paste0("Pct", pctMiddle)
    colUpper <- paste0("Pct", pctUpper)
    
    #We need some logic here to handle the situation where timebinning is based on
    #years rather than periods. In the second case there will be text in the TimeBinDescription, in the first
    #case it will NA. 
    if(all(is.na(thisDat$TimeBinDescription))) {
      try(thisDat$TimeBinCode <- as.Date(thisDat$TimeBinCode), silent = TRUE)
      xaxis.is.date <- TRUE
    } else {
      xaxis.is.date <- FALSE
    }
    
    # Make plot
    indInfo <- indList() %>% filter(IndicatorCode == input$IndicatorCode)

    g <- ggplot(thisDat)
    
    if (input$Delta != 0) {
      g <- g + geom_hline(yintercept = 0)
    }
    
    if (xaxis.is.date) {
      g <- g +
        geom_pointrange(aes(x = TimeBinCode,
                            y = .data[[colMiddle]],
                            ymin = .data[[colLower]],
                            ymax = .data[[colUpper]],
                            colour = ScenarioCode))  # 30 days offset
      
      
    } else {
      
      g <- g +
        geom_boxplot(mapping = aes(x = TimeBinCode,
                                   group = interaction(TimeBinCode, ScenarioCode),
                                   
                                   upper = .data[[colUpper]],
                                   lower = .data[[colLower]],
                                   middle = .data[[colMiddle]],
                                   fill = ScenarioCode,
                                   ymin = .data[[colLower]],
                                   ymax = .data[[colUpper]]),
                     stat = "identity",
                     colour = NA,
                     alpha = 0.5,
                     width = 0.5) +
        geom_boxplot(mapping = aes(x = TimeBinCode,
                                   group = interaction(TimeBinCode, ScenarioCode),
                                   upper = .data[[colMiddle]],
                                   lower = .data[[colMiddle]],
                                   middle = .data[[colMiddle]],
                                   colour = ScenarioCode,
                                   fill = ScenarioCode,
                                   ymin = .data[[colMiddle]],
                                   ymax = .data[[colMiddle]]),
                     stat = "identity",
                     width = 0.5) 
    }
    g <- 
      g+
      theme_bw() +
      labs(title = "", x = "", y = indInfo$IndicatorLabel,caption = captionText()) +
      theme(legend.position = "bottom",
            legend.title = element_text(hjust = 0.5, face = "bold"),
            legend.title.position = "top",
            axis.title.x = element_text(vjust = -1.5),
            panel.grid.major.x = element_blank())    
    g
  })
  
  
  # Download handler --------------------------------------------------------
  output$downloadMap <- downloadHandler(
    filename = function() {
      paste0("map_", input$IndicatorCode, "_", input$SeasonCode, "_", 
             input$TimeBinCode, ".", input$downloadFormat)
    },
    content = function(file) {
      width_in <- input$downloadWidth / 2.54
      height_in <- input$downloadHeight / 2.54
      
      ggsave(file, 
             plot = mapPlot(), 
             width = width_in, 
             height = height_in, 
             dpi = 300,
             device = input$downloadFormat)
    }
  )
  
  # Debug export ------------------------------------------------------------
  observe({
    .GlobalEnv$input <- reactiveValuesToList(input)
    .GlobalEnv$indMetadat <- indMetadat()
    .GlobalEnv$areaTbl <- areaTbl()
  })
}





# Run the application 
shinyApp(ui = ui, server = server)
