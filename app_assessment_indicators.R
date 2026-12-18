# Define UI for the module
moduleAssessmentIndicatorsUI <- function(id) {
  ns <- NS(id)
  
  tabPanel("Indicator score",
    tagList(
      layout_sidebar(fg = "black", 
        sidebar = bslib::sidebar(width = 300, fg = "black", open = TRUE,
          selectInput(
            inputId = ns("assessmentSelect"),
            label = "Select Assessment Period:",
            choices = c("Select assessment" = "", assessment_periods),
            selected = ""
          ),
          uiOutput(ns("indicatorSelector")),
          radioButtons(inputId = ns("confidence"),
            "Select confidence measure:",
            choices = c("Confidence" = "C_Class",
                                   "Temporal Confidence" = "TC_Class",
                                   "Spatial Confidence" = "SC_Class")),
          sliderInput(ns("map_display_size"), label = "Map size (% Screen Height)", min = 0, max = 100, value = 50), 
          checkboxInput(ns("show_legend"), "Show Legend", value = TRUE),
          downloadButton(ns("downloadAssessmentIndicators"), "Download"),
          conditionalPanel(
            condition = "input.results_view === 'Data'", ns = ns,
            accordion(open=TRUE,
              accordion_panel(title = "Customise Table ",
                              uiOutput(ns("indicator_cols_ui"))
                ),
              accordion_panel("Glossary", DTOutput(ns("glossary")))
            )
          )
        ), 
        uiOutput(ns("main_panel"))
      )
  )
  )
}

# Define server logic for the module
moduleAssessmentIndicatorsServer <- function(id, shared_state, glossary, run_assessment) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observe({
      shinyjs::toggleState(
        "downloadAssessmentIndicators",
        condition = !is.null(shared_state$assessment)
      )
      shinyjs::toggleState(
        "assessmentSelect",
        condition = !isTRUE(shared_state$assessment_running) &&
          !isTRUE(shared_state$assessment_loading)
      )
    })

    observeEvent(input$assessmentSelect, {
      if (isTRUE(shared_state$assessment_running) ||
          isTRUE(shared_state$assessment_loading)) {
        updateSelectInput(session, "assessmentSelect",
                          selected = shared_state$requested_assessment)
        return()
      }
      assessment <- input$assessmentSelect
      if (!identical(assessment, shared_state$requested_assessment)) {
        run_assessment(assessment)
      }
    }, ignoreInit = TRUE)
    
    observeEvent(shared_state$requested_assessment, {
      selected <- if (is.null(shared_state$requested_assessment)) "" else shared_state$requested_assessment
      if (!identical(input$assessmentSelect, selected)) {
        updateSelectInput(session, "assessmentSelect", selected = selected)
      }
    }, ignoreNULL = FALSE)
    
    
    file_paths_assessment_indicators <- reactive({
      if(!is.null(shared_state$assessment)){
        assessment_data_path(shared_state$assessment, "Assessment_Indicator.csv.gz")
      }
    })

    indicator_data <- reactive({
      req(!is.null(shared_state$assessment))
      shared_state$results_version
        fread(file_paths_assessment_indicators()) %>% 
          mutate(across(where(is.double), ~ round(.x, 2)))
    })
    
    output$indicatorSelector <- renderUI({
      req(indicator_data())
      indicators <- unique(indicator_data()[, .(IndicatorID, CategoryID, Name)])
      indicators <- indicators[order(IndicatorID, Name)]
      indicator_choices <- stats::setNames(
        indicators$Name,
        ifelse(!is.na(indicators$CategoryID), paste0("* ", indicators$Name), indicators$Name)
      )
      selectInput(session$ns("indicator"), "Select Indicator:", choices = indicator_choices)
    })

    units <- reactive({
      req(!is.null(shared_state$assessment))
      shared_state$results_version
      sf::read_sf(assessment_data_path(shared_state$assessment, "Units.shp"), stringsAsFactors = TRUE)
    })
    
    indicator_shape <- reactive({
      shiny::validate(
        need(!is.null(shared_state$assessment), "No assessment selected"),
        need(!is.null(units()), "Units not available")
      )
      req(units(), indicator_data())
      
      dat <- merge(select(units(), UnitID), indicator_data(), all.x = TRUE)
    })

    plot_data_sf <- reactive({
      if(!is.null(input$indicator)){
        dplyr::filter(indicator_shape(), Name == input$indicator) %>% 
            mutate(across(where(is.double), ~ round(.x, 2)))
      }
    })
        
    output$map1 <- renderLeaflet({
      req(plot_data_sf())
      req(nrow(plot_data_sf()) >0)
      
      plot_dat <- plot_data_sf()
      
      # Transform the spatial data to WGS84
      plot_dat <- st_transform(plot_dat, crs = 4326)
      

        plot_dat$EQRS_Class <- factor(st_drop_geometry(plot_dat)[["EQRS_Class"]], 
                                     levels = eqrs_levels, ordered = TRUE)
          
        pal <- colorFactor(eqrs_palette, plot_dat$EQRS_Class)
     
        label_text <- make_indicator_hovertext_content(plot_data = plot_dat, output = "EQRS", confidence = NULL, var = input$indicator)
        
        leaflet_map <- 
          leaflet(plot_dat, 
                  options = leafletOptions(
                    attributionControl=FALSE)) %>%
          enableTileCaching() %>%
          addProviderTiles(providers$Esri.WorldImagery,
                           options=tileOptions(useCache=TRUE,crossOrigin=TRUE)) %>%  
          addPolygons(
            fillColor = ~pal(plot_dat[["EQRS_Class"]]),
            stroke = TRUE, 
            fillOpacity = 0.9, 
            color = "black", 
            weight = 0.3,
            label = lapply(label_text, htmltools::HTML),
            labelOptions = labelOptions(
              style = list("font-weight" = "normal", padding = "3px 8px"),
              textsize = "13px",
              direction = "auto"
            )
          ) 

        if(input$show_legend) {
          leaflet_map <- leaflet_map %>%
            addLegend(
            position = "bottomright",
            pal = pal,
            values = plot_dat[["EQRS_Class"]],
            title = "Eutrophication Status",
            opacity = 1)
        }
        leaflet_map
      })
    
    output$map2 <- renderLeaflet({
      req(plot_data_sf())
      req(input$confidence)
      plot_dat <- plot_data_sf()
      
      # Transform the spatial data to WGS84
      plot_dat <- st_transform(plot_dat, crs = 4326)
      
      if (nrow(plot_dat) > 0) {
        
          plot_dat[[input$confidence]] <- factor(st_drop_geometry(plot_dat)[[input$confidence]], 
                                              levels = c_levels, ordered = TRUE)
          
          pal <- colorFactor(c_palette, plot_dat[[input$confidence]])
          label_text <- make_indicator_hovertext_content(plot_data = plot_dat, output = "C", confidence = input$confidence, var = input$indicator)
          
        leaflet_map <- 
          leaflet(plot_dat, 
                  options = leafletOptions(
                    attributionControl=FALSE)) %>%
          enableTileCaching() %>%
          addProviderTiles(providers$Esri.WorldImagery,
                           options=tileOptions(useCache=TRUE,crossOrigin=TRUE)) %>% 
          addPolygons(
            fillColor = ~pal(plot_dat[[input$confidence]]),
            stroke = TRUE, 
            fillOpacity = 0.9, 
            color = "black", 
            weight = 0.3,
            label = lapply(label_text, htmltools::HTML),
            labelOptions = labelOptions(
              style = list("font-weight" = "normal", padding = "3px 8px"),
              textsize = "13px",
              direction = "auto"
            )
          ) 
          
          if(input$show_legend) {
            leaflet_map <-  
              leaflet_map %>% 
                addLegend(
                position = "bottomright",
                pal = pal,
                values = plot_dat[[input$confidence]],
                title = case_when(input$confidence == "C_Class" ~ "Confidence",
                                  input$confidence == "TC_Class" ~ "Temporal Confidence",
                                  input$confidence == "SC_Class" ~ "Spatial Confidence"),
                opacity = 1)
          }
        leaflet_map
      }
    })
    
    output$downloadAssessmentIndicators <- shiny::downloadHandler(
      filename = function () {
        stringr::str_remove(file_paths_assessment_indicators(), pattern = "../")
      },
      content = function(file) {
        file.copy(file_paths_assessment_indicators(), file)
      }
    )
    
      starting_columns <- c("Code.x", "Description", "Name", "Parameters", "Metric", "Units", "Period", "N", "ES", "ET", "STC", "TC_Class", "SSC", "SC_Class", "C", "C_Class", "EQRS", "EQRS_Class")
    
      output$indicator_cols_ui <- renderUI({
      req(!is.null(indicator_data()))

      selectizeInput(ns("indicator_cols"), multiple = T, "Adjust table columns", choices = sort(colnames(indicator_data())), selected = starting_columns)
    })
    
    output$glossary <- renderDT({
      names(glossary) <- stringr::str_to_title(names(glossary))
      datatable(glossary[], 
                options = list(dom = 'ftp', 
                               paging = T,  
                               ordering = T,
                               info = FALSE
                ), rownames = F)
    })
    
    output$data <- renderDT({
      req(indicator_data())
      req(input$indicator_cols)
      display_cols <- intersect(colnames(indicator_data()), input$indicator_cols)
      dat <- indicator_data()[indicator_data()$Name == input$indicator, ..display_cols]
      tool_tips <- prepare_tooltips_with_fallback(column_names = colnames(dat), glossary)
      
      datatable(dat, 
                colnames = tool_tips,
                escape = FALSE,
                filter = 'top', 
                extensions = 'FixedColumns', 
                rownames = F,
                options = list(
                  scrollX = TRUE,
                  fixedColumns = list(leftColumns = 1),
                  fnDrawCallback = htmlwidgets::JS(
                    "function() { $('[data-toggle=\"tooltip\"]').tooltip(); }"
                  )))
    })
    
    
    output$main_panel <- renderUI({
      if (is.null(shared_state$assessment)) return(NULL)
      tabsetPanel(
        id = ns("results_view"), selected = isolate(input$results_view),
        tabPanel("Maps",
          fluidRow(class = "mx-0",
            column(width = 6,
                   card(style = paste0("height: ", input$map_display_size*0.95, "vh;"),
                        full_screen = T,
                        card_header("Status",class = "bg-primary py-1 px-3"),
                        card_body(padding = 0,
                                  assessment_map_output(ns("map1"), shared_state$assessment, height = "100%")))
                   ),
            column(width = 6,
                   card(style = paste0("height: ", input$map_display_size*0.95, "vh;"),
                        full_screen = T,
                        card_header("Confidence",
                                    ,class = "bg-primary py-1 px-3"),
                        card_body(padding = 0,
                        assessment_map_output(ns("map2"), shared_state$assessment, height = "100%")))
            )
          )
        ),
        tabPanel("Data",
          card(min_height = "100vh",
               full_screen = T,
               DTOutput(ns("data")) %>% withSpinner())
        )
      )
    })
  })
}
