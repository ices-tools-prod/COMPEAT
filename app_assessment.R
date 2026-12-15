# Define UI for the module
moduleAssessmentUI <- function(id) {
  ns <- NS(id)

  tagList(
    layout_sidebar(fg = "black", 
      sidebar = bslib::sidebar(width = 300, fg = "black", open = TRUE,
                               selectInput(
                                 inputId = ns("assessmentSelect"),
                                 label = "Select Assessment Period:",
                                 choices = c("Select assessment" = "", assessment_periods),
                                 selected = ""
                               ),
        actionButton(ns("recalculate"), "Recalculate assessment..."),
        selectInput(
          inputId = ns("category"),
          label = "Select Assessment Category:",
          choices = c(
            "Overall Assessment" = 0,
            "Nutrient levels: Nitrogen" = 11,
            "Nutrient levels: Phosphorus" = 12,
            "Direct effects" = 2,
            "Indirect effects" = 3)),
        checkboxInput(ns("show_legend"), "Show Legend", value = TRUE),
        sliderInput(ns("map_display_size"), label = "Map size (% Screen Height)", min = 0, max = 100, value = 50), 
        shiny::downloadButton(ns("downloadAssessmentFile"), "Download")
      ),
      uiOutput(ns("main_panel"))
    )
  )
}

# Define server logic for the module
moduleAssessmentServer <- function(id, shared_state, glossary, run_assessment) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    recalculation_assessment <- NULL

    observe({
      shinyjs::toggleState(
        "downloadAssessmentFile",
        condition = !is.null(shared_state$assessment)
      )
      shinyjs::toggleState(
        "assessmentSelect",
        condition = !isTRUE(shared_state$assessment_running) &&
          !isTRUE(shared_state$assessment_loading)
      )
      shinyjs::toggleState(
        "recalculate",
        condition = !is.null(shared_state$requested_assessment) &&
          nzchar(shared_state$requested_assessment) &&
          !isTRUE(shared_state$assessment_running) &&
          !isTRUE(shared_state$assessment_loading)
      )
    })

    observeEvent(input$recalculate, {
      req(shared_state$requested_assessment)
      if (isTRUE(shared_state$assessment_running) ||
          isTRUE(shared_state$assessment_loading)) return()
      recalculation_assessment <<- shared_state$requested_assessment
      showModal(modalDialog(
        title = paste("Recalculate", recalculation_assessment, "?"),
        "This will download all configured input files again and recalculate all results, without reusing local or S3 results. Existing downloaded inputs will be replaced.",
        tags$p("Successful results will become current. Existing S3 archives are preserved. Other users viewing this assessment will also receive the new results."),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirmRecalculate"), "Recalculate")
        )
      ))
    })

    observeEvent(input$confirmRecalculate, {
      req(recalculation_assessment)
      assessment <- recalculation_assessment
      recalculation_assessment <<- NULL
      removeModal()
      if (!identical(assessment, shared_state$requested_assessment)) {
        showNotification("The selected period changed. Reopen the recalculation confirmation.",
                         type = "warning", duration = 10)
        return()
      }
      run_assessment(assessment, force_recalculate = TRUE)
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
    
    
    file_paths_assessment <- reactive({
      req(!is.null(shared_state$assessment))
      assessment_data_path(shared_state$assessment, "Assessment.csv.gz")
    })

    name_schema <- c("11" = "Nitrogen", 
                     "12" = "Phosphorus", 
                     "2" = "Direct Effects",
                     "3" = "Indirect Effects")
    
    assessment_data <- reactive({
      req(!is.null(shared_state$assessment))
      shared_state$results_version
      fread(file_paths_assessment())
    }) 
    
    units <- reactive({
      req(!is.null(shared_state$assessment))
      shared_state$results_version
      sf::read_sf(assessment_data_path(shared_state$assessment, "Units.shp"), stringsAsFactors = TRUE)
    }) 
    
    var <- reactive({
      switch(input$category,
             "0" = "All",
             "11" = "Nitrogen", 
             "12" = "Phosphorus", 
             "2" = "Direct Effects",
             "3" = "Indirect Effects")
    })
    
    merged_data <- reactive({
      shiny::validate(
        need(!is.null(shared_state$assessment), "No assessment selected"),
        need(!is.null(units()), "Units not available")
      )
      req(units(), assessment_data())
      
      dat <- merge(select(units(), UnitID), assessment_data(), all.x = TRUE)
      new_names <- str_replace_all(names(dat), name_schema)
      names(dat) <- new_names
      
      if(var() != "All") {
        cols_for_display <- stringr::str_subset(names(dat), var()) 
        dat <- dat %>% dplyr::select(Code, Description, all_of(cols_for_display)) %>% 
          dplyr::relocate(contains("C_"), .after = last_col())
        
      } else {
        cols_for_display <- c("NE", "EQR", "EQRS", "EQRS_Class", "NC", "C", "C_Class")
        dat <- dat %>% dplyr::select(Code, Description, all_of(cols_for_display)) 
      }
        dat <- dat %>% mutate(across(where(is.double), ~ round(.x, digits = 2)))
    })
    
    output$map1 <- renderLeaflet({
      req(merged_data())
      plot_dat <- merged_data()
      
        plot_dat <- st_transform(plot_dat, crs = 4326)
        type_lower <- "eqrs"
        type <- "EQRS"
        category <- input$category
        
        if(category == "0") {
          display_col <- paste(type, "Class", sep = "_")
        } else {
          display_col <- paste(type, var(), "Class", sep = "_")
        }


        plot_dat[[display_col]] <- factor(st_drop_geometry(plot_dat)[[display_col]], 
                                   levels = get(paste0(type_lower, "_levels")), ordered = TRUE)
        
        pal <- colorFactor(get(paste0(type_lower, "_palette")), plot_dat[[display_col]])
        label_text <- make_assessment_hovertext_content(plot_data = plot_dat, output = type, category = category, var = var)
          
        
        leaflet_map <- 
          leaflet(plot_dat, 
                  options = leafletOptions(
                    attributionControl=FALSE)) %>%
          enableTileCaching() %>%
          addProviderTiles(providers$Esri.WorldImagery,
                           options=tileOptions(useCache=TRUE,crossOrigin=TRUE)) %>%  
          addPolygons(
            fillColor = ~pal(get(display_col)),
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
              values = plot_dat[[display_col]],
              title = case_when(type == "EQRS" ~ "Status",
                                type == "C" ~ "Confidence"),
              opacity = 1
            )
        }
        leaflet_map
    }) 
    
    output$map2 <- renderLeaflet({
      req(merged_data())
      plot_dat <- merged_data()
      
      if (nrow(plot_dat) > 0) {
        # validate(
        #   need(c("EQRS_Class", "EQRS_11_Class", "EQRS_12_Class", "EQRS_2_Class", "EQRS_3_Class", "C_Class", "C_11_Class", "C_12_Class", "C_2_Class", "C_3_Class") %in% colnames(plot_dat), message = 'Check that columns "EQRS_Class", "EQRS_11_Class", "EQRS_12_Class", "EQRS_2_Class", "EQRS_3_Class", "C_Class", "C_11_Class", "C_12_Class", "C_2_Class", "C_3_Class" are present within the data')
        # )
        plot_dat <- st_transform(plot_dat, crs = 4326)
        type_lower <- "c"
        type <- "C"
        category <- input$category
        
        if(category == "0") {
          display_col <- paste(type, "Class", sep = "_")
        } else {
          display_col <- paste(type, var(), "Class", sep = "_")
        }


        plot_dat[[display_col]] <- factor(st_drop_geometry(plot_dat)[[display_col]], 
                                   levels = get(paste0(type_lower, "_levels")), ordered = TRUE)
        
        pal <- colorFactor(get(paste0(type_lower, "_palette")), plot_dat[[display_col]])
        
        label_text <- make_assessment_hovertext_content(plot_data = plot_dat, output = type, category = category, var = var)
          
        leaflet_map <- 
          leaflet(plot_dat, 
                  options = leafletOptions(
                    attributionControl=FALSE)) %>%
          enableTileCaching() %>%
          addProviderTiles(providers$Esri.WorldImagery,
                           options=tileOptions(useCache=TRUE,crossOrigin=TRUE)) %>%  
          addPolygons(
            fillColor = ~pal(get(display_col)),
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
            values = plot_dat[[display_col]],
            title = case_when(type == "EQRS" ~ "Eutrophication Status",
                              type == "C" ~ "Confidence Level"),
            opacity = 1
          )
        }
        leaflet_map
      }
    })
    
    dt_data <- reactive({
      req(!is.null(merged_data()))
      dat <- st_drop_geometry(merged_data())
      
    })
    
    output$assessmentTable <- renderDT({
      req(!is.null(dt_data()))
      
      dat <- dt_data()
      tool_tips <- prepare_tooltips_with_fallback(column_names = colnames(dat), glossary)
      
      datatable(
        data = dat, 
        colnames = tool_tips,
        escape = FALSE,
        filter = 'top',
        extensions = 'FixedColumns',
        options = list(
          scrollX = TRUE,
          fixedColumns = list(leftColumns = 2),
          fnDrawCallback = htmlwidgets::JS(
            "function() { $('[data-toggle=\"tooltip\"]').tooltip(); }"
          )
          )
        )
      })
    
    output$downloadAssessmentFile <- shiny::downloadHandler(
      filename = function () {
        str_remove(file_paths_assessment(), pattern = "../")
      },
      content = function(file) {
        file.copy(file_paths_assessment(), file)
      }
    )
    
    output$main_panel <- renderUI({
      if (is.null(shared_state$assessment)) return(NULL)
      tagList(
        accordion(
            open = TRUE,
            accordion_panel(
              title = "Maps", class = "py-1 px-1",
              fluidRow(
                column(
                  width = 6,
                  card(style = paste0("height: ", input$map_display_size * 0.95, "vh;"),
                    full_screen = TRUE,
                    card_header("Status", class = "bg-primary py-1 px-3"),
                    card_body(padding = 0,
                              assessment_map_output(ns("map1"), shared_state$assessment, height = "100%")
                    )
                  )
                ),
                column(
                  width = 6,
                  card(style = paste0("height: ", input$map_display_size * 0.95, "vh;"),
                    full_screen = TRUE,
                    card_header("Confidence", class = "bg-primary py-1 px-3"),
                    card_body(padding = 0,
                              assessment_map_output(ns("map2"), shared_state$assessment, height = "100%")
                    )
                  )
                )
              )
            )),
        card(
          style = "height: 85vh;",
          full_screen = TRUE,
          DTOutput(ns("assessmentTable")) %>% withSpinner()
        )
      )
    })
  })
}
