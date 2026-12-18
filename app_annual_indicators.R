annual_indicator_year_labels <- function(years, data) {
  vapply(years, function(year) {
    counts <- data$N[!is.na(data$Period) & data$Period == year]
    if (!length(counts)) return(as.character(year))
    paste0(year, "\nN =\n",
           paste(format(counts, trim = TRUE, scientific = FALSE, big.mark = ","),
                 collapse = ", "))
  }, character(1))
}

# Define UI for the module
moduleAnnualIndicatorsUI <- function(id) {
  ns <- NS(id)
  tabPanel("Indicator trends",
    tagList(
      layout_sidebar(fg = "black", 
                     sidebar = bslib::sidebar(width = 300, fg = "black", open = TRUE,
                                              selectInput(
                                                inputId = ns("assessmentSelect"),
                                                label = "Select Assessment Period:",
                                                choices = c("Select assessment" = "", assessment_periods),
                                                selected = ""
                                              ),
        uiOutput(ns("unitSelector")),
        uiOutput(ns("indicatorSelector")),
        sliderInput(ns("plot_display_size"), label = "Plot size (% Screen Height)", min = 0, max = 100, value = 70), 
        conditionalPanel(
          condition = "input.results_view === 'Data'", ns = ns,
          uiOutput(ns("indicator_cols_ui"))
        ),
        shiny::downloadButton(ns("downloadAnnualIndicators"), "Download")),
        uiOutput(ns("main_panel"))
      )
    )
  )
}

# Define server logic for the module
moduleAnnualIndicatorsServer <- function(id, shared_state, glossary, run_assessment) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observe({
      shinyjs::toggleState(
        "downloadAnnualIndicators",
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
    
    
    file_paths_annual_indicators <- reactive({
      if(!is.null(shared_state$assessment)){
        assessment_data_path(shared_state$assessment, "Annual_Indicator.csv.gz")
      }
    })
    
    indicator_data <- reactive({
      shared_state$results_version
      if(!is.null(shared_state$assessment)){
        fread(file_paths_annual_indicators()) %>%
          mutate(across(where(is.double), ~ round(.x, digits = 2)))
      }
    })

    output$indicatorSelector <- renderUI({
      req(indicator_data())
      indicators <- unique(indicator_data()[, .(IndicatorID, CategoryID, Name)])
      indicators <- indicators[order(IndicatorID, Name)]
      indicator_choices <- stats::setNames(
        indicators$Name,
        ifelse(!is.na(indicators$CategoryID), paste0("* ", indicators$Name), indicators$Name)
      )
      shiny::selectInput(session$ns("indicator"), "Select Indicator:", choices = indicator_choices)
    })
   
     
    output$unitSelector <- renderUI({ 
      req(indicator_data())
      units <- unique(indicator_data()$Description)
      shiny::selectInput(session$ns("unit"), "Select Unit:", choices = units)
    })
    
    
    plot_data <- reactive({
      req(!is.null(input$indicator))
      req(!is.null(input$unit))
        dplyr::filter(indicator_data(), Name == input$indicator, Description == input$unit)
    })
    

    output$chart <- renderPlot({
      req(plot_data())
      unit_data <- plot_data()
      shiny::validate(need(nrow(unit_data) > 0, "No data available for this Indicator in the selected Unit and Assessment"))

      x_breaks <- seq(unit_data[1,]$YearMin, unit_data[1,]$YearMax)
      plot_width <- session$rootScope()$clientData[[paste0("output_", ns("chart"), "_width")]]
      if (is.null(plot_width) || plot_width <= 0) plot_width <- 800
      width_per_year <- max(1, plot_width - 60) / length(x_breaks)
      rotate_labels <- width_per_year < 50
      theme_custom <- theme(
        text = element_text(size = 18),
        panel.grid = element_blank(),
        panel.grid.major.y = element_line(colour = "#e3e1e1", linetype = 2),
        axis.text.x = element_text(size = if (width_per_year < 100) 10 else 12,
                                   lineheight = 0.9, angle = if (rotate_labels) 90 else 0,
                                   hjust = if (rotate_labels) 1 else 0.5),
        legend.position = "top",
        legend.justification = "left"
      )
      indicatorMetric <- unit_data[1,]$Metric
      plot <- ggplot(unit_data, aes(x = factor(Period, levels = x_breaks), y = ES)) +
        theme_bw(base_size = 18) + theme_custom +
        geom_col(fill = "#2c3e50") +
        scale_x_discrete("Year", breaks = x_breaks, drop = FALSE,
                         labels = function(years) annual_indicator_year_labels(years, unit_data)) +
        scale_y_continuous(name = unique(unit_data$Units), limits = c(0, NA)) +
        labs(title = stringr::str_wrap(paste(input$indicator, "in Unit:", input$unit),
                                       width = max(20, floor((plot_width - 70) / 10))),
             subtitle = paste0("(", stringr::str_to_title(indicatorMetric),")"),
             caption = stringr::str_wrap(
               paste("OSPAR COMPEAT Assessment:", shared_state$assessment),
               width = max(25, floor((plot_width - 30) / 7))
             ))

      if (indicatorMetric == "Mean") {
        plot <- plot +
          geom_errorbar(aes(ymin = ES - CI, ymax = ES + CI), width = .2, show.legend = F)
      }
      if (any(is.finite(unit_data$ET))) {
        plot <- plot +
          geom_hline(aes(yintercept = ET, colour = "Eutrophication target/threshold"),
                     na.rm = TRUE) +
          scale_colour_manual(values = c("Eutrophication target/threshold" = "#c0392b"),
                              name = NULL)
      }
      plot
    }, execOnResize = TRUE)
    
    starting_columns <- c("Code.x", "Description", "Name", "Parameters", "Metric", "Units", "Period", "N", "ES", "ET", "STC", "TC_Class", "SSC", "SC_Class", "C", "C_Class", "EQRS", "EQRS_Class")
    
    output$indicator_cols_ui <- renderUI({
      req(!is.null(indicator_data()))
      
      selectizeInput(ns("indicator_cols"), multiple = T, "Adjust table columns", choices = sort(colnames(indicator_data())), selected = starting_columns)
    })
    
    output$data <- renderDT({
      req(plot_data())
      req(input$indicator_cols)
      
      display_cols <- intersect(colnames(plot_data()), input$indicator_cols)
      dat <- plot_data()[plot_data()$Name == input$indicator, ..display_cols]
      tool_tips <- prepare_tooltips_with_fallback(column_names = colnames(dat), glossary)
      
      datatable(dat, 
                colnames = tool_tips,
                escape = FALSE,
                filter = 'top', 
                extensions = 'FixedColumns', 
                options = list(
                  dom = "t",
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
        tabPanel("Chart",
          card(style = paste0("height: ", input$plot_display_size*0.95, "vh;"),
               full_screen = TRUE,
               if (is_draft_assessment(shared_state$assessment)) {
                 card_header(tags$span(class = "draft-chart-badge", "DRAFT"), class = "py-1")
               },
               htmltools::bindFillRole(div(
                 class = "assessment-chart",
                 plotOutput(ns("chart"), height = "100%")
               ), item = TRUE, container = TRUE))
        ),
        tabPanel("Data",
          card(style = paste0("height: ", 75, "vh;"),
               full_screen = T,
               DTOutput(ns("data")) %>% withSpinner())
        )
      )
    })
    output$downloadAnnualIndicators <- shiny::downloadHandler(
      filename = function () {
        stringr::str_remove(file_paths_annual_indicators(), pattern = "../")
      },
      content = function(file) {
        file.copy(file_paths_annual_indicators(), file)
      }
    )
  })
}
