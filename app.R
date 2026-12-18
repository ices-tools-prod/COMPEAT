library(bslib)
library(data.table)
library(DT)
library(htmltools)
library(httr)
library(leaflet)
library(leaflet.extras)
library(ncdf4)
library(callr)
library(R.utils)
library(readxl)
library(sf)
library(shiny)
library(shinycssloaders)
library(shinyjs)
library(tidyverse)
library(yaml)

app_root <- normalizePath(getwd())

source("./app_storage.R", local = TRUE)
assessment_storage <- assessment_storage_config(app_root)

global_active_jobs <- list()

assessment_data_path <- function(assessment, file_name) {
  file.path(assessment_storage$data_dir, assessment, "output", file_name)
}

source("./app_helpers.R", local = TRUE)
source("./app_stations.R", local = TRUE)
source("./app_annual_indicators.R", local = TRUE)
source("./app_assessment_indicators.R", local = TRUE)
source("./app_assessment.R", local = TRUE)

glossary <- read.csv(file.path(app_root, "app_glossary.csv"))
station_configuration <- read_yaml(file.path(app_root, "app_stations_config.yml"))

ui <- tagList(
  shinyjs::useShinyjs(),
  div(
    class = "status-bar",
    textOutput("assessment_status"),
    textOutput("storage_status")
  ),
  div(
    class = "assessment-banner-container",
    uiOutput("draft_assessment_banner", class = "draft-banner-container"),
    uiOutput("assessment_data_dates", class = "data-dates-container")
  ),
  tags$script(
    HTML(
      "
    $(document).ready(function() {
      $('[data-toggle=\"tooltip\"]').tooltip();
    });
    (function() {
      var pendingAssessment = null;
      var pendingOutputs = new Set();
      var deliveredOutputs = new Set();
      var busy = false;
      $(document).on('shiny:inputchanged', function(event) {
        if (/-assessmentSelect$/.test(event.name) && event.value) {
          $('select[id$=\"-assessmentSelect\"]').each(function() {
            if (this.selectize) this.selectize.disable();
            else $(this).prop('disabled', true);
          });
        }
      });
      $(document).on('shiny:busy', function() { busy = true; });
      $(document).on('shiny:bound', function(event) {
        if (event.bindingType === 'output' && !deliveredOutputs.has(event.target.id)) {
          pendingOutputs.add(event.target.id);
        }
      });
      $(document).on('shiny:value shiny:error', function(event) {
        deliveredOutputs.add(event.target.id);
        pendingOutputs.delete(event.target.id);
      });
      $(document).on('shiny:unbound', function(event) {
        pendingOutputs.delete(event.target.id);
      });
      Shiny.addCustomMessageHandler('assessmentResultsLoading', function(message) {
        pendingAssessment = message.assessment;
      });
      $(document).on('shiny:idle', function() {
        busy = false;
        requestAnimationFrame(function() {
          requestAnimationFrame(function() {
            var waitingForOutput = Array.from(pendingOutputs).some(function(id) {
              return $(document.getElementById(id)).is(':visible');
            });
            if (pendingAssessment !== null && !busy && !waitingForOutput &&
                $('.shiny-bound-output.recalculating:visible').length === 0) {
              var assessment = pendingAssessment;
              pendingAssessment = null;
              Shiny.setInputValue('assessment_loaded', assessment, {priority: 'event'});
            }
          });
        });
      });
    })();
  "
    )
  ),
  tags$head(
    tags$link(
      rel = "stylesheet", type = "text/css",
      href = paste0("./styles.css?v=", unname(tools::md5sum(file.path(app_root, "www", "styles.css"))))
    )
  ),
  navbarPage(
    position = "static-top",
    collapsible = TRUE,
    windowTitle = "COMPEAT",
    id = "tabset",
    fluid = TRUE,
    theme = bslib::bs_theme(bootswatch = "flatly"),
    title = span("Commom Procedure Eutrophication Assessment Tool (COMPEAT)"),
    tabPanel("Assessment", moduleAssessmentUI("Assessment")),
    tabPanel(
      "Indicators",
      tabsetPanel(
        moduleAssessmentIndicatorsUI("AssessmentIndicator"),
        moduleAnnualIndicatorsUI("AnnualIndicator")
      )
    ),
    tabPanel("Stations", moduleStationsUI("Stations")),
  )
)

server <- function(input, output, session) {
  shared_state <- reactiveValues(
    assessment = NULL,
    requested_assessment = NULL,
    data_ready = FALSE,
    publication_pending = FALSE,
    results_version = NULL,
    assessment_loading = FALSE,
    assessment_running = FALSE
  )

  assessment_process_name <- NULL
  displayed_job <- NULL

  output$draft_assessment_banner <- renderUI({
    draft_assessment_banner(shared_state$assessment)
  })

  output$assessment_data_dates <- renderUI({
    assessment <- shared_state$assessment
    if (is.null(assessment)) return(NULL)
    shared_state$results_version
    assessment_data_dates_panel(assessment_data_path(assessment, "InputDataSources.csv"))
  })
  outputOptions(output, "draft_assessment_banner", suspendWhenHidden = FALSE)
  outputOptions(output, "assessment_data_dates", suspendWhenHidden = FALSE)

  assessment_output_files <- function(assessment) {
    assessment_data_path(assessment, assessment_required_files)
  }

  completion_marker <- function(assessment) {
    assessment_data_path(assessment, "assessment.complete")
  }

  assessment_complete <- function(assessment) {
    assessment_cache_complete(assessment_storage, assessment)
  }

  output$storage_status <- renderText({
    if (assessment_storage$mode == "s3") {
      paste0("Storage: S3 (s3://", assessment_storage$bucket, "/",
             assessment_storage$prefix, "); local working cache: ", assessment_storage$data_dir)
    } else {
      paste("Storage: local files at", assessment_storage$data_dir)
    }
  })

  output$assessment_status <- renderText({
    requested <- shared_state$requested_assessment
    displayed <- shared_state$assessment
    paste(
      if (isTRUE(shared_state$assessment_loading)) {
        paste("Loading:", requested)
      } else if (isTRUE(shared_state$assessment_running)) {
        paste("Running:", requested)
      } else if (!is.null(requested) && !identical(requested, displayed)) {
        paste("Requested assessment is not available:", requested)
      } else {
        if (isTRUE(shared_state$publication_pending)) {
          "Local results ready; S3 publication pending."
        } else "Ready."
      },
      if (is.null(displayed)) "No results displayed." else paste("Displaying:", displayed)
    )
  })

  observeEvent(input$assessment_loaded, {
    if (!isTRUE(shared_state$assessment_running) &&
        identical(input$assessment_loaded, shared_state$requested_assessment) &&
        identical(shared_state$assessment, shared_state$requested_assessment)) {
      shared_state$assessment_loading <- FALSE
    }
  })

  run_assessment <- function(assessment, force_recalculate = FALSE) {
    if (isTRUE(shared_state$assessment_running) ||
        isTRUE(shared_state$assessment_loading)) {
      if (force_recalculate) {
        showNotification("Wait for the current assessment operation to finish before recalculating.",
                         type = "warning", duration = 10)
      }
      return(invisible(FALSE))
    }
    if (is.null(assessment) || identical(assessment, "")) {
      shared_state$requested_assessment <- NULL
      shared_state$assessment <- NULL
      shared_state$publication_pending <- FALSE
      removeNotification("assessment-publication-pending")
      return(invisible(TRUE))
    }
    req(assessment %in% assessment_periods)
    target_dir <- file.path(assessment_storage$data_dir, assessment, "output")
    job <- global_active_jobs[[target_dir]]
    job_running <- !is.null(job) && job$is_alive()
    if (force_recalculate && job_running) {
      showNotification(
        "This assessment already has a running job. No recalculation was started; try again when it finishes.",
        type = "warning", duration = 10
      )
      return(invisible(FALSE))
    }
    removeNotification("assessment-publication-pending")
    shared_state$requested_assessment <- assessment
    shared_state$assessment <- NULL
    shared_state$publication_pending <- FALSE
    shared_state$assessment_loading <- TRUE

    previous_result <- if (!is.null(job) && !job_running) {
      tryCatch(job$get_result(), error = function(error) error)
    }

    # CASE A: Reuse completed results unless recalculation was explicitly requested.
    cached <- tryCatch(
      !force_recalculate && assessment_complete(assessment),
      error = function(error) error
    )
    if (inherits(cached, "error")) {
      shared_state$assessment_loading <- FALSE
      showNotification(paste("Could not validate assessment cache:", conditionMessage(cached)),
                       type = "error", duration = NULL)
      return(invisible(FALSE))
    }
    if (!job_running && cached) {
      displayed_job <<- job
      shared_state$results_version <- assessment_result_version(assessment_storage, assessment)
      shared_state$assessment <- assessment
      session$sendCustomMessage("assessmentResultsLoading", list(assessment = assessment))
      showNotification(
        "Results already calculated for this assessment. Loading...",
        type = "message",
        duration = 10
      )
      return(invisible(TRUE))
    }

    # CASE B: Wait for the job already running for this folder.
    if (job_running) {
      assessment_process_name <<- assessment
      shared_state$assessment_loading <- FALSE
      shared_state$assessment_running <- TRUE
      showNotification(
        "Another user has already initiated this assessment. Waiting for completion...",
        type = "warning",
        duration = 10
      )
      return(invisible(TRUE))
    }

    # CASE C: Start a new shared background job for this folder.
    marker <- completion_marker(assessment)
    reuse_local <- !force_recalculate &&
      all(file.exists(c(marker, assessment_output_files(assessment)))) &&
      !inherits(previous_result, "error")
    if (!force_recalculate && file.exists(marker) && !file.remove(marker)) {
      shared_state$assessment_loading <- FALSE
      showNotification("Could not invalidate the previous assessment completion marker.",
                       type = "error", duration = NULL)
      return(invisible(FALSE))
    }
    process <- tryCatch({
      if (!dir.exists(target_dir) &&
          !dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)) {
        stop("Could not create the assessment output directory.")
      }
      callr::r_bg(
        function(app_root, assessment, storage, reuse_local, force_recalculate) {
          setwd(app_root)
          source(file.path(app_root, "app_storage.R"), local = TRUE)
          assessment_run_job(app_root, assessment, storage, reuse_local,
                             force_recalculate = force_recalculate)
        },
        args = list(
          app_root = app_root,
          assessment = assessment,
          storage = assessment_storage,
          reuse_local = reuse_local,
          force_recalculate = force_recalculate
        ),
        # Forced runs replace the output directory, so their logs must live outside it.
        stdout = file.path(if (force_recalculate) dirname(target_dir) else target_dir,
                           "assessment-stdout.log"),
        stderr = file.path(if (force_recalculate) dirname(target_dir) else target_dir,
                           "assessment-stderr.log")
      )
    }, error = function(error) error)

    if (inherits(process, "error")) {
      shared_state$assessment_loading <- FALSE
      showNotification(
        paste("Assessment preparation could not start:", conditionMessage(process)),
        type = "error",
        duration = NULL
      )
      return(invisible(FALSE))
    }

    global_active_jobs[[target_dir]] <<- process
    assessment_process_name <<- assessment
    shared_state$assessment_loading <- FALSE
    shared_state$assessment_running <- TRUE
    showNotification(
      if (force_recalculate) paste("Recalculation started for", assessment, "in the background.")
      else paste("Assessment preparation started for", assessment,
                 "in the background (restore, calculate or publish)."),
      type = "default",
      duration = 10
    )
    
    invisible(TRUE)
  }
  
  observe({
    invalidateLater(5000, session)
    
    if (is.null(assessment_process_name)) {
      displayed <- shared_state$assessment
      if (is.null(displayed)) return()
      job <- global_active_jobs[[
        file.path(assessment_storage$data_dir, displayed, "output")
      ]]
      if (is.null(job) || identical(job, displayed_job)) return()
      assessment_process_name <<- displayed
      shared_state$assessment <- NULL
      shared_state$assessment_loading <- FALSE
      shared_state$assessment_running <- TRUE
    }

    assessment <- assessment_process_name
    target_dir <- file.path(assessment_storage$data_dir, assessment, "output")
    job <- global_active_jobs[[target_dir]]
    if (job$is_alive()) {
      return()
    }
    displayed_job <<- job
    
    result <- tryCatch(
      job$get_result(),
      error = function(error)
        error
    )
    if (!inherits(result, "error")) {
      result <- tryCatch({
        if (!assessment_complete(assessment)) {
          stop("Assessment completion marker, persistence receipt or required output files are missing.")
        }
        result
      }, error = function(error) error)
    }
    assessment_process_name <<- NULL
    shared_state$assessment_running <- FALSE
    
    if (inherits(result, "error")) {
      available <- tryCatch(
        assessment_pending_results_available(assessment_storage, assessment),
        error = function(error) error
      )
      if (isTRUE(available)) {
        shared_state$results_version <- assessment_result_version(assessment_storage, assessment)
        shared_state$assessment <- assessment
        shared_state$publication_pending <- TRUE
        shared_state$assessment_loading <- TRUE
        session$sendCustomMessage("assessmentResultsLoading", list(assessment = assessment))
        showNotification(
          paste("Displaying validated local results; S3 publication is still pending.",
                conditionMessage(result)),
          type = "warning", duration = NULL, id = "assessment-publication-pending"
        )
        return()
      }
      preserved <- tryCatch(assessment_complete(assessment), error = function(error) error)
      if (isTRUE(preserved)) {
        shared_state$results_version <- assessment_result_version(assessment_storage, assessment)
        shared_state$assessment <- assessment
        shared_state$assessment_loading <- TRUE
        session$sendCustomMessage("assessmentResultsLoading", list(assessment = assessment))
      }
      showNotification(
        paste(
          "Assessment preparation failed:",
          conditionMessage(result),
          if (isTRUE(preserved)) "Previous completed results are still displayed.",
          if (inherits(preserved, "error")) {
            paste("Previous results could not be validated:", conditionMessage(preserved))
          },
          if (inherits(available, "error")) {
            paste("Local results could not be validated:", conditionMessage(available))
          }
        ),
        type = "error",
        duration = NULL
      )
      return()
    }
    
    removeNotification("assessment-publication-pending")
    shared_state$publication_pending <- FALSE
    shared_state$results_version <- assessment_result_version(assessment_storage, assessment)
    shared_state$assessment <- assessment
    shared_state$assessment_loading <- TRUE
    session$sendCustomMessage("assessmentResultsLoading", list(assessment = assessment))
    showNotification(
      paste("Assessment", assessment, "completed successfully."),
      type = "message",
      duration = 10
    )
  })
  
  observeEvent(TRUE, {
    shared_state$data_ready <- TRUE
  }, once = TRUE)
  
  #
  # Initialize modules only after data is available
  #
  observeEvent(shared_state$data_ready, {
    moduleAssessmentServer(
      "Assessment",
      shared_state = shared_state,
      glossary = glossary,
      run_assessment = run_assessment
    )
    
    moduleAssessmentIndicatorsServer(
      "AssessmentIndicator",
      shared_state = shared_state,
      glossary = glossary,
      run_assessment = run_assessment
    )
    
    moduleAnnualIndicatorsServer(
      "AnnualIndicator",
      shared_state = shared_state,
      glossary = glossary,
      run_assessment = run_assessment
    )
    
    moduleStationsServer(
      "Stations",
      shared_state = shared_state,
      station_configuration = station_configuration,
      run_assessment = run_assessment
    )
    
  }, once = TRUE)
}

shinyApp(ui = ui, server = server)
