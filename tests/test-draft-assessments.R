library(shiny)
library(bslib)
library(DT)
library(leaflet)
library(shinycssloaders)

source("app_helpers.R")
source("app_assessment.R")
source("app_assessment_indicators.R")
source("app_stations.R")

draft <- "COMP 5 (2021-2026)"
older_draft <- "COMP 5 (2015-2020)"
final <- "COMP 4 (2015-2020)"

stopifnot(is_draft_assessment(draft), is_draft_assessment(older_draft),
          !is_draft_assessment(final), !is_draft_assessment(NULL))
stopifnot(grepl("DRAFT ASSESSMENT", as.character(draft_assessment_banner(draft))),
          is.null(draft_assessment_banner(final)),
          is.null(draft_assessment_banner(NULL)))

testServer(function(input, output, session) {
  displayed <- reactiveVal(NULL)
  output$banner <- renderUI(draft_assessment_banner(displayed()))
}, {
  session$flushReact()
  stopifnot(is.null(output$banner))
  displayed(draft)
  session$flushReact()
  stopifnot(grepl("DRAFT ASSESSMENT", output$banner$html))
  displayed(final)
  session$flushReact()
  stopifnot(is.null(output$banner))
})

check_maps <- function(module, expected_maps) {
  state <- reactiveValues(assessment = draft)
  args <- list(shared_state = state, run_assessment = function(...) NULL)
  if (identical(module, moduleStationsServer)) {
    args$station_configuration <- list()
  } else {
    args$glossary <- NULL
  }
  testServer(module, args = args, {
    session$setInputs(map_display_size = 50)
    html <- output$main_panel$html
    stopifnot(length(gregexpr("draft-map-badge", html, fixed = TRUE)[[1]]) == expected_maps,
              length(gregexpr("leaflet", html, fixed = TRUE)[[1]]) >= expected_maps)
    state$assessment <- final
    session$flushReact()
    stopifnot(!grepl("draft-map-badge", output$main_panel$html, fixed = TRUE))
    state$assessment <- NULL
    session$flushReact()
    stopifnot(is.null(output$main_panel))
  })
}

check_maps(moduleAssessmentServer, 2L)
check_maps(moduleAssessmentIndicatorsServer, 2L)
check_maps(moduleStationsServer, 1L)
