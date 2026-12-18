library(shiny)
library(bslib)
library(DT)
library(leaflet)
library(shinycssloaders)

source("app_helpers.R")
source("app_assessment.R")
source("app_assessment_indicators.R")
source("app_annual_indicators.R")
source("app_stations.R")

draft <- "COMP 5 (2021-2026)"
older_draft <- "COMP 5 (2015-2020)"
final <- "COMP 4 (2015-2020)"

stopifnot(is_draft_assessment(draft), is_draft_assessment(older_draft),
          !is_draft_assessment(final), !is_draft_assessment(NULL))
stopifnot(grepl("DRAFT ASSESSMENT", as.character(draft_assessment_banner(draft))),
          is.null(draft_assessment_banner(final)),
          is.null(draft_assessment_banner(NULL)))

stopifnot(
  input_filename_date(file.path("input", "samples_2026-11-26.csv.gz")) == "2026-11-26",
  input_filename_date("samples_2022-08-09.txt.gz") == "2022-08-09",
  input_filename_date("Indicator_CPHL_EO_02_2015-2020.csv") == "Date not provided",
  input_filename_date("samples_2026-02-30.csv") == "Date not provided",
  input_filename_date("samples_2026-11-26_extra.csv") == "Date not provided"
)

local({
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  missing_html <- as.character(assessment_data_dates_panel(path))
  stopifnot(grepl("Data extrated/processed:", missing_html, fixed = TRUE),
            grepl("Unavailable for these cached results", missing_html, fixed = TRUE))
  sources <- data.frame(
    dataset = c("BOT", "CTD", "PMP", "CPHL_EO", "DOXY_MODEL", "PHOS_MODEL"),
    filename = c(rep("samples_2026-11-26.csv.gz", 3),
                 "cphl_2026-12-09.csv", "doxy_2026-12-09.csv",
                 "phos_2026-12-18.csv")
  )
  write.csv(sources, path, row.names = FALSE)
  html <- as.character(assessment_data_dates_panel(path))
  stopifnot(grepl("Data extrated/processed:", html, fixed = TRUE),
            grepl("In-situ: 2026-11-26", html, fixed = TRUE),
            grepl("Phosphate model: 2026-12-18", html, fixed = TRUE),
            grepl("Chlorophyll EO: 2026-12-09", html, fixed = TRUE),
            grepl("Oxygen model: 2026-12-09", html, fixed = TRUE),
            length(gregexpr("<span>", html, fixed = TRUE)[[1]]) == 4L)
  sources$filename[2] <- "ctd_2026-10-01.csv.gz"
  sources$filename[4] <- "cphl_2015-2020.csv"
  sources <- sources[-c(5, 6), ]
  write.csv(sources, path, row.names = FALSE)
  html <- as.character(assessment_data_dates_panel(path))
  stopifnot(grepl("BOT: 2026-11-26; CTD: 2026-10-01; PMP: 2026-11-26", html, fixed = TRUE),
            grepl("Phosphate model: Not used", html, fixed = TRUE),
            grepl("Chlorophyll EO: Date not provided", html, fixed = TRUE),
            grepl("Oxygen model: Not used", html, fixed = TRUE))
  sources <- rbind(sources, data.frame(dataset = "UNKNOWN", filename = "unknown.csv"))
  write.csv(sources, path, row.names = FALSE)
  stopifnot(inherits(tryCatch(assessment_data_dates_panel(path), error = identity), "error"))
  writeLines("bad,metadata\nx,y", path)
  stopifnot(inherits(tryCatch(assessment_data_dates_panel(path), error = identity), "error"))
})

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
    if (identical(module, moduleStationsServer)) {
      stopifnot(grepl('class="assessment-map" style="height: 100%;"', html, fixed = TRUE),
                grepl('height:100%', html, fixed = TRUE))
    } else {
      stopifnot(grepl('class="row mx-0"', html, fixed = TRUE))
    }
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

check_trend_chart <- function() {
  state <- reactiveValues(assessment = draft)
  testServer(moduleAnnualIndicatorsServer, args = list(
    shared_state = state,
    glossary = NULL,
    run_assessment = function(...) NULL
  ), {
    session$setInputs(plot_display_size = 70)
    html <- output$main_panel$html
    stopifnot(grepl("draft-chart-badge", html, fixed = TRUE),
              grepl("DRAFT", html, fixed = TRUE),
              grepl("assessment-chart html-fill-item html-fill-container", html, fixed = TRUE),
              grepl("height:100%", html, fixed = TRUE))
    state$assessment <- final
    session$flushReact()
    stopifnot(!grepl("draft-chart-badge", output$main_panel$html, fixed = TRUE))
    state$assessment <- NULL
    session$flushReact()
    stopifnot(is.null(output$main_panel))
  })
}

check_trend_chart()

stopifnot(identical(
  annual_indicator_year_labels(2021:2024, data.frame(
    Period = c(2021, 2022, 2024), N = c(33370.68, 3, NA)
  )),
  c("2021\nN =\n33,370.68", "2022\nN =\n3", "2023", "2024\nN =\nNA")
))
stopifnot(identical(
  annual_indicator_year_labels(2021, data.frame(Period = c(2021, 2021), N = c(2, 3))),
  "2021\nN =\n2, 3"
))

for (case in list(
  list(ui = moduleAssessmentIndicatorsUI, id = "score", glossary = TRUE),
  list(ui = moduleAnnualIndicatorsUI, id = "trend", glossary = FALSE)
)) {
  panels <- htmltools::tagQuery(case$ui(case$id))$
    find(".shiny-panel-conditional")$selectedTags()
  stopifnot(length(panels) == 1L,
            identical(panels[[1]]$attribs$`data-display-if`, "input.results_view === 'Data'"),
            identical(panels[[1]]$attribs$`data-ns-prefix`, paste0(case$id, "-")),
            grepl(paste0(case$id, "-indicator_cols_ui"), as.character(panels[[1]]), fixed = TRUE),
            identical(grepl(paste0(case$id, "-glossary"), as.character(panels[[1]]),
                            fixed = TRUE), case$glossary))
}

for (module in list(moduleAssessmentServer, moduleAssessmentIndicatorsServer,
                    moduleAnnualIndicatorsServer)) {
  state <- reactiveValues(assessment = draft)
  visualization <- if (identical(module, moduleAnnualIndicatorsServer)) "Chart" else "Maps"
  testServer(module, args = list(
    shared_state = state, glossary = NULL, run_assessment = function(...) NULL
  ), {
    session$setInputs(map_display_size = 50, plot_display_size = 70)
    html <- output$main_panel$html
    stopifnot(grepl(paste0('class="tab-pane active" data-value="', visualization, '"'),
                    html, fixed = TRUE),
              grepl('class="tab-pane" data-value="Data"', html, fixed = TRUE))
    session$setInputs(results_view = "Data")
    session$setInputs(map_display_size = 60, plot_display_size = 60)
    stopifnot(grepl('class="tab-pane active" data-value="Data"',
                    output$main_panel$html, fixed = TRUE))
    state$assessment <- final
    session$flushReact()
    stopifnot(grepl('class="tab-pane active" data-value="Data"',
                    output$main_panel$html, fixed = TRUE))
  })
}

local({
  library(data.table)
  library(dplyr)
  library(ggplot2)
  source("app_annual_indicators.R", local = TRUE)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  write.csv(data.frame(
    IndicatorID = 1, CategoryID = 1, Name = "Indicator", Description = "Unit A",
    YearMin = 2021, YearMax = 2022, Metric = "Mean", Period = 2021,
    ES = 1, N = 2, ET = 2, Units = "mg", CI = 0.1
  ), path, row.names = FALSE)
  assessment_data_path <- function(assessment, file_name) path
  state <- reactiveValues(assessment = "COMP 4 (2015-2020)")
  testServer(moduleAnnualIndicatorsServer, args = list(
    shared_state = state, glossary = NULL, run_assessment = function(...) NULL
  ), {
    session$setInputs(indicator = "Indicator", unit = "Unit B")
    error <- tryCatch(output$chart, error = identity)
    stopifnot(inherits(error, "shiny.silent.error"),
              identical(conditionMessage(error),
                        "No data available for this Indicator in the selected Unit and Assessment"))
    session$setInputs(unit = "Unit A")
    stopifnot(is.list(output$chart), !is.null(output$chart$src))
    fixture <- read.csv(path)
    fixture$Metric <- "Minimum"
    fixture$ET <- NA_real_
    write.csv(fixture, path, row.names = FALSE)
    state$results_version <- 1
    session$flushReact()
    stopifnot(is.list(output$chart), !is.null(output$chart$src))
    session$setInputs(unit = "Unit B")
    error <- tryCatch(output$chart, error = identity)
    stopifnot(inherits(error, "shiny.silent.error"),
              identical(conditionMessage(error),
                        "No data available for this Indicator in the selected Unit and Assessment"))
  })
})
