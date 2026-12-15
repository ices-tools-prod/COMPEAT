local({
  library(data.table)

  expressions <- parse("data.R")
  assignment <- function(name) {
    matches <- Filter(function(expression) {
      is.call(expression) && identical(expression[[1]], as.name("<-")) &&
        identical(expression[[2]], as.name(name))
    }, expressions)
    stopifnot(length(matches) == 1L)
    matches[[1]]
  }
  indicator_block <- function(name) {
    matches <- Filter(function(expression) {
      is.call(expression) && identical(expression[[1]], as.name("if")) &&
        name %in% all.names(expression[[2]])
    }, expressions)
    stopifnot(length(matches) == 1L)
    matches[[1]]
  }
  configuration <- Filter(function(expression) {
    is.call(expression) && identical(expression[[1]], as.name("if")) &&
      identical(expression[[2]], quote(assessmentPeriod == "COMP 4 (2015-2020)"))
  }, expressions)
  stopifnot(length(configuration) == 1L)

  path <- tempfile("assessment-indicator-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  environment$inputPath <- path
  for (name in c("indicator_CPHL_EO_02", "indicator_DOXY_MODEL_02")) {
    eval(assignment(name), environment)
  }
  environment$wk2 <- data.table()
  environment$stationSamplesBOTFile <- file.path(path, "bot_2026-01-09.csv.gz")
  environment$stationSamplesCTDFile <- file.path(path, "ctd_2026-01-09.csv.gz")
  environment$stationSamplesPMPFile <- file.path(path, "pmp_2026-01-09.csv.gz")
  eval(assignment("input_data_sources"), environment)
  stopifnot(identical(environment$input_data_sources$dataset, c("BOT", "CTD", "PMP")),
            identical(environment$input_data_sources$filename,
                      c("bot_2026-01-09.csv.gz", "ctd_2026-01-09.csv.gz",
                        "pmp_2026-01-09.csv.gz")))
  cphl_warning <- character()
  withCallingHandlers(
    eval(indicator_block("indicator_CPHL_EO_02"), environment),
    warning = function(w) {
      cphl_warning <<- c(cphl_warning, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  stopifnot(identical(cphl_warning, "CPHL EO data not available"),
            nrow(environment$wk2) == 0L)
  environment$assessmentPeriod <- "COMP 4 (2015-2020)"
  eval(configuration[[1]], environment)
  stopifnot(is.null(environment$indicator_DOXY_MODEL_02))

  fixture <- data.table(UnitID = 1L, Period = 2015L, ES = 2,
                        SD = 0.1, N = 3L, NM = 2L, GridArea = 10)
  fwrite(fixture, environment$indicator_CPHL_EO_02)
  environment$wk2 <- data.table()
  eval(indicator_block("indicator_CPHL_EO_02"), environment)
  stopifnot(nrow(environment$wk2) == 1L, environment$wk2$IndicatorID == 302L,
            identical(tail(environment$input_data_sources$dataset, 1), "CPHL_EO"),
            identical(tail(environment$input_data_sources$filename, 1),
                      basename(environment$indicator_CPHL_EO_02)))

  run_oxygen <- function() {
    warnings <- character()
    withCallingHandlers(
      eval(indicator_block("indicator_DOXY_MODEL_02"), environment),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    warnings
  }
  stopifnot(identical(run_oxygen(), "OXYGEN DEFICIENCY MODEL data not available"),
            nrow(environment$wk2) == 1L)

  environment$assessmentPeriod <- "COMP 5 (2015-2020)"
  eval(configuration[[1]], environment)
  stopifnot(identical(run_oxygen(), "OXYGEN DEFICIENCY MODEL data not available"),
            nrow(environment$wk2) == 1L)
  fwrite(fixture, environment$indicator_DOXY_MODEL_02)
  stopifnot(length(run_oxygen()) == 0L, nrow(environment$wk2) == 2L,
            environment$wk2$IndicatorID[2] == 402L,
            environment$wk2$ES[2] == fixture$ES,
            identical(tail(environment$input_data_sources$dataset, 2),
                      c("CPHL_EO", "DOXY_MODEL")))
  environment$outputPath <- path
  write_sources <- Filter(function(expression) {
    is.call(expression) && identical(expression[[1]], as.name("write.csv")) &&
      identical(expression[[2]], as.name("input_data_sources"))
  }, expressions)
  stopifnot(length(write_sources) == 1L)
  eval(write_sources[[1]], environment)
  saved <- read.csv(file.path(path, "InputDataSources.csv"), stringsAsFactors = FALSE)
  stopifnot(identical(saved, environment$input_data_sources))

  environment$assessmentPeriod <- "COMP 5 (2021-2026)"
  eval(configuration[[1]], environment)
  stopifnot(identical(run_oxygen(), "OXYGEN DEFICIENCY MODEL data not available"))
  fwrite(fixture, environment$indicator_DOXY_MODEL_02)
  stopifnot(length(run_oxygen()) == 0L, nrow(environment$wk2) == 3L,
            environment$wk2$IndicatorID[3] == 402L)

  environment$indicator_DOXY_MODEL_02 <- path
  error <- tryCatch(run_oxygen(), error = identity)
  stopifnot(inherits(error, "error"), grepl("directory", conditionMessage(error)))

  cat("Assessment optional indicator tests passed.\n")
})
