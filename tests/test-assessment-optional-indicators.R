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
  stopifnot(nrow(environment$wk2) == 1L, environment$wk2$IndicatorID == 302L)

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
            environment$wk2$ES[2] == fixture$ES)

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
