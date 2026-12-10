local({
  library(data.table)
  library(exactextractr)
  library(lubridate)
  library(sf)
  library(terra)

  path <- tempfile("cphl-month-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  expressions <- parse("data_cphl_eo_copernicus.R")
  output_file <- file.path(path, "annual-indicator.csv")
  settings <- list(
    data_path = path, executable_path = file.path(path, "copernicusmarine.exe"),
    year_start = 2000L, year_end = 2000L, selected_months = c(3L, 5L),
    output_file = output_file
  )
  run <- function() {
    for (expression in expressions) {
      if (is.call(expression) && identical(expression[[1]], as.name("<-")) &&
          is.symbol(expression[[2]]) &&
          as.character(expression[[2]]) %in% names(settings)) {
        name <- as.character(expression[[2]])
        assign(name, settings[[name]], environment)
      } else {
        eval(expression, environment)
      }
    }
  }
  expect_error <- function(expression, pattern) {
    error <- tryCatch(expression, error = identity)
    stopifnot(inherits(error, "error"),
              grepl(pattern, conditionMessage(error), fixed = TRUE))
  }

  polygon <- st_polygon(list(matrix(
    c(0, 0, 2000, 0, 2000, 1000, 0, 1000, 0, 0), ncol = 2, byrow = TRUE
  )))
  grids <- st_sf(
    UnitId = 7L, GridSize = 10000L, GridId = 1L, GridArea = 2000000,
    geometry = st_sfc(polygon, crs = 3035)
  )
  st_write(grids, file.path(path, "gridunits.shp"), quiet = TRUE)
  r <- rast(nrows = 1, ncols = 2, nlyrs = 3, xmin = 0, xmax = 2000,
            ymin = 0, ymax = 1000, crs = "EPSG:3035")
  values(r) <- cbind(c(1, 3), c(7, 9), c(5, NA))
  time(r) <- as.Date(c("2000-03-01", "2000-04-01", "2000-05-01"))
  fixture <- file.path(path, "fixture.nc")
  writeCDF(r, fixture, varname = "CHL", overwrite = TRUE)
  file.create(settings$executable_path)

  environment$system2 <- function(command, args) {
    stopifnot(command == settings$executable_path,
              args[match("--start-datetime", args) + 1L] == "2000-03-01",
              args[match("--end-datetime", args) + 1L] == "2000-05-31")
    unquote <- function(value) gsub('^"|"$', "", value)
    target <- file.path(unquote(args[match("--output-directory", args) + 1L]),
                        unquote(args[match("--output-filename", args) + 1L]))
    stopifnot(file.copy(fixture, target))
    0L
  }
  reads <- 0L
  environment$rast <- function(file) {
    reads <<- reads + 1L
    terra::rast(file)
  }
  run()

  indicator <- fread(output_file)
  stopifnot(
    identical(names(indicator), c("UnitID", "Period", "ES", "SD", "N", "NM", "GridArea")),
    indicator$UnitID == 7L, indicator$Period == 2000L,
    isTRUE(all.equal(indicator$ES, 3)), indicator$N == 3,
    indicator$NM == 2L, indicator$GridArea == 2000000
  )
  prefix <- "cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_"
  daily <- fread(file.path(path, paste0(prefix, "processed.csv")))
  stopifnot(identical(daily$Month, c(3L, 5L)))

  previous_reads <- reads
  run()
  stopifnot(reads == previous_reads)
  settings$selected_months <- 4L
  run()
  stopifnot(reads > previous_reads)
  april <- fread(output_file)
  stopifnot(isTRUE(all.equal(april$ES, 8)), april$N == 2, april$NM == 1L)
  daily <- fread(file.path(path, paste0(prefix, "processed.csv")))
  stopifnot(identical(daily$Month, 4L))

  settings$selected_months <- c(3L, 5L, 6L)
  missing_warning <- FALSE
  withCallingHandlers(run(), warning = function(w) {
    if (grepl("No raster dates for selected months", conditionMessage(w), fixed = TRUE)) {
      missing_warning <<- TRUE
      invokeRestart("muffleWarning")
    }
  })
  stopifnot(missing_warning, fread(output_file)$NM == 2L)

  settings$selected_months <- 2L
  expect_error(run(), "No selected chlorophyll dates")
  settings$selected_months <- 13L
  expect_error(run(), "selected_months must contain calendar months")
})
