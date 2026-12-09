local({
  library(data.table)
  library(exactextractr)
  library(lubridate)
  library(sf)
  library(terra)

  expressions <- parse("data_o2_bottom.R")
  original_dir <- getwd()
  path <- tempfile("o2-bottom-tests-")
  dir.create(path)
  on.exit({
    setwd(original_dir)
    unlink(path, recursive = TRUE)
  })

  polygon <- st_polygon(list(matrix(c(0, 0, 2, 0, 2, 1, 0, 1, 0, 0),
                                   ncol = 2, byrow = TRUE)))
  units <- st_sf(Id = 7L, geometry = st_sfc(polygon, crs = 4326))

  run_case <- function(name, source = "edito", failure = NULL) {
    case_dir <- file.path(path, name)
    dir.create(case_dir)
    dir.create(file.path(case_dir, "data"))
    setwd(case_dir)
    environment <- new.env(parent = globalenv())
    environment$st_read <- function(...) units
    environment$rast <- function(file) {
      year <- if (source == "local") 2018L else as.integer(basename(dirname(file)))
      raster <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 2,
                            ymin = 0, ymax = 1, crs = "EPSG:4326")
      values(raster) <- c(1, 3)
      time(raster) <- as.Date(sprintf("%d-01-01", year))
      raster
    }
    years <- integer()
    environment$system2 <- function(command, args) {
      stopifnot(source == "edito", command == "mc",
                identical(args[1:2], c("cp", "--recursive")))
      year <- 2015L + length(years)
      years <<- c(years, year)
      destination <- file.path("data", "o2_bottom_s3", as.character(year))
      stopifnot(args[3] == shQuote(paste0("s3/project-ibi-bgc-model-ospar/", year, "/")),
                args[4] == shQuote(destination))
      if (identical(failure, "download") && year == 2017L) return(1L)
      if (!identical(failure, "empty")) {
        file.create(file.path(destination, "daily_o2_bottom.nc"))
      }
      0L
    }
    if (source == "local") {
      file.create(file.path("data", "local_o2_bottom.nc"))
    }

    error <- tryCatch({
      for (expression in expressions) {
        if (is.call(expression) && identical(expression[[1]], as.name("<-")) &&
            identical(expression[[2]], as.name("o2_source"))) {
          environment$o2_source <- source
        } else {
          eval(expression, environment)
        }
      }
      NULL
    }, error = identity)

    if (!is.null(failure)) {
      expected <- if (failure == "download") "S3 download failed for year 2017" else
        "No bottom oxygen files found for year 2015"
      stopifnot(inherits(error, "error"), grepl(expected, conditionMessage(error), fixed = TRUE),
                !file.exists(file.path("data", "o2_bottom_annual.csv")))
    } else {
      if (!is.null(error)) stop(error)
      result <- fread(file.path("data", "o2_bottom_annual.csv"))
      expected_years <- if (source == "local") 2018L else 2015:2020
      stopifnot(identical(result$year, expected_years),
                all(result$Id == 7L), all(result$days == 1L),
                all(result$mean == 2), !any(result$complete_year),
                identical(years, if (source == "local") integer() else 2015:2020))
    }
  }

  run_case("success")
  run_case("local", source = "local")
  run_case("failed-copy", failure = "download")
  run_case("empty-year", failure = "empty")
})
