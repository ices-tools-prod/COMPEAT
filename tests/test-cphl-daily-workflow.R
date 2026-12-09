local({
  library(sf)
  library(data.table)
  library(terra)
  library(exactextractr)
  library(dplyr)
  library(tidyr)
  library(lubridate)

  path <- tempfile("cphl-daily-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  expressions <- parse("data_cphl_eo_copernicus.R")
  settings <- list(
    data_path = path,
    executable_path = file.path(path, "copernicusmarine.exe"),
    year_start = 2000,
    year_end = 2001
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

  polygon <- st_polygon(list(matrix(c(0, 0, 2, 0, 2, 1, 0, 1, 0, 0),
                                   ncol = 2, byrow = TRUE)))
  units <- st_sf(Id = 7L, geometry = st_sfc(polygon, crs = 4326))
  environment$st_read <- function(...) units
  first <- rast(nrows = 1, ncols = 2, nlyrs = 3,
                xmin = 0, xmax = 2, ymin = 0, ymax = 1, crs = "EPSG:4326")
  values(first) <- cbind(c(1, 3), c(NA, 9), c(5, 5))
  time(first) <- as.Date(c("2000-03-01", "2000-03-02", "2000-04-01"))
  second <- first[[1]]
  values(second) <- c(4, 4)
  time(second) <- as.Date("2001-03-01")
  prefix <- "cphl_eo_copernicus_daily_"
  output <- function(suffix) file.path(path, paste0(prefix, suffix))
  file.create(settings$executable_path, output("2000.nc"), output("1999.nc"))
  fwrite(data.table(Year = 1999), output("processed.csv"))

  events <- character()
  environment$rast <- function(filename) {
    events <<- c(events, paste0("analyse:", basename(filename)))
    if (filename == output("2000.nc")) first else second
  }
  unquote <- function(value) gsub('^"|"$', "", value)
  environment$system2 <- function(command, args) {
    stopifnot(command == settings$executable_path,
              args[1] == "subset",
              args[match("--variable", args) + 1L] == "CHL",
              args[match("--start-datetime", args) + 1L] == "2001-03-01",
              args[match("--end-datetime", args) + 1L] == "2001-09-30",
              as.numeric(args[match("--minimum-longitude", args) + 1L]) == 0,
              as.numeric(args[match("--maximum-longitude", args) + 1L]) == 2,
              as.numeric(args[match("--minimum-latitude", args) + 1L]) == 0,
              as.numeric(args[match("--maximum-latitude", args) + 1L]) == 1)
    events <<- c(events, "download:2001")
    directory <- unquote(args[match("--output-directory", args) + 1L])
    filename <- unquote(args[match("--output-filename", args) + 1L])
    file.create(file.path(directory, filename))
    0L
  }
  environment$fwrite <- function(x, file, ...) {
    events <<- c(events, paste0("write:", basename(file)))
    data.table::fwrite(x, file, ...)
  }
  run()

  stopifnot(
    match(paste0("write:", prefix, "2000_processed.csv"), events) <
      match("download:2001", events),
    file.exists(output("2001.nc"))
  )
  daily <- fread(output("processed.csv"))
  stopifnot(nrow(daily) == 4L, identical(sort(unique(daily$Year)), 2000:2001),
            identical(daily[Year == 2000, Month], c(3L, 3L, 4L)),
            identical(daily[Year == 2000, Day], c(1L, 2L, 1L)),
            isTRUE(all.equal(daily[Year == 2000, ES], c(2, 9, 5))))

  monthly_weighted <- fread(output("processed_monthly_weighted.csv"))
  monthly_unweighted <- fread(output("processed_monthly_unweighted.csv"))
  annual_weighted <- fread(output("processed_annual_weighted.csv"))
  annual_unweighted <- fread(output("processed_annual_unweighted.csv"))
  stopifnot(
    isTRUE(all.equal(monthly_weighted[Year == 2000 & Month == 3, ES], 13 / 3)),
    isTRUE(all.equal(monthly_weighted[Year == 2000 & Month == 3, SD],
                     sqrt(mean((c(1, 3, 9) - 13 / 3)^2)))),
    monthly_weighted[Year == 2000 & Month == 3, N] == 3,
    monthly_unweighted[Year == 2000 & Month == 3, ES] == 5.5,
    isTRUE(all.equal(monthly_unweighted[Year == 2000 & Month == 3, SD], sd(c(2, 9)))),
    monthly_unweighted[Year == 2000 & Month == 3, N] == 2,
    isTRUE(all.equal(annual_weighted[Year == 2000, ES], 4.6)),
    isTRUE(all.equal(annual_weighted[Year == 2000, SD],
                     sqrt(mean((c(1, 3, 9, 5, 5) - 4.6)^2)))),
    annual_weighted[Year == 2000, N] == 5,
    isTRUE(all.equal(annual_unweighted[Year == 2000, ES], 16 / 3)),
    isTRUE(all.equal(annual_unweighted[Year == 2000, SD], sd(c(2, 9, 5)))),
    annual_unweighted[Year == 2000, N] == 3,
    is.na(annual_unweighted[Year == 2001, SD]),
    annual_unweighted[Year == 2001, N] == 1
  )

  environment$rast <- function(...) stop("Cached year was reanalysed")
  environment$system2 <- function(...) stop("Cached year was downloaded")
  run()
  stopifnot(isTRUE(all.equal(as.data.frame(fread(output("processed.csv"))),
                            as.data.frame(daily))),
            isTRUE(all.equal(as.data.frame(fread(output("processed_annual_unweighted.csv"))),
                             as.data.frame(annual_unweighted))))

  expect_error <- function(expression, pattern) {
    error <- tryCatch(expression, error = identity)
    stopifnot(inherits(error, "error"),
              grepl(pattern, conditionMessage(error), fixed = TRUE))
  }
  no_coverage <- data.table(UnitId = 7L, ES = NA_real_, SD = NA_real_, N = 0)
  summary <- environment$summarize_weighted(no_coverage, "UnitId")
  stopifnot(is.na(summary$ES), is.na(summary$SD), summary$N == 0)
  no_coverage[, N := NA_real_]
  expect_error(environment$summarize_weighted(no_coverage, "UnitId"),
               "Missing coverage count")

  unlink(c(output("2001.nc"), output("2001_processed.csv")))
  environment$system2 <- function(command, args) {
    directory <- unquote(args[match("--output-directory", args) + 1L])
    filename <- unquote(args[match("--output-filename", args) + 1L])
    writeLines("partial", file.path(directory, filename))
    1L
  }
  before <- sort(list.files(path))
  expect_error(run(), "Download failed for year 2001")
  stopifnot(!file.exists(output("2001.nc")),
            !file.exists(output("2001_processed.csv")),
            identical(sort(list.files(path)), before))

  unlink(output("2000_processed.csv"))
  environment$rast <- function(...) second
  expect_error(run(), "Invalid raster dates for year 2000")
  stopifnot(!file.exists(output("2000_processed.csv")))
})
