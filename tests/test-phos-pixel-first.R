local({
  library(data.table)
  library(exactextractr)
  library(lubridate)
  library(sf)
  library(terra)

  path <- tempfile("phos-pixel-first-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  expressions <- parse("data_phos_model_copernicus.R")
  settings <- list(
    data_path = path, executable_path = file.path(path, "copernicusmarine.exe"),
    year_start = 2000L, year_end = 2001L,
    output_file = file.path(path, "indicator.csv")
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
  equal <- function(actual, expected) {
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = 1e-7)))
  }
  expect_error <- function(expression, pattern) {
    error <- tryCatch(expression, error = identity)
    stopifnot(inherits(error, "error"),
              grepl(pattern, conditionMessage(error), fixed = TRUE))
  }

  polygon <- function(xmin, xmax) {
    st_polygon(list(matrix(c(xmin, 0, xmax, 0, xmax, 1, xmin, 1, xmin, 0),
                           ncol = 2, byrow = TRUE)))
  }
  grids <- st_sf(
    UnitId = c(7L, 7L, 9L), GridSize = 10000L, GridId = 1:3,
    GridArea = c(1000000, 3000000, 1000000),
    geometry = st_sfc(polygon(0, 1), polygon(1, 2), polygon(3, 4), crs = 4326)
  )
  st_write(grids, file.path(path, "gridunits.shp"), quiet = TRUE)

  fixture <- function(filename, dates, unit = "mmol m-3", depth_unit = "m") {
    dimensions <- list(
      ncdf4::ncdim_def("longitude", "degrees_east", c(0.5, 1.5)),
      ncdf4::ncdim_def("latitude", "degrees_north", c(0.5, 1.5)),
      ncdf4::ncdim_def("depth", depth_unit, c(0, 5, 10, 20)),
      ncdf4::ncdim_def("time", "days since 1970-01-01", as.numeric(dates))
    )
    variable <- ncdf4::ncvar_def("po4", unit, dimensions, missval = -9999, prec = "double")
    nc <- ncdf4::nc_create(filename, variable)
    on.exit(ncdf4::nc_close(nc))
    data <- array(1000, dim = c(2, 2, 4, length(dates)))
    data[1, 1, 1:3, 1] <- c(1, NA, 3)
    data[1, 1, 1:3, 2] <- c(2, 4, 6)
    data[1, 1, 1:3, 3] <- c(6, 8, 10)
    data[1, 1, 1:3, 4] <- c(10, 12, 14)
    data[2, 1, 1:3, 1] <- c(8, 10, 12)
    data[2, 1, 1:3, 2] <- NA
    data[2, 1, 1:3, 3] <- c(18, 20, 22)
    data[2, 1, 1:3, 4] <- c(28, 30, 32)
    data[, 2, , ] <- data[, 1, , ]
    ncdf4::ncvar_put(nc, variable, data)
  }
  dates <- as.Date(c("1999-12-01", "1999-12-02", "2000-01-01", "2000-02-29",
                     "1999-01-01", "2000-03-01", "2000-12-01"))
  first_fixture <- file.path(path, "first-fixture.nc")
  second_fixture <- file.path(path, "second-fixture.nc")
  fixture(first_fixture, dates)
  fixture(second_fixture, as.Date(c("2000-12-01", "2000-12-02", "2001-01-01", "2001-02-28")))
  file.create(settings$executable_path)
  downloads <- 0L
  environment$system2 <- function(command, args) {
    downloads <<- downloads + 1L
    value <- function(flag) args[match(flag, args) + 1L]
    expected_year <- 1999L + downloads
    stopifnot(
      command == settings$executable_path,
      value("--dataset-id") == "cmems_mod_nws_bgc-po4_my_7km-3D_P1D-m",
      value("--variable") == "po4",
      value("--start-datetime") == sprintf("%04d-12-01", expected_year - 1L),
      value("--end-datetime") == if (expected_year == 2000L) {
        "2000-02-29T23:59:59"
      } else "2001-02-28T23:59:59",
      value("--minimum-depth") == "0", value("--maximum-depth") == "10",
      value("--coordinates-selection-method") == "inside",
      as.numeric(value("--minimum-longitude")) == 0,
      as.numeric(value("--maximum-longitude")) == 4,
      as.numeric(value("--minimum-latitude")) == 0,
      as.numeric(value("--maximum-latitude")) == 1
    )
    unquote <- function(value) gsub('^"|"$', "", value)
    target <- file.path(unquote(value("--output-directory")), unquote(value("--output-filename")))
    stopifnot(file.copy(if (downloads == 1L) first_fixture else second_fixture, target))
    0L
  }
  reads <- 0L
  environment$rast <- function(...) {
    reads <<- reads + 1L
    terra::rast(...)
  }
  run()
  prefix <- "cmems_mod_nws_bgc-po4_my_7km-3D_P1D-m_"
  output <- function(suffix) fread(file.path(path, paste0(prefix, suffix, ".csv")))
  annual <- output("processed_annual_weighted")
  unweighted <- output("processed_annual_unweighted")
  monthly <- output("processed_monthly_weighted")
  daily <- output("processed")
  equal(annual[UnitId == 7, ES], rep(16.625, 2))
  equal(annual[UnitId == 7, SD], rep(sqrt(34.171875), 2))
  equal(unweighted[UnitId == 7, ES], rep(13.25, 2))
  equal(unweighted[UnitId == 7, SD], rep(6.75, 2))
  equal(annual[UnitId == 7, N], rep(7, 2))
  equal(annual[UnitId == 7, GridArea], rep(4000000, 2))
  equal(monthly[UnitId == 7 & Year == 2000 & Month == 12, ES], 8.25)
  equal(monthly[UnitId == 7 & Year == 2000 & Month == 1, ES], 17)
  equal(monthly[UnitId == 7 & Year == 2000 & Month == 2, ES], 25.5)
  equal(daily[UnitId == 7 & Year == 2000, ES], c(17, 25.5, 8, 4))
  stopifnot(
    downloads == 2L, all(annual[UnitId == 7, NM] == 3L),
    all(annual$IndicatorId == 202L),
    identical(daily[UnitId == 7 & Year == 2000, Month], c(1L, 2L, 12L, 12L)),
    all(is.na(annual[UnitId == 9, ES])), all(annual[UnitId == 9, N] == 0),
    identical(names(fread(settings$output_file)),
              c("UnitID", "Period", "ES", "SD", "N", "NM", "GridArea")),
    isTRUE(all.equal(fread(settings$output_file), annual[N > 0, .(
      UnitID = UnitId, Period = Year, ES, SD, N, NM, GridArea
    )]))
  )
  previous_reads <- reads
  run()
  stopifnot(reads == previous_reads, downloads == 2L)
  settings$depth_range <- c(0, 0)
  run()
  stopifnot(reads > previous_reads)
  equal(output("processed_annual_weighted")[UnitId == 7, ES], rep(14.6875, 2))
  settings$depth_range <- c(0, 10)
  previous_reads <- reads
  settings$indicator_id <- 999L
  run()
  stopifnot(reads > previous_reads,
            all(output("processed_annual_weighted")$IndicatorId == 999L))

  equal(environment$phosphate_conversion_factor("mmol/m^3"), 1)
  equal(environment$phosphate_conversion_factor("umol/l"), 1)
  expect_error(environment$phosphate_conversion_factor("mg/l"), "Unsupported phosphate")
  expect_error(environment$read_phosphate_year(first_fixture, 2002, c(0, 10)),
               "No phosphate dates/depths")
  expect_error(environment$read_phosphate_year(first_fixture, 2000, c(30, 40)),
               "No phosphate dates/depths")
  invalid_file <- file.path(path, "invalid.nc")
  fixture(invalid_file, dates, depth_unit = "cm")
  expect_error(environment$read_phosphate_year(invalid_file, 2000, c(0, 10)),
               "Missing phosphate depth metadata")
  duplicate <- terra::rast(first_fixture, subds = "po4")
  time(duplicate) <- rep(as.Date("1999-12-01"), nlyr(duplicate))
  environment$rast <- function(...) duplicate
  expect_error(environment$read_phosphate_year(first_fixture, 2000, c(0, 10)),
               "Duplicate phosphate date/depth")
  all_missing <- terra::rast(second_fixture, subds = "po4")
  values(all_missing) <- NA_real_
  environment$rast <- function(...) all_missing
  expect_error(environment$process_phosphate_year(second_fixture, 2001, grids, c(0, 10)),
               "No valid phosphate pixels")

  environment$rast <- function(...) terra::rast(...)
  environment$system2 <- function(...) 1L
  settings$year_start <- 2002L
  settings$year_end <- 2002L
  expect_error(run(), "Download failed for winter year 2002")
  stopifnot(!file.exists(file.path(path, paste0(prefix, "2002.nc"))))
})
