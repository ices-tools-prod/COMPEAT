local({
  library(data.table)
  library(exactextractr)
  library(lubridate)
  library(sf)
  library(terra)

  path <- tempfile("o2-pixel-days-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  expressions <- parse("data_doxy_model_copernicus_pixel_days.R")
  settings <- list(data_path = path, year_start = 2000, year_end = 2000,
                   months = 7:8, oxygen_conversion_factor = 1)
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
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected),
                              tolerance = 1e-7)))
  }
  expect_error <- function(expression, pattern) {
    error <- tryCatch(expression, error = identity)
    stopifnot(inherits(error, "error"),
              grepl(pattern, conditionMessage(error), fixed = TRUE))
  }
  polygon <- function(xmin, xmax) {
    st_polygon(list(matrix(c(xmin, 0, xmax, 0, xmax, 1000, xmin, 1000, xmin, 0),
                           ncol = 2, byrow = TRUE)))
  }
  grids <- st_sf(
    UnitId = c(7L, 7L, 8L), GridSize = 10000L,
    GridId = c(1L, 2L, 1L), GridArea = c(1500000, 1000000, 1000000),
    geometry = st_sfc(polygon(0, 1500), polygon(1500, 2500),
                      polygon(3000, 4000), crs = 3035)
  )
  st_write(grids, file.path(path, "gridunits.shp"), quiet = TRUE)
  r <- rast(nrows = 1, ncols = 3, nlyrs = 20, xmin = 0, xmax = 3000,
            ymin = 0, ymax = 1000, crs = "EPSG:3035")
  observations <- matrix(10, nrow = 3, ncol = 20)
  observations[, 1] <- c(1, 2, 3)
  observations[2, 2] <- NA
  values(r) <- observations
  time(r) <- c(as.Date("2000-07-01") + 0:9, as.Date("2000-08-01") + 0:9)
  year_dir <- file.path(path, "o2_bottom", "2000")
  dir.create(year_dir, recursive = TRUE)
  source_file <- file.path(year_dir, "oxygen.nc")
  writeCDF(r, source_file, varname = "o2", overwrite = TRUE)

  old_output <- file.path(path, "o2_bottom_annual_weighted.csv")
  writeLines("previous indicator", old_output)
  run()
  annual <- fread(file.path(path, "o2_bottom_annual_pixel_days.csv"))
  indicator <- fread(file.path(path, "Indicator_DOXY_MODEL_02_copernicus_pixel_days_2000-2000.csv"))
  equal(annual[UnitId == 7, ES], 3)
  equal(annual[UnitId == 7, N], 49)
  equal(annual[UnitId == 7, GridArea], 2500000)
  expected_values <- as.vector(observations)
  weights <- rep(c(1, 1, 0.5), 20)
  valid <- !is.na(expected_values)
  mean_value <- weighted.mean(expected_values[valid], weights[valid])
  equal(annual[UnitId == 7, SD],
        sqrt(weighted.mean((expected_values[valid] - mean_value)^2, weights[valid])))
  stopifnot(annual[UnitId == 7, NM] == 2L,
            is.na(annual[UnitId == 8, ES]),
            annual[UnitId == 8, N] == 0,
            annual[UnitId == 8, NM] == 0,
            annual[UnitId == 8, GridArea] == 0,
            nrow(indicator) == 1L,
            identical(names(indicator), c("UnitID", "Period", "ES", "SD", "N", "NM", "GridArea")),
            identical(readLines(old_output), "previous indicator"))

  equal(environment$weighted_empirical_percentile(c(10, 1, 2), c(1, 1, 1), 0.05), 1)
  equal(environment$weighted_empirical_percentile(c(1, 2), c(1, 19), 0.05), 1)
  equal(environment$weighted_empirical_percentile(c(1, 2), c(1, 20), 0.05), 2)
  expect_error(environment$weighted_empirical_percentile(1, 0, 0.05), "Invalid values")

  geographic <- rast(nrows = 2, ncols = 1, nlyrs = 7, xmin = 0, xmax = 1,
                     ymin = 0, ymax = 80, crs = "EPSG:4326")
  values(geographic) <- matrix(c(0, 10, rep(10, 12)), nrow = 2)
  geographic_grids <- st_as_sf(as.polygons(ext(geographic), crs = crs(geographic)))
  geographic_grids$UnitId <- 1L
  geographic_grids$GridSize <- 10000L
  geographic_grids$GridId <- 1L
  geographic_grids$GridArea <- 1000000
  geographic_result <- environment$summarize_pixel_days(
    geographic, as.Date("2000-07-01") + 0:6, geographic_grids, 2000, 1
  )
  equal(geographic_result$ES, 10)
  equal(geographic_result$N, 14)

  settings$months <- 8L
  settings$oxygen_conversion_factor <- 0.032
  run()
  august <- fread(file.path(path, "o2_bottom_annual_pixel_days.csv"))
  equal(august[UnitId == 7, ES], 0.32)
  equal(august[UnitId == 7, N], 25)
  stopifnot(august[UnitId == 7, NM] == 1L)

  missing <- r
  values(missing) <- NA_real_
  expect_error(environment$summarize_pixel_days(missing, time(r), grids, 2000, 1),
               "No valid oxygen pixels intersect")

  curvilinear_path <- file.path(path, "curvilinear.nc")
  x <- ncdf4::ncdim_def("x", "", 1:3)
  y <- ncdf4::ncdim_def("y", "", 1:3)
  t <- ncdf4::ncdim_def("time", "days since 2000-07-01", 0:1)
  variables <- list(
    ncdf4::ncvar_def("nav_lon", "degrees_east", list(x, y), prec = "double"),
    ncdf4::ncvar_def("nav_lat", "degrees_north", list(x, y), prec = "double"),
    ncdf4::ncvar_def("o2", "mmol m-3", list(x, y, t), missval = -9999)
  )
  nc <- ncdf4::nc_create(curvilinear_path, variables)
  ncdf4::ncatt_put(nc, 0, "Conventions", "CF-1.6")
  ncdf4::ncatt_put(nc, "nav_lon", "standard_name", "longitude")
  ncdf4::ncatt_put(nc, "nav_lat", "standard_name", "latitude")
  ncdf4::ncatt_put(nc, "o2", "coordinates", "nav_lon nav_lat")
  ncdf4::ncvar_put(nc, "nav_lon", matrix(rep(-5:-3, 3) + rep(c(0, 0.1, 0.2), each = 3), 3))
  ncdf4::ncvar_put(nc, "nav_lat", matrix(rep(50:52, each = 3), 3))
  ncdf4::ncvar_put(nc, "o2", array(c(1:9, 10:18), c(3, 3, 2)))
  ncdf4::nc_close(nc)
  native <- rast(curvilinear_path)
  stopifnot(all(has.geoloc(native)))
  template <- rast(project(native[[1]], "EPSG:4326", method = "near"))
  direct <- project(native, template, method = "near")
  curvilinear_grids <- st_as_sf(as.polygons(ext(template), crs = crs(template)))
  curvilinear_grids$UnitId <- 1L
  curvilinear_grids$GridSize <- 10000L
  curvilinear_grids$GridId <- 1L
  curvilinear_grids$GridArea <- 1000000
  expected <- environment$summarize_pixel_days(
    direct, as.Date(c("2000-07-01", "2000-07-02")), curvilinear_grids, 2000, 1
  )
  actual <- environment$process_pixel_days_year(
    curvilinear_path, 2000, 7L, curvilinear_grids, 1
  )
  stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-7)))
  cat("Pixel-day bottom oxygen workflow tests passed\n")
})
