local({
  library(data.table)
  library(exactextractr)
  library(lubridate)
  library(sf)
  library(terra)

  path <- tempfile("o2-pixel-first-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  expressions <- parse("data_doxy_model_copernicus.R")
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
  expect_error <- function(expression, pattern) {
    error <- tryCatch(expression, error = identity)
    stopifnot(inherits(error, "error"),
              grepl(pattern, conditionMessage(error), fixed = TRUE))
  }
  equal <- function(actual, expected) {
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected),
                              tolerance = 1e-7)))
  }
  polygon <- function(xmin, xmax) {
    st_polygon(list(matrix(c(xmin, 0, xmax, 0, xmax, 1000, xmin, 1000, xmin, 0),
                           ncol = 2, byrow = TRUE)))
  }
  grids <- st_sf(
    UnitId = c(7L, 7L, 8L, 8L, 9L, 10L),
    GridSize = c(10000L, 10000L, 30000L, 30000L, 60000L, 60000L),
    GridId = c(1L, 2L, 1L, 2L, 1L, 2L),
    GridArea = c(1500000, 2500000, 1000000, 1000000, 1000000, 1000000),
    geometry = st_sfc(polygon(0, 1500), polygon(1500, 4000), polygon(4000, 5000),
                      polygon(5000, 6000), polygon(6000, 7000), polygon(9000, 10000),
                      crs = 3035)
  )
  st_write(grids, file.path(path, "gridunits.shp"), quiet = TRUE)
  r <- rast(nrows = 1, ncols = 7, nlyrs = 3, xmin = 0, xmax = 7000,
            ymin = 0, ymax = 1000, crs = "EPSG:3035")
  values(r) <- cbind(c(1, 3, 10, NA, 20, NA, NA),
                     c(NA, 9, 10, NA, NA, NA, NA),
                     c(5, NA, NA, NA, NA, 40, NA))
  dates <- as.Date(c("2000-07-01", "2000-07-02", "2000-08-01"))
  time(r) <- dates
  year_dir <- file.path(path, "o2_bottom", "2000")
  dir.create(year_dir, recursive = TRUE)
  first_file <- file.path(year_dir, "first.nc")
  second_file <- file.path(year_dir, "second.nc")
  writeCDF(r[[c(3, 1)]], first_file, varname = "o2", overwrite = TRUE)
  writeCDF(r[[2]], second_file, varname = "o2", overwrite = TRUE)
  reads <- 0L
  environment$rast <- function(file) {
    reads <<- reads + 1L
    terra::rast(file)
  }
  output <- function(suffix) file.path(path, paste0("o2_bottom_", suffix))
  fwrite(data.table(ES = -999), output("2000_processed.csv"))
  saveRDS(list(key = NULL, result = NULL), output("2000_pixel_first_v3.rds"))
  run()

  annual <- fread(output("annual_weighted.csv"))
  unweighted <- fread(output("annual_unweighted.csv"))
  monthly <- fread(output("monthly_weighted.csv"))
  monthly_unweighted <- fread(output("monthly_unweighted.csv"))
  daily <- fread(output("processed.csv"))
  indicator_path <- file.path(path, "Indicator_DOXY_MODEL_02_copernicus_2000-2000.csv")
  indicator <- fread(indicator_path)
  grid_es <- c(1.9, 23.3 / 3)
  grid_variance <- c(
    weighted.mean((c(1.2, 3.3) - grid_es[1])^2, c(1, 0.5)),
    weighted.mean((c(3.3, 10) - grid_es[2])^2, c(0.5, 1))
  )
  equal(annual[UnitId == 7, ES], 167 / 30)
  equal(unweighted[UnitId == 7, ES], 29 / 6)
  equal(annual[UnitId == 7, SD],
        sqrt(weighted.mean(grid_variance + (grid_es - 167 / 30)^2, c(1.5, 2.5))))
  equal(unweighted[UnitId == 7, SD],
        sqrt(mean(grid_variance + (grid_es - 29 / 6)^2)))
  equal(annual[UnitId == 7, N], 6)
  equal(unweighted[UnitId == 7, N], 6)
  equal(annual[UnitId == 7, GridArea], 4000000)
  equal(monthly[UnitId == 7 & Month == 7, ES], 331 / 60)
  equal(monthly_unweighted[UnitId == 7 & Month == 7, ES], 143 / 30)
  equal(monthly[UnitId == 7 & Month == 7, N], 5)
  equal(monthly[UnitId == 7 & Month == 8, ES], 5)
  equal(monthly[UnitId == 7 & Month == 8, SD], 0)
  equal(monthly[UnitId == 7 & Month == 8, GridArea], 1500000)
  equal(daily[UnitId == 7, ES], c(65 / 12, 113 / 12, 5))
  stopifnot(
    annual[UnitId == 7, NM] == 2L,
    annual[UnitId == 8, NM] == 2L,
    all(annual$IndicatorId == 402L),
    all(unweighted$IndicatorId == 402L),
    all(monthly$IndicatorId == 402L),
    all(monthly_unweighted$IndicatorId == 402L),
    all(daily$IndicatorId == 402L),
    identical(names(indicator), c("UnitID", "Period", "ES", "SD", "N", "NM", "GridArea")),
    isTRUE(all.equal(indicator, annual[N > 0, .(
      UnitID = UnitId, Period = Year, ES, SD, N, NM, GridArea
    )])),
    all(monthly[UnitId == 8, NM] == 1L),
    identical(names(annual), c("IndicatorId", "UnitId", "Year", "ES", "SD", "N", "NM", "GridArea")),
    identical(names(monthly), c("IndicatorId", "UnitId", "Year", "Month", "ES", "SD", "N", "NM", "GridArea")),
    !isTRUE(all.equal(annual[UnitId == 7, ES], mean(daily[UnitId == 7, ES]))),
    identical(names(daily), c("IndicatorId", "UnitId", "Year", "Month", "Day", "ES", "SD", "N")),
    identical(daily[UnitId == 7, Month], c(7L, 7L, 8L)),
    all(is.na(annual[UnitId %in% c(9, 10), ES])),
    all(is.na(annual[UnitId %in% c(9, 10), SD])),
    all(annual[UnitId %in% c(9, 10), N] == 0),
    all(annual[UnitId %in% c(9, 10), NM] == 0),
    all(annual[UnitId %in% c(9, 10), GridArea] == 0)
  )
  cached <- readRDS(output("2000_pixel_first_v4.rds"))
  equal(cached$result$annual_grids[UnitId == 7, ES], grid_es)
  equal(cached$result$annual_grids[UnitId == 7, N], c(3, 3))
  equal(cached$result$annual_grids[UnitId == 7, SD], sqrt(grid_variance))

  percentile_raster <- rast(nrows = 1, ncols = 1, nlyrs = 21,
                            xmin = 0, xmax = 1000, ymin = 0, ymax = 1000,
                            crs = "EPSG:3035")
  values(percentile_raster) <- matrix(c(1:20, NA), nrow = 1)
  percentile_dates <- as.Date("2000-07-01") + 0:20
  percentile_result <- environment$summarize_pixel_period(
    percentile_raster, percentile_dates, grids[1, ], 1
  )
  equal(percentile_result$ES, 1.95)
  equal(percentile_result$N, 20)

  previous_reads <- reads
  run()
  stopifnot(reads == previous_reads,
            isTRUE(all.equal(as.data.frame(fread(output("annual_weighted.csv"))),
                             as.data.frame(annual))))
  settings$indicator_id <- 999L
  run()
  stopifnot(reads > previous_reads,
            all(fread(output("annual_weighted.csv"))$IndicatorId == 999L),
            all(fread(output("processed.csv"))$IndicatorId == 999L))
  settings$indicator_id <- 402L
  previous_reads <- reads
  run()
  stopifnot(reads > previous_reads,
            all(fread(output("annual_weighted.csv"))$IndicatorId == 402L))
  previous_reads <- reads
  settings$months <- 8L
  run()
  stopifnot(reads > previous_reads)
  august <- fread(output("annual_weighted.csv"))
  equal(august[UnitId == 7, ES], 5)
  equal(august[UnitId == 7, N], 1)
  stopifnot(august[UnitId == 7, NM] == 1L)

  settings$months <- 7:8
  settings$oxygen_conversion_factor <- 0.032
  run()
  converted <- fread(output("annual_weighted.csv"))
  converted_monthly <- fread(output("monthly_weighted.csv"))
  equal(converted$ES, annual$ES * 0.032)
  equal(converted$SD, annual$SD * 0.032)
  equal(converted$N, annual$N)
  equal(converted_monthly$ES, monthly$ES * 0.032)
  equal(converted_monthly$SD, monthly$SD * 0.032)
  previous_reads <- reads
  Sys.setFileTime(first_file, Sys.time() + 2)
  run()
  stopifnot(reads > previous_reads)
  previous_reads <- reads
  grids$GridArea[1] <- 3000000
  st_write(grids, file.path(path, "gridunits.shp"), delete_layer = TRUE, quiet = TRUE)
  run()
  stopifnot(reads > previous_reads)
  equal(fread(output("annual_weighted.csv"))[UnitId == 7, GridArea], 5500000)

  environment$rast <- function(file) r[[1]]
  expect_error(environment$read_oxygen_year(c(first_file, second_file), 2000, 7:8),
               "Duplicate oxygen date")
  expect_error(environment$read_oxygen_year(first_file, 2001, 7:8),
               "Invalid time metadata")
  expect_error(environment$read_oxygen_year(first_file, 2000, 1:2),
               "No selected oxygen dates")
  environment$rast <- function(file) {
    if (file == first_file) r[[1]] else shift(r[[2]], dx = 1)
  }
  expect_error(environment$read_oxygen_year(c(first_file, second_file), 2000, 7:8),
               "Inconsistent oxygen raster grid")
  missing_time <- r[[1]]
  time(missing_time) <- NULL
  environment$rast <- function(file) missing_time
  expect_error(environment$read_oxygen_year(first_file, 2000, 7:8), "Invalid time metadata")

  invalid <- rbind(grids, grids[1, ])
  st_write(invalid, file.path(path, "invalid.shp"), quiet = TRUE)
  expect_error(environment$read_gridunits(file.path(path, "invalid.shp")), "Duplicate grid-unit key")
  grids$GridArea[1] <- NA_real_
  st_write(grids, file.path(path, "invalid.shp"), delete_layer = TRUE, quiet = TRUE)
  expect_error(environment$read_gridunits(file.path(path, "invalid.shp")),
               "Invalid grid-unit identifiers or areas")

  geographic <- rast(nrows = 2, ncols = 1, xmin = 0, xmax = 1,
                      ymin = 0, ymax = 60, crs = "EPSG:4326")
  values(geographic) <- c(10, 0)
  time(geographic) <- as.Date("2000-07-01")
  geographic_grids <- st_as_sf(as.polygons(ext(geographic), crs = crs(geographic)))
  geographic_grids$UnitId <- 1L
  geographic_grids$GridSize <- 10000L
  geographic_grids$GridId <- 1L
  geographic_grids$GridArea <- 1000000
  environment$rast <- function(file) geographic
  geographic_result <- environment$process_oxygen_year(
    first_file, 2000, 7:8, st_transform(geographic_grids, 3035), 1
  )
  equal(geographic_result$annual_weighted$ES, 10 * (1 - 1 / sqrt(3)))
  equal(geographic_result$annual_weighted$N, 2)

  curvilinear_path <- file.path(path, "curvilinear.nc")
  x <- ncdf4::ncdim_def("x", "", 1:3)
  y <- ncdf4::ncdim_def("y", "", 1:3)
  t <- ncdf4::ncdim_def("time", "days since 2000-07-01", 0:1)
  variables <- list(
    ncdf4::ncvar_def("nav_lon", "degrees_east", list(x, y), prec = "double"),
    ncdf4::ncvar_def("nav_lat", "degrees_north", list(x, y), prec = "double"),
    ncdf4::ncvar_def("o2", "mmol m-3", list(x, y, t), missval = -9999),
    ncdf4::ncvar_def("expected", "mmol m-3", list(x, y), missval = -9999)
  )
  nc <- ncdf4::nc_create(curvilinear_path, variables)
  ncdf4::ncatt_put(nc, 0, "Conventions", "CF-1.6")
  ncdf4::ncatt_put(nc, "nav_lon", "standard_name", "longitude")
  ncdf4::ncatt_put(nc, "nav_lat", "standard_name", "latitude")
  ncdf4::ncatt_put(nc, "o2", "coordinates", "nav_lon nav_lat")
  ncdf4::ncatt_put(nc, "expected", "coordinates", "nav_lon nav_lat")
  ncdf4::ncvar_put(nc, "nav_lon", matrix(rep(-5:-3, 3) + rep(c(0, 0.1, 0.2), each = 3), 3))
  ncdf4::ncvar_put(nc, "nav_lat", matrix(rep(50:52, each = 3), 3))
  ncdf4::ncvar_put(nc, "o2", array(c(seq(1, 17, 2), NA, 9, rep(NA, 7)), c(3, 3, 2)))
  ncdf4::ncvar_put(nc, "expected", matrix(c(1, 3.3, seq(5, 17, 2)), 3))
  ncdf4::nc_close(nc)
  expected_native <- terra::rast(paste0('NETCDF:"', curvilinear_path, '":expected'))
  curvilinear <- terra::rast(paste0('NETCDF:"', curvilinear_path, '":o2'))
  stopifnot(has.geoloc(curvilinear))
  template <- rast(project(curvilinear[[1]], "EPSG:4326", method = "near"))
  expected_rectified <- project(expected_native, template, method = "near")
  curvilinear_grids <- st_as_sf(as.polygons(ext(template), crs = crs(template)))
  curvilinear_grids$UnitId <- 1L
  curvilinear_grids$GridSize <- 10000L
  curvilinear_grids$GridId <- 1L
  curvilinear_grids$GridArea <- 1000000
  environment$rast <- function(file) {
    if (identical(file, curvilinear_path)) curvilinear else terra::rast(file)
  }
  curvilinear_result <- environment$process_oxygen_year(
    curvilinear_path, 2000, 7, curvilinear_grids, 1
  )
  expected_mean <- exact_extract(expected_rectified, curvilinear_grids,
                                "weighted_mean", weights = "area", progress = FALSE)
  equal(curvilinear_result$annual_weighted$ES, expected_mean)
  stopifnot(curvilinear_result$annual_weighted$N > 0,
            curvilinear_result$annual_weighted$NM == 1L,
            nrow(curvilinear_result$daily) == 2L)

  values(geographic) <- NA_real_
  environment$rast <- function(file) geographic
  expect_error(environment$process_oxygen_year(first_file, 2000, 7, geographic_grids, 1),
               "No valid oxygen pixels intersect")

  cat("Pixel-first bottom oxygen workflow tests passed\n")
})
