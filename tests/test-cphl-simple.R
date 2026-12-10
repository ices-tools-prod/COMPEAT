local({
  library(sf)
  library(data.table)
  library(terra)
  library(lubridate)

  path <- tempfile("cphl-simple-tests-")
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE))
  environment <- new.env(parent = globalenv())
  expressions <- parse("data_cphl_eo_copernicus_simple.R")
  output_path <- file.path(path, "Indicator_CPHL_EO_02_simple.csv")
  settings <- list(
    data_path = path,
    year_start = 2000,
    year_end = 2000,
    output_file = output_path
  )

  first <- rast(nrows = 1, ncols = 2, nlyrs = 3,
                xmin = 0, xmax = 2, ymin = 0, ymax = 1, crs = "EPSG:4326")
  values(first) <- cbind(c(1, 3), c(NA, 9), c(5, 5))
  time(first) <- as.Date(c("2000-03-01", "2000-03-02", "2000-04-01"))

  polygons <- st_sfc(
    st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                           ncol = 2, byrow = TRUE))),
    st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0),
                           ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  gridunits <- st_sf(
    UnitId = c(7L, 7L), GridSize = c(10000L, 10000L),
    GridId = c(1L, 2L), GridArea = c(100, 200), geometry = polygons
  )
  file.create(file.path(path, "cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_2000.nc"))
  environment$st_read <- function(...) gridunits
  environment$rast <- function(...) first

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

  result <- fread(output_path)
  stopifnot(
    nrow(result) == 1L,
    result$UnitID == 7L,
    result$Period == 2000L,
    isTRUE(all.equal(result$ES, 4.6)),
    isTRUE(all.equal(result$SD, sd(c(1, 3, 9, 5, 5)))),
    result$N == 5,
    result$NM == 2L,
    result$GridArea == 300
  )
})
