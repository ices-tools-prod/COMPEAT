read_gridunits <- function(path) {
  grids <- st_read(path, quiet = TRUE)
  fields <- c("UnitId", "GridSize", "GridId", "GridArea")
  if (!all(fields %in% names(grids))) stop("Missing grid-unit identifiers or areas")
  attributes <- as.data.table(st_drop_geometry(grids))[, ..fields]
  if (anyNA(attributes) || any(!is.finite(attributes$GridArea)) ||
      any(attributes$GridArea <= 0)) {
    stop("Invalid grid-unit identifiers or areas")
  }
  if (anyDuplicated(attributes[, .(UnitId, GridSize, GridId)])) {
    stop("Duplicate grid-unit key")
  }
  if (any(attributes[, uniqueN(GridSize), by = UnitId]$V1 != 1L)) {
    stop("Multiple grid sizes configured for an assessment unit")
  }
  if (is.na(st_crs(grids)) || any(st_is_empty(grids)) ||
      anyNA(st_is_valid(grids)) || any(!st_is_valid(grids))) {
    stop("Invalid grid-unit geometries or CRS")
  }
  grids$GridArea <- as.numeric(grids$GridArea)
  grids[, fields]
}

read_oxygen_year <- function(files, current_year, selected_months) {
  rasters <- list()
  dates <- as.Date(character())
  for (file in files) {
    r <- rast(file)
    raster_dates <- as.Date(time(r), tz = "UTC")
    if (length(raster_dates) != nlyr(r) || anyNA(raster_dates) ||
        any(year(raster_dates) != current_year)) {
      stop("Invalid time metadata for year ", current_year, ": ", file)
    }
    selected <- which(month(raster_dates) %in% selected_months)
    if (!length(selected)) next
    r <- r[[selected]]
    if (length(rasters) &&
        !compareGeom(rasters[[1]], r, res = TRUE, tolerance = 0, stopOnError = FALSE)) {
      stop("Inconsistent oxygen raster grid: ", file)
    }
    rasters[[length(rasters) + 1L]] <- r
    dates <- c(dates, raster_dates[selected])
  }
  if (!length(rasters)) stop("No selected oxygen dates for year ", current_year)
  if (anyDuplicated(dates)) stop("Duplicate oxygen date for year ", current_year)
  r <- do.call(c, rasters)
  ordering <- order(dates)
  list(raster = r[[ordering]], dates = dates[ordering])
}

rectify_pixel_summaries <- function(pixels, geolocation, template) {
  raster_path <- tempfile(fileext = ".tif")
  vrt_path <- tempfile(fileext = ".vrt")
  on.exit(unlink(c(raster_path, vrt_path)))
  writeRaster(pixels, raster_path, datatype = "FLT8S", NAflag = NaN)
  gdal_utils("translate", raster_path, vrt_path, options = c("-of", "VRT"), quiet = TRUE)
  xml <- readLines(vrt_path, warn = FALSE)
  xml <- xml[!grepl("<GeoTransform>", xml, fixed = TRUE)]
  escape_xml <- function(value) {
    value <- gsub("&", "&amp;", value, fixed = TRUE)
    value <- gsub("<", "&lt;", value, fixed = TRUE)
    gsub(">", "&gt;", value, fixed = TRUE)
  }
  metadata <- paste0('    <MDI key="', names(geolocation), '">',
                     escape_xml(unlist(geolocation)), "</MDI>")
  writeLines(c(xml[1], '  <Metadata domain="GEOLOCATION">', metadata,
               "  </Metadata>", xml[-1]), vrt_path)
  georeferenced <- rast(vrt_path)
  if (!has.geoloc(georeferenced)) stop("Cannot georeference oxygen pixel summaries")
  result <- project(georeferenced, template, method = "near")
  names(result) <- names(pixels)
  result
}
