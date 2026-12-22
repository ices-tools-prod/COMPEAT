library(data.table)
library(exactextractr)
library(lubridate)
library(sf)
library(terra)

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

rectify_oxygen_pixels <- function(pixels, geolocation, template) {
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
  if (!has.geoloc(georeferenced)) stop("Cannot georeference oxygen pixels")
  result <- project(georeferenced, template, method = "near")
  names(result) <- names(pixels)
  result
}

indicator_id <- 402L
year_start <- 2015
year_end <- 2025
months <- 7:10
oxygen_conversion_factor <- 0.032
data_path <- "data"

weighted_empirical_percentile <- function(values, weights, probability) {
  if (!length(values) || length(values) != length(weights) ||
      any(!is.finite(values)) || any(!is.finite(weights)) ||
      any(weights <= 0) || length(probability) != 1L ||
      !is.finite(probability) || probability < 0 || probability > 1) {
    stop("Invalid values, weights, or probability for weighted percentile")
  }
  ordering <- order(values)
  values <- values[ordering]
  weights <- weights[ordering]
  index <- which(cumsum(weights) >= probability * sum(weights))[1]
  values[index]
}

summarize_pixel_days <- function(r, dates, grids, current_year, conversion_factor) {
  if (length(dates) != nlyr(r) || anyNA(dates) ||
      !is.finite(conversion_factor) || conversion_factor <= 0) {
    stop("Invalid oxygen dates or conversion factor")
  }
  if (!nzchar(crs(r))) stop("Missing oxygen raster CRS")
  grids <- st_transform(grids, crs(r))
  groups <- split(seq_len(nrow(grids)), grids$UnitId)
  unit_ids <- vapply(groups, function(i) grids$UnitId[i[1]], grids$UnitId[1])
  units <- st_sf(
    UnitId = unname(unit_ids),
    geometry = st_sfc(lapply(groups, function(i) {
      st_union(st_geometry(grids)[i])[[1]]
    }), crs = st_crs(grids))
  )

  names(r) <- paste0("d", seq_along(dates))
  grid_coverage <- exact_extract(sum(!is.na(r)), grids, "max", progress = FALSE)
  grid_attributes <- as.data.table(st_drop_geometry(grids))
  grid_attributes[, covered := !is.na(grid_coverage) & grid_coverage > 0]
  areas <- grid_attributes[covered == TRUE, .(GridArea = sum(GridArea)), by = UnitId]

  results <- lapply(seq_len(nrow(units)), function(i) {
    message("Summarizing pixel-days for unit ", units$UnitId[i], " in ", current_year)
    stats <- exact_extract(
      r, units[i, ],
      function(values, coverage_fraction, weights) {
        values <- as.matrix(values)
        if (any(is.infinite(values))) stop("Non-finite oxygen pixel value")
        valid <- !is.na(values)
        if (!any(valid)) {
          return(data.frame(ES = NA_real_, SD = NA_real_, N = 0, NM = 0L))
        }
        areas <- coverage_fraction * weights
        contributing <- rowSums(valid) > 0
        if (any(!is.finite(areas[contributing])) || any(areas[contributing] <= 0)) {
          stop("Invalid pixel intersection areas")
        }
        pixel_values <- as.vector(values)[as.vector(valid)] * conversion_factor
        pixel_weights <- rep(areas, ncol(values))[as.vector(valid)]
        mean_value <- weighted.mean(pixel_values, pixel_weights)
        data.frame(
          ES = weighted_empirical_percentile(pixel_values, pixel_weights, 0.05),
          SD = sqrt(weighted.mean((pixel_values - mean_value)^2, pixel_weights)),
          N = sum(rep(coverage_fraction, ncol(values))[as.vector(valid)]),
          NM = length(unique(month(dates[colSums(valid) > 0])))
        )
      },
      weights = "area", progress = FALSE
    )
    data.table(IndicatorId = indicator_id, UnitId = units$UnitId[i],
               Year = as.integer(current_year), stats)
  })
  result <- rbindlist(results)
  result[areas, GridArea := i.GridArea, on = "UnitId"]
  result[is.na(GridArea), GridArea := 0]
  if (!any(result$N > 0)) {
    stop("No valid oxygen pixels intersect the grid units for year ", current_year)
  }
  result[]
}

process_pixel_days_year <- function(files, current_year, selected_months, grids,
                                    conversion_factor) {
  input <- read_oxygen_year(files, current_year, selected_months)
  r <- input$raster
  if (!nzchar(crs(r))) stop("Missing oxygen raster CRS")
  geolocation_flags <- has.geoloc(r)
  if (any(geolocation_flags)) {
    if (!all(geolocation_flags)) stop("Mixed oxygen raster georeferencing")
    reference <- r[[1]]
    source <- sources(reference)[1]
    if (!startsWith(source, "NETCDF:")) {
      source <- paste0('NETCDF:"', source, '":', varnames(reference)[1])
    }
    info <- jsonlite::fromJSON(gdal_utils(
      "info", source, options = c("-json", "-mdd", "GEOLOCATION"),
      quiet = TRUE
    ))
    geolocation <- info$metadata$GEOLOCATION
    if (is.null(geolocation)) stop("Missing GDAL oxygen geolocation metadata")
    template <- rast(project(reference, "EPSG:4326", method = "near"))
    message("Rectifying daily oxygen pixels using NetCDF geolocation arrays")
    r <- rectify_oxygen_pixels(r, geolocation, template)
  }
  summarize_pixel_days(r, input$dates, grids, current_year, conversion_factor)
}

gridunits <- read_gridunits(file.path(data_path, "gridunits.shp"))
annual_list <- list()
for (current_year in seq(year_start, year_end)) {
  year_dir <- file.path(data_path, "o2_bottom", as.character(current_year))
  year_files <- list.files(year_dir, pattern = "\\.nc$", full.names = TRUE)
  if (!length(year_files)) stop("No bottom oxygen files found in ", year_dir)
  annual_list[[as.character(current_year)]] <- process_pixel_days_year(
    year_files, current_year, months, gridunits, oxygen_conversion_factor
  )
}
annual <- rbindlist(annual_list)
annual_file <- file.path(data_path, "o2_bottom_annual.csv")
indicator_file <- file.path(
  data_path, paste0("Indicator_DOXY_MODEL_02_copernicus_",
                    year_start, "-", year_end, ".csv")
)
fwrite(annual, annual_file)
fwrite(annual[N > 0, .(UnitID = UnitId, Period = Year, ES, SD, N, NM, GridArea)],
       indicator_file)
message("Saved annual pixel-day oxygen outputs in ", normalizePath(data_path))
