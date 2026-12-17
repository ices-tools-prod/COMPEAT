## Download and Preprocess bottom oxygen model data

library(data.table)
library(exactextractr)
library(lubridate)
library(sf)
library(terra)

indicator_id <- 402L
year_start <- 2015
year_end <- 2025
months <- 7:10
oxygen_conversion_factor <- 0.032 # Conversion factor from mmol/m^3 to mg/l
data_path <- "data"
output_file <- file.path(
  data_path,
  paste0("Indicator_DOXY_MODEL_02_copernicus_", year_start, "-", year_end, ".csv")
)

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
  # Temporal operations discard GDAL's curvilinear geolocation metadata.
  writeLines(c(xml[1], '  <Metadata domain="GEOLOCATION">', metadata,
               "  </Metadata>", xml[-1]), vrt_path)
  georeferenced <- rast(vrt_path)
  if (!has.geoloc(georeferenced)) stop("Cannot georeference oxygen pixel summaries")
  result <- project(georeferenced, template, method = "near")
  names(result) <- names(pixels)
  result
}

summarize_pixel_period <- function(r, dates, grids, conversion_factor,
                                   geolocation = NULL, template = NULL) {
  period_months <- sort(unique(month(dates)))
  month_columns <- paste0("CoveredMonth", period_months)
  pixel_summary <- if (nlyr(r) > 1L) {
    quantile(r, probs = 0.05, na.rm = TRUE)
  } else {
    mean(r, na.rm = TRUE)
  }
  pixel_summary <- pixel_summary * conversion_factor
  pixel_count <- sum(!is.na(r))
  pixels <- c(pixel_summary, pixel_count)
  for (m in period_months) {
    pixels <- c(pixels, sum(!is.na(r[[which(month(dates) == m)]])) > 0)
  }
  names(pixels) <- c("ES", "Count", month_columns)
  if (!is.null(geolocation)) {
    pixels <- rectify_pixel_summaries(pixels, geolocation, template)
  }

  statistics <- as.data.table(exact_extract(
    pixels, grids,
    function(values, coverage_fraction, weights) {
      if (any(is.infinite(values$ES) & coverage_fraction > 0)) {
        stop("Non-finite oxygen pixel summary")
      }
      valid <- is.finite(values$ES) & values$Count > 0 & coverage_fraction > 0
      covered <- vapply(month_columns, function(column) {
        any(values[[column]][valid] > 0)
      }, logical(1))
      if (!any(valid)) {
        stats <- c(ES = NA_real_, SD = NA_real_, N = 0)
      } else {
        area <- coverage_fraction[valid] * weights[valid]
        if (any(!is.finite(area)) || any(area <= 0)) stop("Invalid pixel areas")
        es <- weighted.mean(values$ES[valid], area)
        stats <- c(
          ES = es,
          SD = sqrt(weighted.mean((values$ES[valid] - es)^2, area)),
          # Fractional pixels partition counts across grid-unit boundaries.
          N = sum(coverage_fraction[valid] * values$Count[valid])
        )
      }
      as.data.frame(as.list(c(stats, setNames(covered, month_columns))))
    },
    weights = "area", progress = FALSE
  ))
  cbind(as.data.table(st_drop_geometry(grids)), statistics)
}

summarize_units <- function(data, groups, weighted = TRUE) {
  month_columns <- grep("^CoveredMonth", names(data), value = TRUE)
  data[, {
    if (anyNA(N) || any(N < 0)) stop("Invalid coverage count")
    if (any(N > 0 & (!is.finite(ES) | !is.finite(SD)))) {
      stop("Invalid covered grid-unit statistics")
    }
    valid <- N > 0 & is.finite(ES)
    if (!any(valid)) {
      list(ES = NA_real_, SD = NA_real_, N = 0, NM = 0L, GridArea = 0)
    } else {
      weights <- if (weighted) GridArea[valid] else rep(1, sum(valid))
      means <- ES[valid]
      es <- weighted.mean(means, weights)
      list(
        ES = es,
        SD = sqrt(weighted.mean(SD[valid]^2 + (means - es)^2, weights)),
        N = sum(N[valid]),
        NM = sum(vapply(.SD[valid, month_columns, with = FALSE], function(x) any(x > 0),
                        logical(1))),
        GridArea = sum(GridArea[valid])
      )
    }
  }, by = groups]
}

process_oxygen_year <- function(files, current_year, selected_months, grids,
                                conversion_factor) {
  input <- read_oxygen_year(files, current_year, selected_months)
  r <- input$raster
  dates <- input$dates
  if (!nzchar(crs(r))) stop("Missing oxygen raster CRS")
  geolocation <- NULL
  template <- NULL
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
    message("Rectifying native pixel summaries using NetCDF geolocation arrays")
  }
  grids <- st_transform(grids, if (is.null(template)) crs(r) else crs(template))
  groups <- c("IndicatorId", "UnitId", "Year")
  summarize_period <- function(indices) {
    result <- summarize_pixel_period(r[[indices]], dates[indices], grids, conversion_factor,
                                     geolocation, template)
    result[, `:=`(IndicatorId = indicator_id, Year = as.integer(current_year))]
    result
  }

  annual_grids <- summarize_period(seq_along(dates))
  if (!any(annual_grids$N > 0)) {
    stop("No valid oxygen pixels intersect the grid units for year ", current_year,
         ". Check raster georeferencing and data coverage.")
  }
  message("Annual oxygen grid coverage for ", current_year, ": ",
          sum(annual_grids$N > 0), " of ", nrow(annual_grids), " grid units")
  monthly_grids <- rbindlist(lapply(sort(unique(month(dates))), function(m) {
    message("Summarizing oxygen month ", m, " for ", current_year)
    result <- summarize_period(which(month(dates) == m))
    result[, Month := m]
    result
  }), fill = TRUE)
  month_columns <- grep("^CoveredMonth", names(monthly_grids), value = TRUE)
  for (column in month_columns) {
    set(monthly_grids, which(is.na(monthly_grids[[column]])), column, 0)
  }
  daily <- rbindlist(lapply(seq_along(dates), function(i) {
    if (i == 1L || i %% 30L == 0L || i == length(dates)) {
      message("Summarizing oxygen day ", i, " of ", length(dates), " for ", current_year)
    }
    result <- summarize_units(summarize_period(i), groups)
    result[, `:=`(Month = month(dates[i]), Day = day(dates[i]))]
    result[!is.na(ES), .(IndicatorId, UnitId, Year, Month, Day, ES, SD, N)]
  }))
  list(
    daily = daily,
    annual_grids = annual_grids,
    monthly_grids = monthly_grids,
    monthly_weighted = summarize_units(monthly_grids, c(groups, "Month")),
    monthly_unweighted = summarize_units(monthly_grids, c(groups, "Month"), weighted = FALSE),
    annual_weighted = summarize_units(annual_grids, groups),
    annual_unweighted = summarize_units(annual_grids, groups, weighted = FALSE)
  )
}

gridunits_path <- file.path(data_path, "gridunits.shp")
gridunits <- read_gridunits(gridunits_path)
grid_signature <- tools::md5sum(file.path(data_path, paste0(
  "gridunits.", c("shp", "shx", "dbf", "prj")
)))
if (anyNA(grid_signature)) stop("Missing grid-unit shapefile components")
processed_list <- list()
monthly_weighted_list <- list()
monthly_unweighted_list <- list()
annual_weighted_list <- list()
annual_unweighted_list <- list()

for (current_year in seq(year_start, year_end)) {
  year_dir <- file.path(data_path, "o2_bottom", as.character(current_year))
  year_files <- list.files(year_dir, pattern = "\\.nc$", full.names = TRUE)
  if (!length(year_files)) stop("No bottom oxygen files found in ", year_dir)
  cache_path <- file.path(data_path, paste0("o2_bottom_", current_year, "_pixel_first_v4.rds"))
  cache_key <- list(
    version = 4L, indicator_id = indicator_id, year = current_year, months = sort(unique(months)),
    conversion_factor = oxygen_conversion_factor, grids = grid_signature,
    files = file.info(year_files)[, c("size", "mtime"), drop = FALSE]
  )
  cached <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  if (!is.null(cached) && identical(cached$key, cache_key)) {
    message("Using pixel-first oxygen cache for ", current_year)
    result <- cached$result
  } else {
    message("Computing pixel-first oxygen summaries for ", current_year)
    result <- process_oxygen_year(year_files, current_year, months, gridunits,
                                  oxygen_conversion_factor)
    saveRDS(list(key = cache_key, result = result), cache_path)
  }

  fwrite(result$daily, file.path(data_path, paste0("o2_bottom_", current_year, "_processed.csv")))
  processed_list[[as.character(current_year)]] <- result$daily
  monthly_weighted_list[[as.character(current_year)]] <- result$monthly_weighted
  monthly_unweighted_list[[as.character(current_year)]] <- result$monthly_unweighted
  annual_weighted_list[[as.character(current_year)]] <- result$annual_weighted
  annual_unweighted_list[[as.character(current_year)]] <- result$annual_unweighted
}

processed <- rbindlist(processed_list)
monthly_weighted <- rbindlist(monthly_weighted_list)
monthly_unweighted <- rbindlist(monthly_unweighted_list)
annual_weighted <- rbindlist(annual_weighted_list)
annual_unweighted <- rbindlist(annual_unweighted_list)

fwrite(processed, file.path(data_path, "o2_bottom_processed.csv"))
fwrite(monthly_weighted, file.path(data_path, "o2_bottom_monthly_weighted.csv"))
fwrite(monthly_unweighted, file.path(data_path, "o2_bottom_monthly_unweighted.csv"))
fwrite(annual_weighted, file.path(data_path, "o2_bottom_annual_weighted.csv"))
fwrite(annual_unweighted, file.path(data_path, "o2_bottom_annual_unweighted.csv"))
annual_indicator <- annual_weighted[N > 0, .(
  UnitID = UnitId, Period = Year, ES, SD, N, NM, GridArea
)]
fwrite(annual_indicator, output_file)
message("Saved oxygen outputs in ", normalizePath(data_path))
