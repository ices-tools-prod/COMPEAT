library(data.table)
library(exactextractr)
library(lubridate)
library(sf)
library(terra)

source("data_doxy_model_common.R", local = TRUE)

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
    r <- rectify_pixel_summaries(r, geolocation, template)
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
annual_file <- file.path(data_path, "o2_bottom_annual_pixel_days.csv")
indicator_file <- file.path(
  data_path, paste0("Indicator_DOXY_MODEL_02_copernicus_pixel_days_",
                    year_start, "-", year_end, ".csv")
)
fwrite(annual, annual_file)
fwrite(annual[N > 0, .(UnitID = UnitId, Period = Year, ES, SD, N, NM, GridArea)],
       indicator_file)
message("Saved pixel-day oxygen outputs in ", normalizePath(data_path))
