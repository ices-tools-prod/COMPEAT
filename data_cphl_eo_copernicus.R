## Download and Preprocess satellite data

# To note
# - The first time you run this code, copernicusmarine.exe will be downloaded.
#   You need to manually run "copernicusmarine.exe login" in the command line
#   to login with your Copernicus Marine account to be able to download the data.
#
# - The Copernicus Marine datasets provide satellite-derived ocean color data for different regions and variables.
# - https://data.marine.copernicus.eu/product/OCEANCOLOUR_ATL_BGC_L3_MY_009_113/services
#   cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D
# - https://data.marine.copernicus.eu/product/OCEANCOLOUR_BAL_BGC_L3_MY_009_133/services
#   cmems_obs-oc_bal_bgc-plankton_my_l3-multi-1km_P1D

#
# Aggregation order (pixel-first):
#   1. Temporal: per pixel, mean CHL over the period, number of valid days and
#      which months have at least one valid day.
#   2. Spatial: per grid unit (gridunits.shp), area-weighted mean and SD of the
#      pixel means, N = valid pixel-days and month coverage flags.
#   3. Spatial: per assessment unit, GridArea-weighted (or unweighted) pooling of
#      the covered grid units, NM = number of months covered and GridArea = area
#      of the grid units with data.

library(sf)
library(data.table)
library(terra)
library(exactextractr)
library(lubridate)

executable_path <- file.path("data", "copernicusmarine.exe")
data_path <- file.path("data")
dataset <- "cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D"
dataset_prefix  <- "cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_"
indicator_id <- 302L
year_start <- 2015
year_end <- 2026
selected_months <- 3:9
output_file <- file.path(
  data_path,
  paste0("Indicator_CPHL_EO_02_copernicus_", year_start, "-", year_end, ".csv")
)

if (!is.numeric(selected_months) || !length(selected_months) ||
    anyNA(selected_months) || any(!is.finite(selected_months)) ||
    any(selected_months != floor(selected_months)) ||
    any(!selected_months %in% 1:12)) {
  stop("selected_months must contain calendar months from 1 to 12")
}
selected_months <- sort(unique(selected_months))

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
  if (is.na(st_crs(grids)) || any(st_is_empty(grids))) {
    stop("Invalid grid-unit geometries or CRS")
  }
  grids$GridArea <- as.numeric(grids$GridArea)
  grids[, fields]
}

read_chl_year <- function(data_file, current_year, selected_months) {
  r <- rast(data_file)
  dates <- as.Date(time(r), tz = "UTC")
  if (length(dates) != nlyr(r) || anyNA(dates) || any(year(dates) != current_year)) {
    stop("Invalid raster dates for year ", current_year)
  }
  if (anyDuplicated(dates) || is.unsorted(dates)) {
    stop("Duplicate or unordered raster dates for year ", current_year)
  }
  selected <- which(month(dates) %in% selected_months)
  if (!length(selected)) stop("No selected chlorophyll dates for year ", current_year)
  missing_months <- setdiff(selected_months, unique(month(dates[selected])))
  if (length(missing_months)) {
    warning("No raster dates for selected months in year ", current_year, ": ",
            paste(missing_months, collapse = ", "),
            ". Check the NetCDF coverage.")
  }
  list(raster = r[[selected]], dates = dates[selected])
}

# Step 1a: per-pixel monthly sums and valid-day counts (single pass over the daily stack)
summarize_pixel_months <- function(r, dates) {
  index <- month(dates)
  pixel_sum <- tapp(r, index, fun = "sum", na.rm = TRUE)
  pixel_count <- tapp(!is.na(r), index, fun = "sum")
  names(pixel_sum) <- names(pixel_count) <- paste0("m", unique(index))
  list(sum = pixel_sum, count = pixel_count)
}

# Step 1b + 2: per-pixel temporal mean over the period, then spatial aggregation per grid unit
summarize_pixel_period <- function(monthly_pixels, period_months, grids) {
  month_columns <- paste0("CoveredMonth", period_months)
  layers <- paste0("m", period_months)
  pixel_sum <- sum(monthly_pixels$sum[[layers]], na.rm = TRUE)
  pixel_count <- sum(monthly_pixels$count[[layers]], na.rm = TRUE)
  pixels <- c(pixel_sum / pixel_count, pixel_count, monthly_pixels$count[[layers]] > 0)
  names(pixels) <- c("ES", "Count", month_columns)

  statistics <- as.data.table(exact_extract(
    pixels, grids,
    function(values, coverage_fraction, weights) {
      valid <- is.finite(values$ES) & values$Count > 0 & coverage_fraction > 0
      covered <- vapply(month_columns, function(column) {
        any(values[[column]][valid] > 0)
      }, logical(1))
      if (!any(valid)) {
        stats <- c(ES = NA_real_, SD = NA_real_, N = 0)
      } else {
        area <- coverage_fraction[valid] * weights[valid]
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

# Step 3: spatial aggregation of grid units per assessment unit
summarize_units <- function(data, groups, weighted = TRUE) {
  month_columns <- grep("^CoveredMonth", names(data), value = TRUE)
  data[, {
    if (anyNA(N) || any(N < 0)) stop("Invalid coverage count")
    valid <- N > 0 & is.finite(ES)
    if (!any(valid)) {
      list(ES = NA_real_, SD = NA_real_, N = 0, NM = 0L, GridArea = 0)
    } else {
      weights <- if (weighted) GridArea[valid] else rep(1, sum(valid))
      means <- ES[valid]
      sds <- fifelse(is.finite(SD[valid]), SD[valid], 0)
      es <- weighted.mean(means, weights)
      list(
        ES = es,
        SD = sqrt(weighted.mean(sds^2 + (means - es)^2, weights)),
        N = sum(N[valid]),
        NM = if (length(month_columns)) {
          sum(vapply(.SD[valid, month_columns, with = FALSE],
                     function(x) any(x > 0), logical(1)))
        } else 1L,
        GridArea = sum(GridArea[valid])
      )
    }
  }, by = groups, .SDcols = month_columns]
}

# Daily unit values: per-day area-weighted grid statistics pooled to units
summarize_daily <- function(r, dates, grids, current_year) {
  names(r) <- paste0("d", seq_along(dates))
  extracted <- as.data.table(exact_extract(
    r, grids, c("weighted_mean", "weighted_stdev", "count"),
    weights = "area", progress = FALSE
  ))
  if (nlyr(r) == 1L) {
    setnames(extracted, paste0(names(extracted), ".d1"))
  }
  extracted[, row := .I]
  long <- melt(extracted, id.vars = "row", variable.factor = FALSE)
  long[, c("stat", "layer") := tstrsplit(variable, ".d", fixed = TRUE)]
  daily_grids <- dcast(long, row + layer ~ stat, value.var = "value")
  attributes <- as.data.table(st_drop_geometry(grids))[, row := .I]
  daily_grids <- attributes[daily_grids, on = "row"]
  daily_grids[, `:=`(
    IndicatorId = indicator_id, Year = as.integer(current_year),
    Month = month(dates[as.integer(layer)]), Day = day(dates[as.integer(layer)]),
    ES = weighted_mean, SD = weighted_stdev, N = count
  )]
  daily <- summarize_units(daily_grids, c("IndicatorId", "UnitId", "Year", "Month", "Day"))
  setorder(daily[!is.na(ES), .(IndicatorId, UnitId, Year, Month, Day, ES, SD, N)],
           UnitId, Month, Day)[]
}

process_chl_year <- function(data_file, current_year, grids, selected_months) {
  input <- read_chl_year(data_file, current_year, selected_months)
  r <- input$raster
  dates <- input$dates
  grids <- st_transform(grids, crs(r))
  r <- crop(r, ext(vect(grids)), snap = "out")
  groups <- c("IndicatorId", "UnitId", "Year")
  period_months <- sort(unique(month(dates)))

  message("Summarizing CHL pixels by month for ", current_year)
  monthly_pixels <- summarize_pixel_months(r, dates)
  summarize_period <- function(months) {
    result <- summarize_pixel_period(monthly_pixels, months, grids)
    result[, `:=`(IndicatorId = indicator_id, Year = as.integer(current_year))]
    result
  }

  annual_grids <- summarize_period(period_months)
  monthly_grids <- rbindlist(lapply(period_months, function(m) {
    result <- summarize_period(m)
    result[, Month := as.integer(m)]
    result
  }), fill = TRUE)
  month_columns <- grep("^CoveredMonth", names(monthly_grids), value = TRUE)
  for (column in month_columns) {
    set(monthly_grids, which(is.na(monthly_grids[[column]])), column, FALSE)
  }

  list(
    daily = summarize_daily(r, dates, grids, current_year),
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
bbox <- st_bbox(st_transform(gridunits, 4326))
data_path_processed <- file.path(data_path, paste0(dataset_prefix, "processed.csv"))
processed_list <- list()
annual_grids_list <- list()
monthly_grids_list <- list()
monthly_weighted_list <- list()
monthly_unweighted_list <- list()
annual_weighted_list <- list()
annual_unweighted_list <- list()

for (current_year in seq(year_start, year_end)) {
  data_file <- file.path(data_path, paste0(dataset_prefix, current_year, ".nc"))
  annual_data_path <- file.path(data_path, paste0(dataset_prefix, current_year, "_processed.csv"))

  if (!file.exists(data_file)) {
    if (!file.exists(executable_path)) {
      download.file("https://github.com/mercator-ocean/copernicus-marine-toolbox/releases/download/v2.5.2/copernicusmarine.exe", executable_path, mode = "wb")
    }

    download_path <- tempfile(pattern = dataset_prefix, tmpdir = data_path, fileext = ".nc")
    start_date <- as.Date(sprintf("%04d-%02d-01", current_year, min(selected_months)))
    last_month <- as.Date(sprintf("%04d-%02d-01", current_year, max(selected_months)))
    end_date <- ceiling_date(last_month, "month") - 1
    args <- c("subset",
              "--dataset-id", dataset,
              "--variable", "CHL",
              "--start-datetime", as.character(start_date),
              "--end-datetime", as.character(end_date),
              "--minimum-longitude", bbox["xmin"],
              "--maximum-longitude", bbox["xmax"],
              "--minimum-latitude", bbox["ymin"],
              "--maximum-latitude", bbox["ymax"],
              "--netcdf-compression-level", "4",
              "--disable-progress-bar",
              "--log-level", "ERROR",
              "--output-directory", shQuote(data_path),
              "--output-filename", shQuote(basename(download_path)))
    status <- system2(executable_path, args)
    if (status != 0 || !file.exists(download_path)) {
      unlink(download_path)
      stop("Download failed for year ", current_year, " (exit status ", status, ")")
    }
    if (!file.rename(download_path, data_file)) {
      stop("Cannot save downloaded file for year ", current_year, ": ", download_path)
    }
  } else {
    message("Download cache already exists for ", current_year, ". Skipping download.")
  }

  cache_path <- file.path(data_path, paste0(dataset_prefix, current_year, "_pixel_first.rds"))
  cache_key <- list(version = 2L, year = current_year, months = selected_months,
                    grids = grid_signature,
                    file = file.info(data_file)[, c("size", "mtime")])
  cached <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  if (!is.null(cached) && identical(cached$key, cache_key)) {
    message("Using pixel-first CHL cache for ", current_year)
    result <- cached$result
  } else {
    result <- process_chl_year(data_file, current_year, gridunits, selected_months)
    saveRDS(list(key = cache_key, result = result), cache_path)
  }

  fwrite(result$daily, annual_data_path)
  year_key <- as.character(current_year)
  processed_list[[year_key]] <- result$daily
  annual_grids_list[[year_key]] <- result$annual_grids
  monthly_grids_list[[year_key]] <- result$monthly_grids
  monthly_weighted_list[[year_key]] <- result$monthly_weighted
  monthly_unweighted_list[[year_key]] <- result$monthly_unweighted
  annual_weighted_list[[year_key]] <- result$annual_weighted
  annual_unweighted_list[[year_key]] <- result$annual_unweighted
}

processed <- rbindlist(processed_list)
annual_grids <- rbindlist(annual_grids_list, fill = TRUE)
monthly_grids <- rbindlist(monthly_grids_list, fill = TRUE)
monthly_weighted <- rbindlist(monthly_weighted_list)
monthly_unweighted <- rbindlist(monthly_unweighted_list)
annual_weighted <- rbindlist(annual_weighted_list)
annual_unweighted <- rbindlist(annual_unweighted_list)

fwrite(processed, data_path_processed)
fwrite(annual_grids, file.path(data_path, paste0(dataset_prefix, "processed_annual_grids.csv")))
fwrite(monthly_grids, file.path(data_path, paste0(dataset_prefix, "processed_monthly_grids.csv")))
fwrite(monthly_weighted, file.path(data_path, paste0(dataset_prefix, "processed_monthly_weighted.csv")))
fwrite(monthly_unweighted, file.path(data_path, paste0(dataset_prefix, "processed_monthly_unweighted.csv")))
fwrite(annual_weighted, file.path(data_path, paste0(dataset_prefix, "processed_annual_weighted.csv")))
fwrite(annual_unweighted, file.path(data_path, paste0(dataset_prefix, "processed_annual_unweighted.csv")))
annual_indicator <- annual_weighted[N > 0, .(
  UnitID = UnitId, Period = Year, ES, SD, N, NM, GridArea
)]
fwrite(annual_indicator, output_file)
