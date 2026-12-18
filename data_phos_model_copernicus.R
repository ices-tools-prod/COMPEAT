## Download and Preprocess model data

# Run copernicusmarine.exe login before the first download, as for CPHL EO.
# Each file/year represents December of the previous year through February.
# Depth means are calculated per pixel/day before the shared CPHL aggregation.

library(sf)
library(data.table)
library(terra)
library(exactextractr)
library(lubridate)

source("data_copernicus_pixel_first.R", local = TRUE)

executable_path <- file.path("data", "copernicusmarine.exe")
data_path <- file.path("data")
dataset <- "cmems_mod_nws_bgc-po4_my_7km-3D_P1D-m"
dataset_prefix <- paste0(dataset, "_")
indicator_id <- 202L
year_start <- 2015
year_end <- 2026
selected_months <- c(12L, 1L, 2L)
depth_range <- c(0, 10)
indicator_unit <- "umol/l"
output_file <- file.path(
  data_path,
  paste0("Indicator_PHOS_MODEL_02_copernicus_", year_start, "-", year_end, ".csv")
)

phosphate_conversion_factor <- function(unit) {
  normalized <- tolower(gsub("[[:space:]^*()]", "", unit))
  if (normalized %in% c("mmolm-3", "mmol/m3", "umoll-1", "umol/l")) {
    return(1) # 1 mmol/m^3 = 1 umol/l.
  }
  stop("Unsupported phosphate concentration unit: ", unit)
}

read_phosphate_year <- function(data_file, current_year, depth_range) {
  nc <- ncdf4::nc_open(data_file)
  on.exit(ncdf4::nc_close(nc))
  variable <- nc$var[["po4"]]
  if (is.null(variable)) stop("Missing po4 variable: ", data_file)
  depth_dimensions <- Filter(function(dimension) dimension$name == "depth", variable$dim)
  if (length(depth_dimensions) != 1L ||
      !tolower(depth_dimensions[[1]]$units) %in% c("m", "meter", "meters", "metre", "metres")) {
    stop("Missing phosphate depth metadata in metres: ", data_file)
  }
  conversion_factor <- phosphate_conversion_factor(variable$units)
  r <- rast(data_file, subds = "po4")
  dates <- as.Date(time(r), tz = "UTC")
  depths <- depth(r)
  if (length(dates) != nlyr(r) || anyNA(dates)) {
    stop("Invalid phosphate raster dates: ", data_file)
  }
  if (length(depths) != nlyr(r) || anyNA(depths) || any(!is.finite(depths))) {
    stop("Invalid phosphate raster depths: ", data_file)
  }
  if (anyDuplicated(data.table(Date = dates, Depth = depths))) {
    stop("Duplicate phosphate date/depth layers: ", data_file)
  }
  winter_year <- year(dates) + as.integer(month(dates) == 12L)
  selected <- which(winter_year == current_year & month(dates) %in% selected_months &
                      depths >= depth_range[1] & depths <= depth_range[2])
  if (!length(selected)) {
    stop("No phosphate dates/depths for winter year ", current_year)
  }
  dates <- dates[selected]
  unique_dates <- sort(unique(dates))
  missing_months <- setdiff(selected_months, unique(month(dates)))
  if (length(missing_months)) {
    warning("No raster dates for selected months in winter year ", current_year, ": ",
            paste(missing_months, collapse = ", "), ". Check the NetCDF coverage.")
  }
  # Group by date, not by layer position: NetCDF flattens depth and time dimensions.
  pixels <- tapp(r[[selected]], match(dates, unique_dates), fun = "mean", na.rm = TRUE)
  pixels <- pixels * conversion_factor
  time(pixels) <- unique_dates
  units(pixels) <- indicator_unit
  list(raster = pixels, dates = unique_dates)
}

process_phosphate_year <- function(data_file, current_year, grids, depth_range) {
  input <- read_phosphate_year(data_file, current_year, depth_range)
  result <- process_pixel_year(input$raster, input$dates, current_year, grids)
  if (!any(result$annual_grids$N > 0)) {
    stop("No valid phosphate pixels intersect the grid units for winter year ", current_year)
  }
  result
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
    start_date <- as.Date(sprintf("%04d-12-01", current_year - 1L))
    end_date <- as.Date(sprintf("%04d-03-01", current_year)) - 1
    args <- c("subset",
              "--dataset-id", dataset,
              "--variable", "po4",
              "--start-datetime", as.character(start_date),
              "--end-datetime", paste0(end_date, "T23:59:59"),
              "--minimum-longitude", bbox["xmin"],
              "--maximum-longitude", bbox["xmax"],
              "--minimum-latitude", bbox["ymin"],
              "--maximum-latitude", bbox["ymax"],
              "--minimum-depth", depth_range[1],
              "--maximum-depth", depth_range[2],
              "--coordinates-selection-method", "inside",
              "--netcdf-compression-level", "4",
              "--disable-progress-bar",
              "--log-level", "ERROR",
              "--output-directory", shQuote(data_path),
              "--output-filename", shQuote(basename(download_path)))
    status <- system2(executable_path, args)
    if (status != 0 || !file.exists(download_path)) {
      unlink(download_path)
      stop("Download failed for winter year ", current_year, " (exit status ", status, ")")
    }
    if (!file.rename(download_path, data_file)) {
      stop("Cannot save downloaded file for winter year ", current_year, ": ", download_path)
    }
  } else {
    message("Download cache already exists for winter year ", current_year, ". Skipping download.")
  }

  cache_path <- file.path(data_path, paste0(dataset_prefix, current_year, "_pixel_first.rds"))
  cache_key <- list(
    version = 1L, year = current_year, months = selected_months, depths = depth_range,
    indicator = indicator_id, unit = indicator_unit, grids = grid_signature,
    aggregation = tools::md5sum("data_copernicus_pixel_first.R"),
    file = file.info(data_file)[, c("size", "mtime")]
  )
  cached <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  if (!is.null(cached) && identical(cached$key, cache_key)) {
    message("Using pixel-first phosphate cache for winter year ", current_year)
    result <- cached$result
  } else {
    result <- process_phosphate_year(data_file, current_year, gridunits, depth_range)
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

