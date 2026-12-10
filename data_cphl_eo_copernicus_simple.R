library(sf)
library(data.table)
library(terra)
library(lubridate)

data_path <- file.path("data")
dataset_prefix <- "cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_"
year_start <- 2015
year_end <- 2015
selected_months <- 3:9
output_file <- file.path(
  data_path,
  paste0("Indicator_CPHL_EO_02_copernicus_simple_", year_start, "-", year_end, ".csv")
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
  grids$ZoneId <- seq_len(nrow(grids))
  grids
}

read_chl_year <- function(data_file, current_year, months) {
  r <- rast(data_file)
  dates <- as.Date(time(r), tz = "UTC")
  if (length(dates) != nlyr(r) || anyNA(dates) ||
      any(year(dates) != current_year)) {
    stop("Invalid raster dates for year ", current_year)
  }
  if (anyDuplicated(dates) || is.unsorted(dates)) {
    stop("Duplicate or unordered raster dates for year ", current_year)
  }

  selected <- which(month(dates) %in% months)
  if (!length(selected)) stop("No selected chlorophyll dates for year ", current_year)
  list(raster = r[[selected]], dates = dates[selected])
}

process_chl_year <- function(data_file, current_year, grids, months) {
  input <- read_chl_year(data_file, current_year, months)
  r <- input$raster
  dates <- input$dates

  grids <- st_transform(grids, crs(r))
  grid_vector <- vect(grids)
  r <- crop(r, ext(grid_vector), snap = "out")

  period_months <- sort(unique(month(dates)))
  month_index <- month(dates)
  valid <- is.finite(r)
  # Zero-fill invalid cells for terra's optimized sum reducer; count validity separately.
  clean <- ifel(valid, r, 0)
  monthly_layers <- c(clean, valid, clean^2)
  stat_index <- c(month_index, month_index + 12L, month_index + 24L)
  monthly_stats <- tapp(monthly_layers, index = stat_index, fun = "sum")
  sum_columns <- paste0("Month", period_months, "_Sum")
  count_columns <- paste0("Month", period_months, "_N")
  sumsq_columns <- paste0("Month", period_months, "_SumSq")
  stat_columns <- c(sum_columns, count_columns, sumsq_columns)
  if (nlyr(monthly_stats) != length(stat_columns)) {
    stop("Unexpected temporal summary layers for year ", current_year)
  }
  names(monthly_stats) <- stat_columns

  zones <- rasterize(grid_vector, r[[1]], field = "ZoneId", touches = FALSE)
  zonal_stats <- as.data.table(zonal(monthly_stats, zones, fun = "sum", na.rm = TRUE))
  if (!nrow(zonal_stats)) {
    return(data.table(
      UnitID = integer(), Period = integer(), ES = numeric(), SD = numeric(),
      N = numeric(), NM = integer(), GridArea = numeric()
    ))
  }
  if (ncol(zonal_stats) != length(stat_columns) + 1L) {
    stop("Unexpected grid-unit summary columns for year ", current_year)
  }
  setnames(zonal_stats, c("ZoneId", stat_columns))

  grid_attributes <- as.data.table(st_drop_geometry(grids))[
    , .(ZoneId, UnitID = UnitId, GridArea = as.numeric(GridArea))
  ]
  zonal_stats <- grid_attributes[zonal_stats, on = "ZoneId", nomatch = 0L]
  zonal_stats[, PixelSum := rowSums(.SD), .SDcols = sum_columns]
  zonal_stats[, PixelCount := rowSums(.SD), .SDcols = count_columns]
  zonal_stats[, PixelSumSq := rowSums(.SD), .SDcols = sumsq_columns]
  zonal_stats <- zonal_stats[PixelCount > 0]

  annual <- zonal_stats[, {
    month_counts <- colSums(as.matrix(.SD))
    total_sum <- sum(PixelSum)
    total_count <- sum(PixelCount)
    variance_numerator <- sum(PixelSumSq) - total_sum^2 / total_count
    list(
      ES = total_sum / total_count,
      SD = if (total_count > 1) {
        sqrt(max(0, variance_numerator / (total_count - 1)))
      } else {
        NA_real_
      },
      N = total_count,
      NM = as.integer(sum(month_counts > 0)),
      GridArea = sum(GridArea)
    )
  }, by = UnitID, .SDcols = count_columns]

  annual[, Period := as.integer(current_year)]
  setcolorder(annual, c("UnitID", "Period", "ES", "SD", "N", "NM", "GridArea"))
  annual[]
}

gridunits <- read_gridunits(file.path(data_path, "gridunits.shp"))
annual_list <- vector("list", length(seq(year_start, year_end)))
years <- seq(year_start, year_end)

for (i in seq_along(years)) {
  current_year <- years[i]
  data_file <- file.path(data_path, paste0(dataset_prefix, current_year, ".nc"))
  if (!file.exists(data_file)) stop("Missing Copernicus file: ", data_file)

  message("Summarizing chlorophyll pixel observations for ", current_year)
  annual_list[[i]] <- process_chl_year(data_file, current_year, gridunits,
                                       selected_months)
}

annual <- rbindlist(annual_list, use.names = TRUE)
fwrite(annual, output_file)
message("Saved annual Copernicus chlorophyll summaries to ", output_file)
