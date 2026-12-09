## Download and Preprocess bottom oxygen model data

library(data.table)
library(exactextractr)
library(lubridate)
library(sf)
library(terra)

year_start <- 2015
year_end <- 2026
months <- 7:10
oxygen_conversion_factor <- 0.032 # Conversion factor from mmol/m^3 to mg/l

summarize_weighted <- function(data, groups) {
  data[, {
    if (anyNA(N)) stop("Missing coverage count")

    valid <- N > 0
    if (!any(valid)) {
      list(ES = NA_real_, SD = NA_real_, N = 0)
    } else {
      n <- N[valid]
      means <- ES[valid]
      sds <- SD[valid]

      pooled_mean <- weighted.mean(means, n)
      pooled_sd <- sqrt(sum(n * (sds^2 + (means - pooled_mean)^2)) / sum(n))

      list(ES = pooled_mean, SD = pooled_sd, N = sum(n))
    }
  }, by = groups]
}

summarize_unweighted <- function(data, groups) {
  data[!is.na(ES), .(ES = mean(ES), SD = sd(ES), N = .N), by = groups]
}

units <- st_read(file.path("data", "units.shp"), quiet = TRUE)
data_path_processed <- file.path("data", "o2_bottom_processed.csv")
processed_list <- list()
monthly_weighted_list <- list()
monthly_unweighted_list <- list()
annual_weighted_list <- list()
annual_unweighted_list <- list()

for (current_year in seq(year_start, year_end)) {
  annual_data_path <- file.path("data", paste0("o2_bottom_", current_year, "_processed.csv"))

  if (file.exists(annual_data_path)) {
    message("Processed data file already exists for ", current_year, ". Skipping analysis.")
    result <- fread(annual_data_path)[Month %in% months]
    fwrite(result, annual_data_path)
  } else {
    # Find all oxygen files for this year in o2_bottom/{year}/*.nc
    year_dir <- file.path("data", "o2_bottom", as.character(current_year))
    year_files <- list.files(year_dir, pattern = "\\.nc$", full.names = TRUE)

    if (!length(year_files)) stop("No bottom oxygen files found in ", year_dir)

    daily <- rbindlist(lapply(year_files, function(file) {
      r <- rast(file)
      dates <- as.Date(time(r), tz = "UTC")
      if (length(dates) != nlyr(r) || anyNA(dates)) {
        stop("Invalid time metadata: ", file)
      }

      selected_layers <- which(month(dates) %in% months)

      rbindlist(lapply(selected_layers, function(i) {
        rectified <- project(r[[i]], "EPSG:4326", method = "near")
        x <- as.data.table(exact_extract(
          rectified, units, c("mean", "stdev", "count"),
          append_cols = "Id", progress = FALSE
        ))
        x[, date := dates[i]]
        x
      }))
    }))

    if (anyDuplicated(daily[, .(Id, date)])) {
      stop("Duplicate assessment unit and date for year ", current_year)
    }

    # Reformat daily data to match chlorophyll indicator structure
    result <- daily[, .(
      IndicatorId = 301,
      UnitId = Id,
      Year = as.integer(format(date, "%Y")),
      Month = month(date),
      Day = day(date),
      ES = mean,
      SD = stdev,
      N = count
    )]
    result[, `:=`(
      ES = ES * oxygen_conversion_factor,
      SD = SD * oxygen_conversion_factor
    )]
    result <- result[!is.na(ES)]
    fwrite(result, annual_data_path)
    rm(daily)
  }

  result <- result[Month %in% months]
  processed_list[[as.character(current_year)]] <- result
  monthly_weighted_list[[as.character(current_year)]] <- summarize_weighted(result, c("IndicatorId", "UnitId", "Year", "Month"))
  monthly_unweighted_list[[as.character(current_year)]] <- summarize_unweighted(result, c("IndicatorId", "UnitId", "Year", "Month"))
  annual_weighted_list[[as.character(current_year)]] <- summarize_weighted(result, c("IndicatorId", "UnitId", "Year"))
  annual_unweighted_list[[as.character(current_year)]] <- summarize_unweighted(result, c("IndicatorId", "UnitId", "Year"))
}

processed <- rbindlist(processed_list)
monthly_weighted <- rbindlist(monthly_weighted_list)
monthly_unweighted <- rbindlist(monthly_unweighted_list)
annual_weighted <- rbindlist(annual_weighted_list)
annual_unweighted <- rbindlist(annual_unweighted_list)

fwrite(processed, data_path_processed)
fwrite(monthly_weighted, file.path("data", "o2_bottom_monthly_weighted.csv"))
fwrite(monthly_unweighted, file.path("data", "o2_bottom_monthly_unweighted.csv"))
fwrite(annual_weighted, file.path("data", "o2_bottom_annual_weighted.csv"))
fwrite(annual_unweighted, file.path("data", "o2_bottom_annual_unweighted.csv"))
