## Download and Preprocess satellite data

# To note
# - The first time you run this code, copernicusmarine.exe will be downloaded.
#   You need to manually run "copernicusmarine.exe login" in the command line
#   to login with your Copernicus Marine account to be able to download the data.
#
# - https://data.marine.copernicus.eu/product/OCEANCOLOUR_ATL_BGC_L3_MY_009_113/services
#   cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D
#
# - https://data.marine.copernicus.eu/product/OCEANCOLOUR_ATL_BGC_L4_MY_009_118/services
#   cmems_obs-oc_atl_bgc-plankton_my_l4-multi-1km_P1M
#   cmems_obs-oc_atl_bgc-plankton_my_l4-gapfree-multi-1km_P1D

library(sf)
library(data.table)
library(terra)
library(exactextractr)
library(dplyr)
library(tidyr)
library(lubridate)

executable_path <- file.path("data", "copernicusmarine.exe")
data_path <- file.path("data")
dataset <- "cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D"
dataset_prefix  <- "cphl_eo_copernicus_daily_"
year_start <- 2015
year_end <- 2020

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

units <- st_read(file.path(data_path, "units.shp"))
bbox <- st_bbox(units)
data_path_processed <- file.path(data_path, paste0(dataset_prefix, "processed.csv"))
monthly_weighted_list <- list()
monthly_unweighted_list <- list()
annual_weighted_list <- list()
annual_unweighted_list <- list()

for (current_year in seq(year_start, year_end)) {
  data_file <- file.path(data_path, paste0(dataset_prefix, current_year, ".nc"))
  annual_data_path <- file.path(data_path, paste0(dataset_prefix, current_year, "_processed.csv"))

  if (!file.exists(data_file)) {
    if (!file.exists(executable_path)) {
      download.file("https://github.com/mercator-ocean/copernicus-marine-toolbox/releases/download/v2.3.0/copernicusmarine.exe", executable_path, mode = "wb")
    }

    # Only promote a completed download to the annual cache filename.
    download_path <- tempfile(pattern = dataset_prefix, tmpdir = data_path, fileext = ".nc")
    args <- c("subset",
              "--dataset-id", dataset,
              "--variable", "CHL",
              "--start-datetime", paste0(current_year, "-03-01"),
              "--end-datetime", paste0(current_year, "-09-30"),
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
    message("NetCDF file already exists for ", current_year, ". Skipping download.")
  }

  if (file.exists(annual_data_path)) {
    message("Processed data file already exists for ", current_year, ". Skipping analysis.")
    result <- fread(annual_data_path)
  } else {
    r <- rast(data_file)
    
    # Extract mean values for each assessment unit
    exact_extracted <- exact_extract(r, units, c("mean", 'stdev', 'count'), append_cols = "Id", progress = TRUE)
    
    # Keep each extracted layer aligned with its full date metadata
    raster_dates <- time(r)
    layer_numbers <- seq_len(nlyr(r))
    if (length(raster_dates) != length(layer_numbers) ||
        anyNA(raster_dates) || any(year(raster_dates) != current_year)) {
      stop("Invalid raster dates for year ", current_year)
    }
    
    # Rename columns using the raster layer numbers
    new_colnames <- c("Id", paste(rep(c("mean", "stdev", "count"), each = length(layer_numbers)), rep(layer_numbers, 3), sep = "_"))
    
    names(exact_extracted) <- new_colnames
    
    # Pivot to "long" format
    exact_extracted_long <- exact_extracted %>%
      pivot_longer(cols = -Id, 
                   names_to = c(".value", "layer"), 
                   names_sep = "_")
    
    # Derive calendar fields from each layer's full date
    exact_extracted_long <- exact_extracted_long %>%
      mutate(date = raster_dates[as.integer(layer)],
             day = day(date),
             month = month(date),
             year = year(date))
    
    # Rename columns and reorder into data table
    result <- as.data.table(exact_extracted_long) %>%
      .[, .(IndicatorId = 302, UnitId = Id, Year = year, Month = month, Day = day, ES = mean, SD = stdev, N = count)]
    result <- result[!is.na(ES)]
    fwrite(result, annual_data_path)
    rm(r, exact_extracted, exact_extracted_long)
  }

  fwrite(result, data_path_processed, append = current_year != year_start)
  monthly_weighted_list[[as.character(current_year)]] <- summarize_weighted(result, c("IndicatorId", "UnitId", "Year", "Month"))
  monthly_unweighted_list[[as.character(current_year)]] <- summarize_unweighted(result, c("IndicatorId", "UnitId", "Year", "Month"))
  annual_weighted_list[[as.character(current_year)]] <- summarize_weighted(result, c("IndicatorId", "UnitId", "Year"))
  annual_unweighted_list[[as.character(current_year)]] <- summarize_unweighted(result, c("IndicatorId", "UnitId", "Year"))
}

monthly_weighted <- rbindlist(monthly_weighted_list)
monthly_unweighted <- rbindlist(monthly_unweighted_list)
annual_weighted <- rbindlist(annual_weighted_list)
annual_unweighted <- rbindlist(annual_unweighted_list)

fwrite(monthly_weighted, file.path(data_path, paste0(dataset_prefix, "processed_monthly_weighted.csv")))
fwrite(monthly_unweighted, file.path(data_path, paste0(dataset_prefix, "processed_monthly_unweighted.csv")))
fwrite(annual_weighted, file.path(data_path, paste0(dataset_prefix, "processed_annual_weighted.csv")))
fwrite(annual_unweighted, file.path(data_path, paste0(dataset_prefix, "processed_annual_unweighted.csv")))
