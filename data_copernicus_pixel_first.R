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

# Per-pixel monthly sums and valid-day counts, before spatial aggregation.
summarize_pixel_months <- function(r, dates) {
  index <- month(dates)
  pixel_sum <- tapp(r, index, fun = "sum", na.rm = TRUE)
  pixel_count <- tapp(!is.na(r), index, fun = "sum")
  names(pixel_sum) <- names(pixel_count) <- paste0("m", unique(index))
  list(sum = pixel_sum, count = pixel_count)
}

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

process_pixel_year <- function(r, dates, current_year, grids) {
  grids <- st_transform(grids, crs(r))
  r <- crop(r, ext(vect(grids)), snap = "out")
  groups <- c("IndicatorId", "UnitId", "Year")
  period_months <- sort(unique(month(dates)))

  message("Summarizing pixels by month for ", current_year)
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
