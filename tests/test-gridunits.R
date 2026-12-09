local({
  library(sf)
  library(data.table)

  environment <- new.env(parent = globalenv())
  polygon <- st_polygon(list(matrix(
    c(0, 0, 1000, 0, 1000, 1000, 0, 1000, 0, 0),
    ncol = 2, byrow = TRUE
  )))
  geometry <- st_sfc(polygon, polygon + c(2000, 0),
                     polygon + c(4000, 0), crs = 3035)
  grids <- st_sf(UnitID = 1:3, GridID = 11:13, geometry = geometry)
  grids$GridArea <- st_area(grids)
  environment$gridunits10 <- grids
  environment$gridunits30 <- grids
  environment$gridunits60 <- grids

  expressions <- as.list(parse("data_gridunits.R")[[4]][[3]])[-1]
  merge_and_bind <- Filter(function(expression) {
    is.call(expression) && identical(expression[[1]], as.name("<-")) &&
      is.symbol(expression[[2]]) &&
      as.character(expression[[2]]) %in% c("grids_by_scale", "gridunits") &&
      is.call(expression[[3]]) &&
      as.character(expression[[3]][[1]]) %in% c("list", "do.call")
  }, expressions)
  stopifnot(length(merge_and_bind) == 2L)

  for (sizes in list(c(10000, 30000, 60000), rep(10000, 3))) {
    environment$unitgridsize <- data.table(UnitID = 1:3, GridSize = sizes)
    for (expression in merge_and_bind) eval(expression, environment)

    result <- environment$gridunits
    stopifnot(
      all(vapply(environment$grids_by_scale, inherits, logical(1), "sf")),
      inherits(result, "sf"),
      st_crs(result) == st_crs(grids),
      nrow(result) == 3L,
      identical(result$UnitID, 1:3),
      all(result$GridSize == sizes),
      identical(result$GridID, 11:13),
      isTRUE(all.equal(result$GridArea, grids$GridArea)),
      isTRUE(all.equal(st_geometry(result), st_geometry(grids)))
    )
  }
  cat("Spatial grid-unit merge tests passed\n")
})
