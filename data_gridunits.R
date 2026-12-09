## Download and Preprocess assessment units and create grid units at multiple scales

library(sf)
library(data.table)
library(dplyr)

# Skip this step, if units shape file exists
if (!file.exists("data/gridunits.shp")) {
  # Read assessment units from WKT
  units <- st_read("/vsizip/vsicurl/https://icesoceanography.blob.core.windows.net/compeat/AssessmentUnits.zip") %>%
    st_set_crs(4326)

  # Remove unnecessary dimensions and convert data.frame to data.table
  units <- as.data.table(st_zm(units))

  # Order, Rename and Remove columns 
  units <- units[order(ID), .(UnitId = seq_len(nrow(units)), UnitCode = ID, UnitName = LongName, geometry)] |>
    st_sf()
  
  # Output units shape and csv file
  st_write(units, "data/units.shp", delete_layer = TRUE)
  st_write(units, "data/units.csv", delete_layer = TRUE)

  make_gridunits <- function(units, gridsize) {
    # Transform to EPSG:3035 (European grid coordinate system)
    units <- st_transform(units, crs = 3035)

    # Get bounding box of units
    bbox <- st_bbox(units)

    # Align grid boundaries to grid multiples for consistent tiling
    xmin <- floor(bbox$xmin / gridsize) * gridsize
    ymin <- floor(bbox$ymin / gridsize) * gridsize
    xmax <- ceiling(bbox$xmax / gridsize) * gridsize
    ymax <- ceiling(bbox$ymax / gridsize) * gridsize

    # Calculate number of grid cells
    xn <- (xmax - xmin) / gridsize
    yn <- (ymax - ymin) / gridsize

    # Create regular grid
    grid <- st_make_grid(
      units,
      cellsize = gridsize,
      offset = c(xmin, ymin),
      n = c(xn, yn),
      crs = 3035
    ) %>%
      st_sf()

    # Assign unique grid IDs
    grid$GridId <- seq_len(nrow(grid))

    # Intersect grid with units to get partial grid cells within study area
    gridunits <- st_intersection(grid, units)

    # Calculate area of intersected cells
    gridunits$GridArea <- st_area(gridunits)

    return(gridunits)
  }

  # Generate grid units at three scales
  gridunits10 <- make_gridunits(units, gridsize = 10000)
  gridunits30 <- make_gridunits(units, gridsize = 30000)
  gridunits60 <- make_gridunits(units, gridsize = 60000)

  # Load the unit-to-grid-size configuration
  unitgridsize <- fread("data/unitgridsize.csv") %>% setkey(UnitId)

  # Merge unit grid size with grid units for each scale
  a <- merge(unitgridsize[GridSize == 10000], gridunits10 %>% select(UnitId, GridId, GridArea))
  b <- merge(unitgridsize[GridSize == 30000], gridunits30 %>% select(UnitId, GridId, GridArea))
  c <- merge(unitgridsize[GridSize == 60000], gridunits60 %>% select(UnitId, GridId, GridArea))
  gridunits <- st_as_sf(rbindlist(list(a,b,c)))
  rm(units,unitgridsize,gridunits10,gridunits30,gridunits60,a,b,c)
  
  # Cast to standardized geometry type
  gridunits <- st_cast(gridunits)

  # Export to shapefile (optional)
  st_write(gridunits, "data/gridunits.shp", delete_layer = TRUE)
  st_write(gridunits, "data/gridunits.csv", delete_dsn = TRUE)
}
