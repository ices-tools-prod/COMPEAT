# Bottom oxygen: Copernicus model indicator analysis

`data_doxy_model_copernicus.R` reads Copernicus bottom-oxygen model output
for the DOXY indicator and creates pixel-first daily, monthly, and annual
indicator statistics. It processes NetCDF files already present in
`data/o2_bottom/<year>`. It does not download model data.

Run it from the repository root:

```r
source("data_doxy_model_copernicus.R")
```

The script processes `year_start` through `year_end`, inclusive, and filters
daily model fields to `months`. Its current defaults are 2015 through 2025
and July through October. It requires `data/gridunits.shp` and all shapefile
sidecars.

## Input and unit conversion

For each year, the script reads every `.nc` file in
`data/o2_bottom/<year>`. It validates that:

- Every raster has time metadata for every layer.
- Every layer date belongs to the requested year.
- The selected rasters have consistent grids.
- Dates are unique.
- The raster stack has a CRS.
- At least one selected date is available.

The selected model values are assumed to be dissolved oxygen in
mmol/m3. The script converts them to mg/l with:

```text
oxygen in mg/l = oxygen in mmol/m3 * 0.032
```

The default conversion factor is `0.032`. It can be changed at the top of the
script for testing or when the source units change.

The grid-unit shapefile must contain `UnitId`, `GridSize`, `GridId`, and
`GridArea`. It must have a valid CRS, unique `(UnitId, GridSize, GridId)`
keys, one grid size per assessment unit, positive finite areas, and valid
non-empty geometries.

## Pixel-first aggregation

For a selected period, the script first aggregates the raster stack at each
native model pixel:

1. Calculate the temporal 5th percentile of valid daily values for annual
   and monthly summaries.
2. Count the valid days contributing to the summary.
3. Mark every selected month that has at least one valid day.
4. Convert the pixel summary to mg/l.

This is done before grid-unit or assessment-unit aggregation. For an annual
period, the 5th percentile is calculated directly across all selected daily
layers in the year using R's default type 7 interpolation, ignoring missing
values. It is not a percentile of spatial values or an average of monthly
summaries. The monthly workflow calculates the same percentile using only
the days in that month. The daily workflow calculates one spatial result for
each date; its single value per pixel is unchanged.

The script then uses `exactextractr` to extract the pixel summaries into every
grid-unit polygon. Within a grid-unit intersection:

- `ES` is the area-weighted mean of valid temporal pixel summaries.
- `SD` is the weighted population standard deviation of those pixel summaries.
- `N` is the sum of the pixel valid-day counts multiplied by pixel
  polygon-coverage fractions. It is a fractional coverage-weighted
  count, not an ordinary observation count or an effective sample size.
- `CoveredMonth<N>` is true if at least one valid pixel for that month
  intersects the grid unit.

Only pixels with a finite temporal summary, a positive valid-day count, and
positive polygon coverage contribute to grid-unit statistics.

## Curvilinear model grids

Some NetCDF model grids use curvilinear longitude/latitude coordinates rather
than a regular projected grid. For these inputs, the script:

1. Detects GDAL geolocation metadata on the native raster stack.
2. Reads the `GEOLOCATION` metadata from the NetCDF source.
3. Restores that metadata on temporary raster summaries.
4. Projects the summaries to `EPSG:4326` using nearest-neighbour sampling.
5. Uses the rectified summaries for grid-unit extraction.

Georeferencing is performed after temporal pixel summaries and valid-day counts
are calculated. Nearest-neighbour sampling keeps both summary and count
summaries at the native-pixel level during rectification. The script stops
if required geolocation metadata or a valid CRS is missing.

## Assessment-unit pooling

The grid-unit results are pooled to each assessment unit (`UnitId`) in two
ways:

- **Weighted:** grid-unit means are weighted by the shapefile `GridArea`.
- **Unweighted:** all contributing grid units receive equal weight.

For both variants, `ES` is the weighted or unweighted mean of the
contributing grid-unit means. The population spatial spread is:

```text
SD = sqrt(sum(weight_i * (SD_grid_i^2 +
                           (ES_grid_i - ES_unit)^2)) / sum(weight_i))
```

Here, `weight_i` is `GridArea` for weighted pooling and 1 for unweighted
pooling. This SD combines variation within grid units with variation between
grid-unit means. It is a spatial population summary; it does not describe
daily variability within pixels.

Additional fields are:

- `N`: sum of grid-unit coverage counts.
- `NM`: number of selected months with valid contributing data anywhere in
  the assessment unit.
- `GridArea`: sum of the shapefile areas for contributing grid units.

`GridArea` is the represented grid area, not the area of valid model pixels.
Each contributing grid unit is counted once per period, even when only part
of it contains valid pixels. For units with no valid coverage:

- `ES` and `SD` are missing.
- `N` is 0.
- `NM` is 0.
- `GridArea` is 0.

## Outputs

The script writes the following files in `data/`:

| File | Rows | Main fields |
| --- | --- | --- |
| `o2_bottom_<year>_processed.csv` | Assessment unit, year, month, and day | `IndicatorId`, `UnitId`, `Year`, `Month`, `Day`, `ES`, `SD`, `N` |
| `o2_bottom_processed.csv` | Combined daily rows | `IndicatorId`, `UnitId`, `Year`, `Month`, `Day`, `ES`, `SD`, `N` |
| `o2_bottom_monthly_weighted.csv` | Assessment unit, year, and month | `IndicatorId`, `UnitId`, `Year`, `Month`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `o2_bottom_monthly_unweighted.csv` | Assessment unit, year, and month | `IndicatorId`, `UnitId`, `Year`, `Month`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `o2_bottom_annual_weighted.csv` | Assessment unit and year | `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `o2_bottom_annual_unweighted.csv` | Assessment unit and year | `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `Indicator_DOXY_MODEL_02_copernicus_<start>-<end>.csv` | Covered assessment unit and year, weighted | `UnitID`, `Period`, `ES`, `SD`, `N`, `NM`, `GridArea` |

The `IndicatorId` in the detailed outputs is configured as `402L`. The
indicator export follows the chlorophyll export format and excludes units
without valid coverage. All concentration estimates
(`ES` and `SD`) are in mg/l. `N` and `NM` use the definitions above.

The script also retains in its cache the intermediate grid-unit summaries:

- Annual grid-unit `ES`, `SD`, `N`, and monthly coverage fields.
- Monthly grid-unit summaries.

## Cache

Each processed year is cached at:

```text
data/o2_bottom_<year>_pixel_first_v4.rds
```

The cache key is versioned and includes:

- Script cache format version 4.
- Indicator ID.
- Year.
- Selected months.
- Oxygen conversion factor.
- MD5 signatures of the grid shapefile and sidecars.
- Source NetCDF file size and modification time.

Changing the indicator ID, selected months or conversion factor, editing the grid
shapefile, or changing a source file's size or modification time causes
reprocessing for that year. The cache is not used when source NetCDF files
are unavailable. Earlier caches are ignored: version 3 used monthly pixel
means, version 2 used annual pixel means, and version 1 did not handle
curvilinear geolocation metadata.

## Validation

The workflow is covered by `tests/test-o2-pixel-first.R`. Run the focused
test from the repository root with:

```powershell
Rscript tests\test-o2-pixel-first.R
```

The test covers weighted and unweighted annual/monthly pooling, conversion
units, daily output, cache invalidation, duplicate dates, inconsistent raster
grids, missing coverage, regular geographic rasters, and curvilinear
georeferencing.

