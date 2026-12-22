# Bottom oxygen: Copernicus model indicator analysis

[`data_doxy_model_copernicus.R`](./data_doxy_model_copernicus.R) calculates
annual DOXY indicator statistics directly from valid Copernicus bottom-oxygen
pixel-day values. It reads NetCDF files already present in
`data/o2_bottom/<year>`; it does not download model data.

Run from the repository root:

```r
source("data_doxy_model_copernicus.R")
```

The script processes `year_start` through `year_end`, inclusive, and selects
dates in `months`. Defaults are 2015–2025 and July–October. Configure these
values and the conversion factor at the top of the script. It also requires
`data/gridunits.shp` and its shapefile sidecars. The shapefile must contain
`UnitId`, `GridSize`, `GridId`, and `GridArea`, with valid geometries, one grid
size per assessment unit, unique grid keys, and positive finite areas.

## Annual pixel-day calculation

The script unions the configured grid polygons by assessment unit and
extracts the selected daily raster layers against each unit. Oxygen values
are converted from mmol/m3 to mg/l using the default factor `0.032`.

Each valid pixel-day is weighted by the area of the pixel's intersection with
the assessment unit. `ES` is the weighted empirical 5th percentile: values
are sorted and the first value whose cumulative weight reaches 5% of the total
weight is selected. There is no interpolation, and the calculation is not an
average of grid-unit percentiles.

Each day contributes separately, so a pixel with more valid days contributes
more area-days. Missing values are excluded; no minimum daily or monthly
coverage is imposed. If missingness varies over space or time, the result
describes represented area-days rather than necessarily the complete unit
and season.

`SD` is the area-weighted population standard deviation of all valid pixel-day
concentrations around their weighted mean. It is not the standard deviation
or uncertainty of `ES`. `N` sums pixel coverage fractions across valid
pixel-days; it is not the area weight used for `ES` or an independent sample
size. `NM` counts distinct months with at least one valid contributing
pixel-day. `GridArea` sums the full shapefile areas of grid units containing
valid pixel-days, rather than the area of valid model pixels.

For curvilinear NetCDF inputs, daily layers are rectified to a common
geographic grid using GDAL geolocation arrays and nearest-neighbour sampling
before extraction. The script stops if required geolocation metadata, a valid
CRS, or valid intersecting pixel data is unavailable.

## Outputs

The script writes:

| File in `data/` | Contents |
| --- | --- |
| `o2_bottom_annual.csv` | All configured units and years, including units without valid data |
| `Indicator_DOXY_MODEL_02_copernicus_<start>-<end>.csv` | Covered units and years; `UnitID`, `Period`, `ES`, `SD`, `N`, `NM`, `GridArea` |

The detailed annual file also includes `IndicatorId`, `UnitId`, and `Year`.
Units without valid coverage have missing `ES` and `SD`, and zero `N`, `NM`,
and `GridArea`; the indicator export excludes those units. Concentrations are
in mg/l. Review the interpretation of `N` before using it in downstream
confidence calculations because pixel-day counts are not independent
observations.

## Validation

Run the synthetic-raster and curvilinear regression test from the repository
root:

```powershell
Rscript tests\test-o2-pixel-days.R
```
