# Chlorophyll a: download and analysis

Two existing procedures produce Copernicus chlorophyll a (CPHL) indicator
inputs:

- [`data_cphl_eo_copernicus.R`](./data_cphl_eo_copernicus.R) downloads or reads
  daily Level 3 NetCDF files and uses the pixel-first, grid-unit aggregation
  procedure.
- [`data_cphl_eo_copernicus_simple.R`](./data_cphl_eo_copernicus_simple.R)
  reads existing annual daily NetCDF files and produces a legacy-style annual
  observation mean. It does not download data.

## Pixel-first daily workflow

Run `data_cphl_eo_copernicus.R` from the repository root:

```r
source("data_cphl_eo_copernicus.R")
```

The script processes `year_start` through `year_end`, inclusive, and filters
daily observations to `selected_months`. Its current defaults are 2015 through
2026 and March through September. It requires `data/gridunits.shp` and all of
its shapefile sidecars.

For each year, the script:

1. Reuses `data/cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_<year>.nc`
   if present.
2. Otherwise downloads the selected date range for that year with the
   Copernicus Marine Toolbox.
3. Filters the raster stack to `selected_months`.
4. Computes a valid-day mean and coverage count at each native pixel.
5. Extracts area-weighted pixel means and population SD within each grid unit.
6. Pools covered grid units to each assessment unit using either `GridArea`
   weights or equal weights.

Existing NetCDF files are reused even if `selected_months` changes. Inspect
their date coverage before rerunning. The script warns when no raster dates
exist for an entirely missing selected month, but it does not detect every
possible gap within a month.

The annual and monthly `N` values are coverage counts: valid pixel-days that
are fractionally allocated at polygon boundaries. They are not ordinary
observation counts or independent sample sizes. The spatial population SD
combines within-grid and between-grid variation. These statistics differ from
the simple procedure described below.

The script writes the following files in `data/`:

| File | Rows | Main fields |
| --- | --- | --- |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_<year>_processed.csv` | Unit, year, month, and day | `IndicatorId`, `UnitId`, `Year`, `Month`, `Day`, `ES`, `SD`, `N` |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed.csv` | Combined daily rows | `IndicatorId`, `UnitId`, `Year`, `Month`, `Day`, `ES`, `SD`, `N` |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed_monthly_grids.csv` | Grid unit, year, and month | Grid attributes and pixel-derived statistics |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed_monthly_weighted.csv` | Assessment unit, year, and month | `IndicatorId`, `UnitId`, `Year`, `Month`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed_monthly_unweighted.csv` | Assessment unit, year, and month | `IndicatorId`, `UnitId`, `Year`, `Month`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed_annual_grids.csv` | Grid unit and year | Grid attributes and pixel-derived statistics |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed_annual_weighted.csv` | Assessment unit and year | `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_processed_annual_unweighted.csv` | Assessment unit and year | `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, `N`, `NM`, `GridArea` |
| `Indicator_CPHL_EO_02_copernicus_<start>-<end>.csv` | Assessment unit and year | `UnitID`, `Period`, `ES`, `SD`, `N`, `NM`, `GridArea` |

The pixel-first cache is
`data/cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_<year>_pixel_first.rds`.
It is invalidated when selected months, grid shapefile contents, or the NetCDF
file size/modification time change.

## Legacy-style annual observation mean

Run [`data_cphl_eo_copernicus_simple.R`](./data_cphl_eo_copernicus_simple.R)
from the repository root:

```r
source("data_cphl_eo_copernicus_simple.R")
```

The script uses existing annual daily NetCDF files named
`cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_<year>.nc`. It processes
the configured `year_start` through `year_end`, selects March through September
by default, and aggregates valid pixel-day observations by assessment unit.
It does not use Copernicus downloads or `exactextractr`; `terra` aggregates
per-pixel sums and counts before zonal pooling by grid unit and assessment unit.
Grid-unit assignment uses raster cell centers, and pixel values are not
area-weighted.

The script writes
`data/Indicator_CPHL_EO_02_copernicus_simple_<start>-<end>.csv`. Its fields
are `UnitID`, `Period`, `ES`, `SD`, `N`, `NM`, and `GridArea`. Here, `SD` is
a sample standard deviation, `N` is the integer valid pixel-day observation
count, `NM` counts contributing months, and `GridArea` sums grid-unit areas
with data.

Run the focused regression test with:

```powershell
Rscript tests\test-cphl-simple.R
Rscript tests\test-cphl-selected-months.R
```

## Prerequisites

- Run from the repository root on Windows with R and the packages `sf`,
  `data.table`, `terra`, `exactextractr`, and `lubridate`. The simple script
  also uses the packages installed with those dependencies.
- Prepare `data/gridunits.shp` and all shapefile sidecars. The required fields
  are `UnitId`, `GridSize`, `GridId`, and `GridArea`.
- [`data_gridunits.R`](./data_gridunits.R) is the repository script that may
  be used to prepare or update grid-unit inputs. Retain consistent grid units
  when comparing results across runs.
- Downloads require network access and a Copernicus Marine account.

The pixel-first script stores the Windows toolbox executable as
`data/copernicusmarine.exe` and downloads it from the Copernicus Marine Toolbox
v2.5.2 release if it is missing. Authenticate once by running:

```powershell
.\data\copernicusmarine.exe login
```

Do not put credentials in the script or this guide. The script does not pause
for login before a download attempt.

## Download settings

The pixel-first script uses the daily Level 3 dataset
`cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D` and requests variable
`CHL`. For a missing year, it requests a date range from the first to the last
selected month and clips to the longitude/latitude bounding box of the grid
units.

The current settings are:

- Years 2015 through 2026, controlled by `year_start` and `year_end`.
- March through September, controlled by `selected_months`.
- One NetCDF file per year:
  `data/cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D_<year>.nc`.

Download exit status and temporary-file promotion are checked. Requested dates
are not a guarantee of available observations, so inspect the downloaded files
and their date coverage.
