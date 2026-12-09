# Chlorophyll a: download and analysis

This guide describes the monthly Copernicus Marine workflow in
[`data_cphl_eo_copernicus_monthly.R`](./data_cphl_eo_copernicus_monthly.R).
It downloads satellite chlorophyll a (`CHL`), summarizes it for each assessment
unit and month, and produces two different annual summaries.

## Daily workflow

[`data_cphl_eo_copernicus.R`](./data_cphl_eo_copernicus.R) processes
`year_start` through `year_end`, inclusive (currently 2015).
Run it from the repository root with `source("data_cphl_eo_copernicus.R")`
after preparing the packages, units shapefile, and login described below.
It uses the daily Level 3 dataset
`cmems_obs-oc_atl_bgc-plankton_my_l3-multi-1km_P1D`, requesting March 1 through
September 30. It requests `CHL` for the units' bounding box using the Toolbox
`subset` command. For each year, the script:

1. Downloads `data/cphl_eo_copernicus_daily_<year>.nc` only if that file is
   missing. A failed download stops processing without promoting the temporary
   cache.
2. Extracts daily unit statistics and saves
   `data/cphl_eo_copernicus_daily_<year>_processed.csv`, or reuses that year's
   processed CSV if it already exists. Fields are `IndicatorId`, `UnitId`,
   `Year`, `Month`, `Day`, `ES`, `SD`, and `N`; rows with missing `ES` are omitted.
3. Adds the daily results to the combined
   `data/cphl_eo_copernicus_daily_processed.csv` and calculates both monthly
   and annual weighted and unweighted summaries directly from daily results.

Only the configured years are included, regardless of other cached files.
The combined daily CSV is rebuilt each run; an existing combined CSV does
not replace the per-year caches. Daily raster extraction holds only one
year in memory at a time.

After the loop, four summary CSVs are written in `data/`:

| File | Rows |
| --- | --- |
| `cphl_eo_copernicus_daily_processed_monthly_weighted.csv` | Unit, year, and month |
| `cphl_eo_copernicus_daily_processed_monthly_unweighted.csv` | Unit, year, and month |
| `cphl_eo_copernicus_daily_processed_annual_weighted.csv` | Unit and year |
| `cphl_eo_copernicus_daily_processed_annual_unweighted.csv` | Unit and year |

Summary fields are `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, and `N`,
plus `Month` in the monthly files. Both weighted monthly and annual means use
daily coverage counts (`N`). Population SD pools within-day and between-day
variation: `sqrt(sum(N * (SD^2 + (ES - pooled_mean)^2)) / sum(N))`.
Weighted `N` sums daily coverage within the month or year.

Unweighted monthly means give each available daily mean equal weight.
Unweighted annual means also give each available **daily mean** equal weight,
not each month. Unweighted `SD` is the sample SD between daily means;
`N` counts days for both monthly and annual summaries. A
single input mean produces missing sample SD. Annual summaries cover only
the months present, not necessarily a full calendar year.

To reanalyse a year after changing its NetCDF data or the units, move or
remove that year's processed CSV. Changing the dataset or seasonal settings
also requires replacing the affected NetCDF caches. Summary files are
overwritten on every successful run; if a run fails, the combined daily CSV
may contain only the years completed so far. Rerun to rebuild it.

Run the focused regression tests with
`Rscript tests\test-cphl-daily-workflow.R`. They use small in-memory rasters
and mocked downloads, without modifying the production data.

## Prerequisites

- Run from the repository root on Windows with R and the packages `sf`,
  `data.table`, `terra`, `exactextractr`, `dplyr`, `tidyr`, and `lubridate`
  available. `lubridate` provides the `month()` and `year()` functions used by
  the script.
- Prepare `data/units.shp` and its shapefile sidecars. The polygons need an
  `Id` column and geographic longitude/latitude coordinates for the download
  bounding box. [`data_units.R`](./data_units.R) creates these files from the
  published assessment units if `data/units.shp` does not already exist. Its
  sequential `Id` values depend on the input units and their ordering; retain
  the same units file when comparing results across runs.
- To download, you need a Copernicus Marine account, network access, and the
  Windows Copernicus Marine Toolbox executable. If there are already matching
  NetCDF files, the script skips the download entirely.

For a first download, prepare and authenticate the executable before running
the analysis. From the repository root in PowerShell:

```powershell
Invoke-WebRequest -Uri "https://github.com/mercator-ocean/copernicus-marine-toolbox/releases/download/v2.3.0/copernicusmarine.exe" -OutFile "data\copernicusmarine.exe"
.\data\copernicusmarine.exe login
```

Follow the login prompts. Do not put credentials in the script or this guide.
The script can download the executable if it is missing, but it does not pause
for login before attempting the data downloads.

## Download settings

The script requests the monthly Level 4 dataset
`cmems_obs-oc_atl_bgc-plankton_my_l4-multi-1km_P1M` from
[OCEANCOLOUR_ATL_BGC_L4_MY_009_118](https://data.marine.copernicus.eu/product/OCEANCOLOUR_ATL_BGC_L4_MY_009_118/services).
Its current settings are:

- Years `1997` through `2026`, inclusive, controlled by `year_start` and
  `year_end`.
- March 1 through September 30 for each year.
- Variable `CHL` and the bounding box of all assessment units, with
  `strict-inside` coordinate selection.
- One compressed NetCDF file per year, named
  `data/cphl_eo_copernicus_monthly_<year>.nc`.

These are requested dates, not a guarantee of available data. Check the
product's coverage and the downloaded files, especially at the start and end
of the range. The script runs the download command for each year but does not
check its exit status.

## Run

Set the R working directory to the repository root. The current script has an
uncommented separator line and does not attach `lubridate`; use this R snippet
to comment the separator in memory and provide the date functions:

```r
library(lubridate)

script <- readLines("data_cphl_eo_copernicus_monthly.R", warn = FALSE)
script <- sub("^--+$", "# separator", script)
source(textConnection(script))
```

Alternatively, comment out the separator in the script and attach `lubridate`
before sourcing it normally. If no matching NetCDF files exist, the script
attempts the downloads first; otherwise it proceeds with the files already
present. It then extracts the monthly statistics unless the monthly processed
CSV already exists. Finally, it reads that CSV and writes both annual outputs.

## Analysis and outputs

`exact_extract()` summarizes raster cells intersecting each unit for each
monthly raster layer. The mean and population standard deviation are weighted
by the fraction of each cell inside the unit. Its `count` is the **sum of those
coverage fractions for non-missing cells**, not a literal count of independent
measurements; it can be fractional. These are coverage-fraction weights, not
explicit geographic cell-area weights.

| File in `data/` | Rows | Fields |
| --- | --- | --- |
| `cphl_eo_copernicus_monthly_processed.csv` | Unit and month | `IndicatorId`, `UnitId`, `Year`, `Month`, `ES`, `SD`, `N` |
| `cphl_eo_copernicus_annual_processed_weighted.csv` | Unit and year | `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, `N` |
| `cphl_eo_copernicus_annual_processed_unweighted.csv` | Unit and year with a non-missing monthly mean | `IndicatorId`, `UnitId`, `Year`, `ES`, `SD`, `N` |

`IndicatorId` is set to `302`, and `UnitId` comes from the polygon `Id`.
`ES` is the chlorophyll a mean. `SD` and `N` have different meanings in the
two annual files:

- **Weighted:** monthly means are weighted by their monthly `N`. The annual
  population SD pools within-month and between-month variation:
  `sqrt(sum(N * (SD^2 + (ES - annual_mean)^2)) / sum(N))`. Annual `N` is
  `sum(N)` across months with positive coverage. A pixel represented in
  multiple months contributes in each month, so this is not a count of unique
  pixels or independent observations. A group with no positive coverage gets
  `N = 0` and missing `ES` and `SD`; a missing monthly `N` stops processing.
- **Unweighted:** each non-missing monthly mean gets equal weight. `SD` is the
  sample standard deviation *between monthly means*, and `N` is the number of
  non-missing monthly means. `SD` is missing when only one month is available.

Both annual summaries use only the months actually present in the monthly
input, not necessarily every month from March to September or a full calendar
year. Partial coverage can therefore change the meaning of an annual result.

## Re-running and checking results

- The download cache checks only whether **any** file matching
  `cphl_eo_copernicus_monthly_*.nc` exists. It does not check the year range,
  completeness, or whether previous downloads succeeded. Review the NetCDF
  files and download logs before analysis; a partial set will otherwise be
  accepted.
- The monthly analysis is skipped whenever
  `cphl_eo_copernicus_monthly_processed.csv` exists, even if the NetCDF files,
  polygons, or settings changed. Move or rename that specific CSV if you want
  it regenerated; preserve a copy if needed.
- Both annual CSVs are overwritten on each run using the current monthly CSV.
  Preserve them separately before rerunning if the previous results are needed.
- Inspect the years, months, missing values, and `N` in the output before using
  it. A weighted annual `N` and an unweighted annual `N` are not comparable.
