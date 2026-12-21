# In-situ observations: preparation and analysis

`data.R` is the assessment pipeline for the in-situ indicators. It downloads
or reuses the configured station-sample files, assigns samples to assessment
units and their configured grid units, calculates annual indicator values,
combines them with reported and model-derived indicators, and writes the
assessment outputs. It is a full assessment run, not a standalone in-situ
export script.

## Run and configure

Run from the repository root. The application loads these packages before
sourcing `data.R`; for a manual run, attach them first:

```r
library(data.table)
library(readxl)
library(sf)
library(tidyverse)
source("data.R")
```

By default, the script runs `COMP 5 (2021-2026)`. Set `assessmentPeriod`
before sourcing it to run another period supported in `data.R`:

```r
assessmentPeriod <- "COMP 5 (2015-2020)"
source("data.R")
```

The script stores period inputs in
`<assessmentDataDir>/<assessmentPeriod>/input` and results in the corresponding
`output` directory. `assessmentDataDir` defaults to `COMPEAT_DATA_DIR`, or
`data` if that environment variable is unset. `assessmentOutputDir` can be set
to override the output directory.

Existing input files are reused. Set `assessmentForceDownload <- TRUE` before
sourcing to download configured inputs again. Downloaded ZIP files are
re-extracted on each run. Each file is published to the input directory only
after a successful download; a failed transfer stops the run.

## Input data and spatial assignment

For each assessment period, `data.R` selects the assessment-unit archive,
configuration workbook, station sample files, and any available Copernicus
indicator files from the URLs configured near the top of the script. The
station sources used for in-situ calculations are:

- **BOT**: bottle and low-resolution CTD data.
- **CTD**: high-resolution CTD data.
- **PMP**: pump data.

The three sample tables are combined, given source-type codes (`B`, `C`, `P`),
and normalized to a common set of fields. The script contains a separate
column mapping for the newer COMP 5 station-file schema. Station identity is
based on cruise, station, source type, date and time, and coordinates.

Assessment-unit polygons are projected to ETRS89 / LAEA Europe (`EPSG:3035`).
The configuration workbook's `UnitGridSize` sheet selects 10, 30, or 60 km
grid cells for each unit. Station coordinates are projected to the same CRS
and joined to intersecting grid-unit polygons. Samples that do not intersect
a configured grid unit are dropped. A station on a grid boundary can intersect
more than one grid-unit polygon.

For oxygen observations without a reported bottom depth, the script requests
bathymetric depth from the EMODnet Bathymetry REST service at the station
coordinates. The returned average depth is used as the fallback depth to
bottom; an unsuccessful lookup leaves it missing. The deepest-sample metric
therefore depends on this lookup when the sample file lacks bottom depth.

## Indicator values and sample filters

Indicator definitions in the workbook's `Indicators`, `IndicatorUnits`, and
`IndicatorUnitResults` sheets control indicator names, years, months, depth
ranges, metrics, thresholds, and unit-level settings. For each configured
in-situ indicator, the script derives `ES` (the observation value) and `ESQ`
(the associated ODV quality flag) from station fields as follows:

| Indicator | Observation value (`ES`) | Quality flag (`ESQ`) |
| --- | --- | --- |
| Dissolved Inorganic Nitrogen (DIN) | Nitrate + nitrite + ammonium, with missing components ignored; nitrate must be present | Maximum of the three component flags |
| Dissolved Inorganic Phosphorus (DIP) | Phosphate phosphorus | Phosphate flag |
| Chlorophyll a | Chlorophyll a | Chlorophyll a flag |
| Oxygen Deficiency | Dissolved oxygen in ml/l divided by `0.7` | Dissolved-oxygen flag |
| Total Nitrogen / Total Phosphorus | The corresponding reported concentration | The corresponding variable's flag |
| Secchi Depth | Reported Secchi depth | Secchi-depth flag |
| DIN:DIP / TN:TP | The corresponding nitrogen concentration divided by phosphorus concentration | Maximum of the contributing flags |

For all these indicators, samples are retained only when the configured
assessment period and month window match, depth is within the configured
inclusive bounds, `ES` is present, `ESQ <= 1`, and the sample has a spatial
unit assignment. When `MonthMin > MonthMax`, the month window wraps across the
calendar year: observations in months at or above `MonthMin` are assigned to
the following `Period` year, and both ends of the window are included.

The optional dissolved-nutrient salinity normalization is controlled by
`dissolved_inorganic_nutrients_are_salinity_normalised` and is off by default.
When enabled for DIN and DIP, a per-indicator, per-unit linear regression of
`ES` on salinity is used. Values are adjusted to the unit's mean observed
salinity only when the salinity slope is significant at `p < 0.05`:

```text
ES_normalized = ES_observed + slope * (mean_unit_salinity - sample_salinity)
```

## Aggregation to annual grid-unit and assessment-unit values

The workbook's `Metric` selects the station and annual calculation. The
grouping hierarchy uses the observation's assessment unit, grid ID, period,
month, station ID, and (for means) depth:

- **Mean**: average observations at each station-depth-period-month; average
  those depth means at each station-period-month; then average the resulting
  station-month values for the annual `ES`.
- **Minimum**: find the minimum observation at each station-period-month, then
  take the minimum of those station-month minima for annual `ES`.
- **5th percentile of deepest sample within 10 meters from bottom**: retain the
  deepest qualifying sample at each station when it is no more than 10 m above
  the sea floor, then calculate the annual 5th percentile using R's default
  `quantile()` interpolation (type 7).

For each metric, the script calculates annual `SD`, `N`, and `NM` from its
annual aggregation rows. Their meanings depend on the metric: `N` is the
number of station-month summaries for Mean and Minimum, and the number of
selected station samples for the deepest-sample percentile. It is not always
the count of raw measurements. `SD` is the sample standard deviation (`sd()`)
of the values at the corresponding annual aggregation level. `NM` is the
number of distinct contributing months.

`GridArea` is the sum of configured grid-unit areas with at least one
contributing aggregation row during that period. It represents the area of
sampled grid units, not an area-weighted mean of station observations. The
script does not spatially interpolate station values across unsampled areas.

## Combining and assessing indicators

Annual in-situ results are combined with any configured unit-level reported
results and with available Copernicus indicators. The model and EO CSVs are
mapped to their configured indicator IDs in `data.R`. Missing optional model
or EO files produce warnings; they are not silently treated as in-situ data.

Chlorophyll a can combine in-situ indicator `301` and satellite indicator
`302` into combined indicator `3`. By default,
`combined_Chlorophylla_IsWeighted` is `TRUE`: the satellite result has weight
1, and the in-situ weight depends on the mean of general/specific temporal and
spatial confidence (`C`): 50/50 for `C >= 75`, 30/70 for `C >= 50`, otherwise
10/90. Set the flag to `FALSE` for the script's simple unweighted mean.
Combined chlorophyll `SD` is missing; `N` is summed, while `NM` and `GridArea`
are the maximum of the component values.

The configured confidence limits are applied to annual indicator rows:

- General temporal confidence (`GTC`) uses `N`; specific temporal confidence
  (`STC`) compares covered months (`NM`) with potential months (`NMP`).
- General spatial confidence (`GSC`) compares `N` with the estimated number of
  grid units in the assessment unit. Specific spatial confidence (`SSC`)
  compares sampled `GridArea` with assessment-unit area.
- Temporal (`TC`) and spatial (`SC`) confidence are the respective means of
  their general and specific scores.
- Annual standard error and confidence interval use `SD / sqrt(N)`.
- Assessment-period accuracy confidence uses `ES`, the configured target and
  acceptable deviation, and `SD / sqrt(N_OBS)`, where `N_OBS` is the sum of
  annual `N` values for the indicator and unit.

These annual results are then summarized over the configured assessment
period. The pipeline calculates status ratios/classes and confidence classes,
and produces category- and assessment-level summaries.

## Outputs

The active output files are written under the period's `output` directory:

| File | Contents |
| --- | --- |
| `Units.shp` and sidecars | Assessment-unit geometries and identifiers used for the run |
| `StationSamplesBOT.csv.gz`, `StationSamplesCTD.csv.gz`, `StationSamplesPMP.csv.gz` | Source samples that were assigned to grid units |
| `StationsBOT.csv.gz`, `StationsCTD.csv.gz`, `StationsPMP.csv.gz` | Unique mapped station locations and dates for the app |
| `Annual_Indicator.csv.gz` | Annual indicator results, including estimates, confidence metrics, and status calculations |
| `Assessment_Indicator.csv.gz` | Indicator summaries over the assessment period |
| `Assessment.csv.gz` | Category and overall assessment summaries |
| `InputDataSources.csv` | Dataset identifiers and filenames used for the result |

`Annual_Indicator.csv.gz` includes in-situ, reported, and available model/EO
indicator rows; it is not an in-situ-only file. Its `ES`, `SD`, `N`, `NM`, and
`GridArea` fields follow the definitions above for station-derived indicators.
`InputDataSources.csv` records the BOT, CTD, and PMP filenames and any optional
indicator file actually added to the run.

The script's assessment outputs are consumed by the application. For reruns
through the application or its storage workflow, see
[`RERUN_ASSESSMENT_GUIDE.md`](./RERUN_ASSESSMENT_GUIDE.md).
