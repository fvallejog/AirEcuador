# AirEcuador

AirEcuador imports air quality and meteorological observations from Quito
and air pollutant observations from the Universidad del Azuay station in
Cuenca, Ecuador, into R.

**Version 0.3.1 · Last updated 2026-12-14**

[Installation](#installation) · [Quito](#quito) ·
[Cuenca UDA](#cuenca-ierse-station) · [Plots with openair](#plots-with-openair) ·
[Station maps](#station-maps)

![Hourly CO and wind speed at Belisario, Quito, January 2024](man/figures/quito-series.png)

*Hourly observations from Secretaría de Ambiente / REMMAQ are shown for
Belisario, Quito. The figure is generated with openair using the example below.*

## Data providers and acknowledgements

The observations accessed through AirEcuador are produced and published by
the original monitoring institutions. Their technical, field and research
teams are gratefully acknowledged for station operation, instrument
calibration and maintenance, data validation and public access.

- **Quito** — Air quality and meteorological records are provided by the
  [Secretaría de Ambiente, Municipio del Distrito Metropolitano de Quito](https://datosambiente.quito.gob.ec/),
  through the Red Metropolitana de Monitoreo Atmosférico de Quito (REMMAQ).
  The network is described in this
  [official municipal publication](https://www.quitoinforma.gob.ec/2018/12/26/9-estaciones-de-la-red-de-monitoreo-de-quito/).
- **Cuenca (UDA)** — Pollutant observations from the Universidad del Azuay
  station are provided through
  [IERSE–Universidad del Azuay](https://ierse.uazuay.edu.ec/aire/).
  Project responsibility is credited in the official portal to
  **Chester Sellers, Diego Pacheco and Alexandra Cabrera**.

Access to the records and their documented processing in R are provided by
AirEcuador, including the screening and hourly aggregation described below.
Credit for the measurements is assigned to the original providers.

In publications and other uses of these records, the original provider and
portal should be cited, and the station, variables, observation period and
access date should be reported. AirEcuador should be cited for the software
used to retrieve and process the observations.

## Installation

```r
install.packages("remotes")
remotes::install_url(
  "https://github.com/fvallejog/AirEcuador/archive/refs/heads/main.tar.gz",
  upgrade = "never"
)
library(AirEcuador)
```

The previous dependency on `lhmetools` is no longer required. RAR archives are
read through `archive`. On Linux, `libarchive-dev` (Debian/Ubuntu) or
`libarchive-devel` (Fedora) may be required when that dependency is compiled
from source. Mapping is available when the optional package `leaflet` has
been installed.

## Sources and coverage

| City | Provider and station coverage | Variables | Returned resolution |
| --- | --- | --- | --- |
| Quito | [Secretaría de Ambiente / REMMAQ](https://datosambiente.quito.gob.ec/); stations reported in each archive | CO, NO2, O3, PM10, PM2.5, SO2, LLU, DIR, HUM, IUV, PRE, RS, TMP, VEL | Original hourly observations |
| Cuenca | [IERSE, Universidad del Azuay](https://ierse.uazuay.edu.ec/aire/); UDA station | CO, NO2, O3, PM2.5, SO2 | Original timestamps or hourly means |

The municipal air-quality catalogue links to the IERSE service for
Universidad del Azuay. [Municipal catalogue](https://cuencaendatos.cuenca.gob.ec/dataset/calidad-del-aire).

Observations are retrieved on request. No historical monitoring database is
redistributed with the package. Data rights, quality control and revisions
are governed by the original providers; the MIT license applies to the package
code. The full requested historical range is not guaranteed to be available.

## Quito

```r
co <- extraer_Quito_variable(
  "CO", fecha_inicio = "2024-01-01", fecha_fin = "2024-01-31",
  tz = "America/Guayaquil"
)
head(co)

chillos <- extraer_Quito_estacion(
  "Los Chillos", "2024-01-01", "2024-01-07",
  tz = "America/Guayaquil"
)

head(chillos)
```

Original argument names and output column names are retained. All hours of the
last requested date are included. Files are downloaded and extracted only to
the session's temporary directory and are removed after processing.

The `percentil_limite` argument can be omitted. The default P99.9 screen is
applied automatically. Its configuration is explained under
[quality filters](#quality-filters-and-unavailable-services).

## Cuenca IERSE station

```r
pm25 <- extraer_Cuenca_variable(
  "PM2.5", fecha_inicio = "2025-01-01", fecha_fin = "2025-01-07",
  cobertura_minima = 0.75
)
head(pm25)                    # date, UDA
attr(pm25, "unidades")        # Original provider unit
head(attr(pm25, "cobertura")) # Distinct valid minutes in each hour

uda <- extraer_Cuenca_estacion(
  fecha_inicio = "2025-01-01", fecha_fin = "2025-01-07"
)
head(uda)                    # date, estacion, CO, NO2, O3, PM2.5, SO2

original <- extraer_Cuenca_variable(
  "PM2.5", "2025-01-01", "2025-01-01", resolucion = "original"
)
```

Concentrations are parsed from the service used by the public IERSE chart;
remotely supplied JavaScript is never evaluated. Requests are divided into
intervals of at most seven days and are spaced to limit server load. A failed
chunk causes that variable's whole request to be discarded with a message.

For hourly output, subminute observations are first averaged by minute, so
repeated samples cannot inflate completeness. At least 45 distinct valid
minutes are required by the default threshold. Insufficiently covered and
missing hours are returned as `NA`. No values are interpolated. Coverage is
calculated before any optional percentile filter of the hourly means.

## Plots with openair

Time series, wind roses and pollution roses can be generated with
[openair](https://openair-project.github.io/openair/).
The examples below are based on the same station and dates for all Quito
variables.

```r
# Run once if openair has not been installed
install.packages("openair")
library(openair)
```

### Prepare the Quito observations

The `co` object from the Quito example is reused. Only the two wind variables
are downloaded here. Records are joined by `date`, so missing hours can be
preserved without shifting the alignment of the observations.

```r
vel <- extraer_Quito_variable(
  "VEL", "2024-01-01", "2024-01-31",
  percentil_limite = NULL, tz = "America/Guayaquil"
)
dir <- extraer_Quito_variable(
  "DIR", "2024-01-01", "2024-01-31",
  percentil_limite = NULL, tz = "America/Guayaquil"
)

# Downloaded station columns must be available before plotting
stopifnot(all(vapply(
  list(co, vel, dir),
  function(x) nrow(x) > 0L && "Belisario" %in% names(x),
  logical(1)
)))

quito_openair <- merge(
  data.frame(date = co$date, co = co$Belisario),
  data.frame(date = vel$date, ws = vel$Belisario),
  by = "date", all = TRUE
)
quito_openair <- merge(
  quito_openair,
  data.frame(date = dir$date, wd = dir$Belisario),
  by = "date", all = TRUE
)
```

The expected openair names `date`, `ws` and `wd` are used. In this example,
wind direction is interpreted in degrees. No unit conversion is applied.
Quito axes and legends are labelled "source units" when no unit row is
supplied in the archives. For directional analysis, the percentile screen
is disabled for the wind variables so that compass directions and strong
winds are retained. Physical checks are still applied.

### Time series

Separate panels and independent vertical scales are used for CO and wind
speed. The figure at the top of this page is produced by this call.

```r
timePlot(
  quito_openair, pollutant = c("co", "ws"),
  group = FALSE, scales = "free_y",
  cols = c("#167D8D", "#D97A3A"),
  name.pol = c("CO", "Wind speed"),
  ylab = "Source units", xlab = "Local time (UTC-05)",
  title = "Quito | Belisario | January 2024"
)
```

### Wind and pollution roses

The distribution of wind direction and speed is shown by the wind rose.
CO observations are grouped by wind direction in the pollution rose.
Only concurrent, finite observations are used for each plot.

```r
wind_data <- subset(
  quito_openair, is.finite(ws) & is.finite(wd) & wd >= 0 & wd <= 360
)
pollution_data <- subset(wind_data, is.finite(co))
stopifnot(nrow(wind_data) > 0L, nrow(pollution_data) > 0L)

windRose(
  wind_data, ws = "ws", wd = "wd", ws.int = 1,
  angle = 30, paddle = FALSE, cols = "viridis",
  key.title = "Wind speed (source units)",
  title = "Belisario | Wind rose"
)

pollutionRose(
  pollution_data, pollutant = "co", ws = "ws", wd = "wd",
  angle = 30, cols = "viridis",
  key.title = "CO (source units)",
  title = "Belisario | CO pollution rose"
)
```

| Wind rose | CO pollution rose |
| --- | --- |
| ![Belisario wind rose, January 2024](man/figures/quito-wind-rose.png) | ![Belisario CO pollution rose, January 2024](man/figures/quito-pollution-rose.png) |

*Source: Secretaría de Ambiente / REMMAQ, Belisario, January 2024.
The frequency of observations is represented by the radial scale.*

### Cuenca UDA time series

The `pm25` object from the Cuenca example is reused. Wind data are not
provided by this UDA service, so only a concentration time series is shown.

```r
stopifnot(nrow(pm25) > 0L, "UDA" %in% names(pm25))
cuenca_openair <- data.frame(date = pm25$date, pm25 = pm25$UDA)

timePlot(
  cuenca_openair, pollutant = "pm25", cols = "#167D8D",
  ylab = "PM2.5 (ug/m3)", xlab = "Local time (UTC-05)",
  title = "Cuenca | Universidad del Azuay | 1-7 January 2025"
)
```

![Hourly PM2.5 at the Universidad del Azuay station in Cuenca](man/figures/cuenca-pm25-series.png)

*Source: IERSE–Universidad del Azuay. Hourly means are shown with the
default 75% valid-minute requirement and P99.9 screen. Gaps are preserved.*

The figures can be reproduced with
[`dev/render-readme-figures.R`](dev/render-readme-figures.R).
The original monitoring providers, AirEcuador and openair should be cited
when these graphics are used. Software references can be retrieved with
`citation("AirEcuador")` and `citation("openair")`.

## Station maps

```r
mapa_estaciones()                  # Quito, default
mapa_estaciones(ciudad = "Quito")
mapa_estaciones(ciudad = "Cuenca")  # Universidad del Azuay
```

The Quito map contains nine station reference locations. The Cuenca map
shows UDA at the reference location published in the IERSE portal's
geographic metadata. Popups identify the provider and source.
[IERSE air-quality portal](https://ierse.uazuay.edu.ec/aire/).

## Time and units

The UDA reader interprets the displayed times as Ecuadorian local time
(`America/Guayaquil`) by default. The `tz` argument controls this interpretation.

For compatibility, the old Quito default `tz = "UTC"` is retained. In version
0.2.0, Excel wall-clock values were labelled as UTC without conversion from
Ecuadorian local time. The same numeric timestamps are reproduced by this
default. For records interpreted as local time, `tz = "America/Guayaquil"`
should be supplied explicitly; UTC instants can then be displayed as follows:

```r
format(co$date, tz = "UTC", usetz = TRUE)
```

Units, when reported in a separate header row, are retained in
`attr(x, "unidades")` for Quito. When no unit row is supplied, `NA` is recorded;
units are not inferred from concentrations. Cuenca units are retrieved from
the provider's measurement metadata. Units are not harmonized between
cities. In particular, Cuenca gas measurements must not be treated as mass
concentrations when ppm or ppb have been reported. No mass-to-volume or
temperature/pressure conversion is performed by the package.

## Quality filters and unavailable services

`percentil_limite` is optional in all four extractors. The default can be
used without writing the argument in the call. A different threshold can
be selected or the percentile screen can be disabled for a documented
analytical purpose.

| Argument supplied | Percentile screening |
| --- | --- |
| Omitted | P99.9 is applied (`0.999`) |
| `percentil_limite = 0.995` | P99.5 is applied |
| `percentil_limite = NULL` | Percentile screening is disabled; physical checks are retained |

The selected setting and requested dates should be reported when results
are published. High observations are not necessarily measurement errors.

The maintainer's filtering policy is applied to Quito and Cuenca: physical
and measurement-domain checks first, then P99.9 separately for each station
and variable. `percentil_limite = 0.999` is the default in all four extractors.
The type-7 sample quantile is estimated over the requested interval at the
returned resolution, after physical exclusions. Values strictly above the
threshold become `NA`; values equal to it are retained. Dates and rows are
preserved. The percentile is a chosen statistical screen, not a regulatory
limit or proof that a high concentration is erroneous. In short intervals,
the fraction removed can exceed 0.1% because sample quantiles are interpolated.

Nonfinite and negative pollutant values are excluded. Nonnegative
meteorological variables reject negatives, and pressure rejects zero.
Additional checks use the reported units:

| Variable | Recognized unit | Accepted measurement domain |
| --- | --- | --- |
| TMP | Celsius / kelvin / Fahrenheit | At or above absolute zero; valid negative Celsius/Fahrenheit values are retained |
| HUM | Percent / fraction | 0--100 / 0--1 |
| DIR | Degrees / radians | 0--360 / 0--2*pi |
| Pollutant concentration | ppm / ppb | 0--1e6 / 0--1e9 |

Unit-dependent bounds are not guessed when units are missing or unrecognized.
No arbitrary upper limit is assigned to mass concentrations, rainfall, wind
speed or radiation. These checks do not replace the provider's quality flags
or instrument-specific validation. Celsius and kelvin interpretation follows
the [SI temperature scale](https://www.nist.gov/pml/owm/si-units-temperature).

For UDA, the reader checks original observations before calculating minute
and hourly averages and counting valid minutes. The percentile threshold
for each series is calculated after combining all download chunks.

The applied bounds, counts and threshold are available for review:

```r
attr(co, "control_calidad")
attr(pm25, "control_calidad")
```

Each record identifies its station, variable, unit, stage and resolution,
with input counts, missing/non-numeric/nonfinite values, physical exclusions,
the percentile threshold, percentile exclusions and remaining valid values.
UDA reports original and output stages separately. `percentil_limite = NULL` disables the percentile screen while
retaining physical checks.

Network failures and changed source formats are reported through messages and
empty results. Empty results must be checked before downstream analysis:

```r
if (nrow(pm25) == 0L) {
  message("No observations were returned; the source and dates should be checked.")
}
```

## Development checks

Offline regression tests are included for dates, station alignment, time-zone
interpretation, units, hourly completeness and remote-service failures.
Separate live checks can be run explicitly by the maintainer:

```sh
Rscript dev/validate-downloads.R
R CMD build .
R CMD check --as-cran AirEcuador_0.3.1.tar.gz
```

Checks on Linux, Windows, macOS and R-devel are configured in GitHub Actions.
The R-devel job checks the package's required dependencies and regression
tests. Map rendering is checked with R release on Linux, Windows and macOS.
The current results should be reviewed before submission. CRAN acceptance is
determined by its maintainers.

Package maintenance: Fidel Vallejo, <fidel.vallejo@unach.edu.ec>.
