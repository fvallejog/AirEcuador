# README figure provenance

The README figures are generated from observations retrieved through
AirEcuador 0.3.1. The original monitoring institutions are credited in the
README and below.

| Figure | Original provider | Station | Observation period, Ecuadorian local time |
| --- | --- | --- | --- |
| `quito-series.png` | Secretaría de Ambiente / REMMAQ | Belisario, Quito | 2024-01-01 to 2024-01-31 |
| `quito-wind-rose.png` | Secretaría de Ambiente / REMMAQ | Belisario, Quito | 2024-01-01 to 2024-01-31 |
| `quito-pollution-rose.png` | Secretaría de Ambiente / REMMAQ | Belisario, Quito | 2024-01-01 to 2024-01-31 |
| `cuenca-pm25-series.png` | IERSE–Universidad del Azuay | UDA, Cuenca | 2025-01-01 to 2025-01-07 |

The Quito archives are retrieved from
<https://datosambiente.quito.gob.ec/datos/CO.rar>,
<https://datosambiente.quito.gob.ec/datos/VEL.rar> and
<https://datosambiente.quito.gob.ec/datos/DIR.rar>.
UDA observations are retrieved through the service used by
<https://ierse.uazuay.edu.ec/aire/>. The sources were accessed on 2026-12-14.

CO is shown after the default per-station P99.9 screen and physical checks.
The percentile screen is disabled for VEL and DIR; physical checks are
retained. Direction is interpreted in degrees, as stated in the example.
Quito values are labelled as source units because no separate unit row was
provided in the downloaded archives. No concentration or wind-speed unit
conversion is applied. UDA PM2.5 is reported in `ug/m3`, and hourly means are
generated with at least 45 distinct valid minutes. Its default P99.9 screen
is applied after hourly averaging. No missing values are interpolated.

| Series | Hourly rows | Finite observations used |
| --- | --- | --- |
| Quito CO | 744 | 720 |
| Quito VEL | 744 | 744 |
| Quito DIR | 744 | 744 |
| UDA PM2.5 | 168 | 167 |

The roses are generated from concurrent observations. The wind rose is
based on 744 speed/direction pairs; the CO pollution rose is based on 720
CO/speed/direction triples. Radial scales represent observation frequency.
No source apportionment is implied by these descriptive plots.

The figures were rendered with R 4.5.0 and openair 3.1.0. They can be
regenerated from the repository root with:

```r
source("dev/render-readme-figures.R")
```

AirEcuador and openair must first be installed. The optional
`AIRECUADOR_FIGURE_CACHE` environment variable can be set to a directory for
reusing downloaded RDS files. The cache is kept outside the repository by
default. Only the derived PNG figures are committed.
