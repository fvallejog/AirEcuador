# Run from the repository root after installing AirEcuador and openair.
# Original monitoring data are downloaded through AirEcuador. Only derived
# figures are written into the repository; observations are cached separately.
library(AirEcuador)
library(openair)

cache_dir <- Sys.getenv("AIRECUADOR_FIGURE_CACHE", unset = tempdir())
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
figure_dir <- file.path("man", "figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

read_observations <- function(filename, reader, ...) {
  path <- file.path(cache_dir, filename)
  if (file.exists(path)) {
    observations <- readRDS(path)
  } else {
    observations <- reader(...)
    if (!nrow(observations)) stop("No observations were returned for ", filename)
    saveRDS(observations, path)
  }
  observations
}

co <- read_observations(
  "quito-CO.rds", extraer_Quito_variable,
  "CO", "2024-01-01", "2024-01-31", tz = "America/Guayaquil"
)
vel <- read_observations(
  "quito-VEL-physical.rds", extraer_Quito_variable,
  "VEL", "2024-01-01", "2024-01-31",
  percentil_limite = NULL, tz = "America/Guayaquil"
)
dir <- read_observations(
  "quito-DIR-physical.rds", extraer_Quito_variable,
  "DIR", "2024-01-01", "2024-01-31",
  percentil_limite = NULL, tz = "America/Guayaquil"
)
pm25 <- read_observations(
  "cuenca-pm25.rds", extraer_Cuenca_variable,
  "PM2.5", "2025-01-01", "2025-01-07", cobertura_minima = 0.75
)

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
wind_data <- subset(
  quito_openair, is.finite(ws) & is.finite(wd) & wd >= 0 & wd <= 360
)
pollution_data <- subset(wind_data, is.finite(co))
stopifnot(nrow(wind_data) > 0L, nrow(pollution_data) > 0L)

series <- timePlot(
  quito_openair, pollutant = c("co", "ws"),
  group = FALSE, scales = "free_y",
  cols = c("#167D8D", "#D97A3A"),
  name.pol = c("CO", "Wind speed"),
  ylab = "Source units", xlab = "Local time (UTC-05)",
  title = "Quito | Belisario | January 2024", plot = FALSE
)
wind <- windRose(
  wind_data, ws = "ws", wd = "wd", ws.int = 1,
  angle = 30, paddle = FALSE, cols = "viridis",
  key.title = "Wind speed (source units)",
  title = "Belisario | Wind rose", plot = FALSE
)
pollution <- pollutionRose(
  pollution_data, pollutant = "co", ws = "ws", wd = "wd",
  angle = 30, cols = "viridis",
  key.title = "CO (source units)",
  title = "Belisario | CO pollution rose", plot = FALSE
)

stopifnot(nrow(pm25) > 0L, "UDA" %in% names(pm25))
cuenca_openair <- data.frame(date = pm25$date, pm25 = pm25$UDA)
cuenca_series <- timePlot(
  cuenca_openair, pollutant = "pm25", cols = "#167D8D",
  ylab = "PM2.5 (ug/m3)", xlab = "Local time (UTC-05)",
  title = "Cuenca | Universidad del Azuay | 1-7 January 2025", plot = FALSE
)

save_figure <- function(object, filename, width, height) {
  ggplot2::ggsave(
    file.path(figure_dir, filename), plot = object$plot,
    width = width, height = height, units = "in", dpi = 160,
    bg = "white"
  )
}
save_figure(series, "quito-series.png", 10, 5.4)
save_figure(wind, "quito-wind-rose.png", 6.4, 6.2)
save_figure(pollution, "quito-pollution-rose.png", 6.4, 6.2)
save_figure(cuenca_series, "cuenca-pm25-series.png", 10, 4.2)

summary <- data.frame(
  series = c("Quito CO", "Quito wind speed", "Quito wind direction", "UDA PM2.5"),
  rows = c(nrow(co), nrow(vel), nrow(dir), nrow(pm25)),
  finite = c(sum(is.finite(co$Belisario)), sum(is.finite(vel$Belisario)),
             sum(is.finite(dir$Belisario)), sum(is.finite(pm25$UDA)))
)
print(summary, row.names = FALSE)
message("Figures rendered with openair ", packageVersion("openair"), ".")
