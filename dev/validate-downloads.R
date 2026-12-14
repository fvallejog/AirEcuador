# Explicit live checks of the installed package. Excluded from the R package.
library(AirEcuador)

directorio <- Sys.getenv("AIRECUADOR_VALIDATION_DIR", tempfile("AirEcuador-live-"))
dir.create(directorio, recursive = TRUE, showWarnings = FALSE)
resultados <- list()

comprobar <- function(nombre, lector, ..., columnas = NULL) {
  mensajes <- character()
  inicio <- Sys.time()
  datos <- withCallingHandlers(
    tryCatch(lector(...), error = function(e) {
      mensajes <<- c(mensajes, conditionMessage(e))
      NULL
    }),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  if (is.null(datos)) datos <- data.frame()
  variables <- setdiff(names(datos), c("date", "estacion"))
  validos <- vapply(datos[variables], function(x) sum(is.finite(x)), integer(1))
  estado <- nrow(datos) > 0L && length(validos) > 0L && any(validos > 0L)
  if (!is.null(columnas)) {
    estado <- estado && all(columnas %in% names(validos)) &&
      all(validos[columnas] > 0L)
  }
  if (estado) {
    control <- attr(datos, "control_calidad")
    estado <- inherits(datos$date, "POSIXct") && !anyNA(datos$date) &&
      !anyDuplicated(datos$date) && is.data.frame(control) &&
      all(control$n_validos >= 0L)
  }
  fila <- data.frame(
    prueba = nombre, correcto = estado, filas = nrow(datos),
    validos = sum(validos),
    por_columna = paste(paste(names(validos), validos, sep = "="), collapse = ", "),
    unidades = paste(paste(names(attr(datos, "unidades")), attr(datos, "unidades"),
                            sep = "="), collapse = ", "),
    segundos = round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1),
    mensajes = paste(mensajes, collapse = " | "),
    stringsAsFactors = FALSE
  )
  resultados[[length(resultados) + 1L]] <<- fila
  print(fila, row.names = FALSE)
  utils::write.csv(do.call(rbind, resultados),
                   file.path(directorio, "descargas.csv"), row.names = FALSE)
  saveRDS(datos, file.path(directorio, paste0(nombre, ".rds")))
  invisible(datos)
}

for (variable in c("CO", "NO2", "O3", "PM10", "PM2.5", "SO2",
                    "LLU", "DIR", "HUM", "IUV", "PRE", "RS", "TMP", "VEL")) {
  comprobar(paste0("Quito-", variable), extraer_Quito_variable, variable,
             "2024-01-01", "2024-01-02", tz = "America/Guayaquil")
}

for (variable in c("CO", "NO2", "O3", "PM2.5", "SO2")) {
  comprobar(paste0("UDA-", variable), extraer_Cuenca_variable, variable,
             "2025-01-01", "2025-01-07", columnas = "UDA")
}

comprobar("CAIRE-PM25", extraer_Cuenca_variable, "PM2.5",
           "2026-11-04", "2026-11-10", fuente = "CAIRE", columnas = c("MUN", "CCA"))
comprobar("CAIRE-EIE", extraer_Cuenca_estacion, "EIE",
           "2026-11-04", "2026-11-10", columnas = c("CO", "SO2"))
comprobar("CAIRE-meteo-MUN", extraer_Cuenca_estacion, "MUN",
           "2026-11-04", "2026-11-10", tipo = "meteo",
           columnas = c("RS", "LLU", "VEL", "DIR"))

resumen <- do.call(rbind, resultados)
cat("\nResultados de las descargas reales\n")
print(resumen, row.names = FALSE)
if (!all(resumen$correcto)) {
  stop("Hay descargas pendientes de resolver. Revisa descargas.csv.", call. = FALSE)
}
