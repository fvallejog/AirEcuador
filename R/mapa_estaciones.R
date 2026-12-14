#' Display monitoring station locations for a city
#'
#' Reference locations of monitoring stations in Quito or Cuenca are displayed.
#' Calling the function without arguments retains the Quito map.
#' The optional package 'leaflet' is required for rendering.
#'
#' @param ciudad A single city name: `"Quito"` (the default) or `"Cuenca"`.
#'   Case and surrounding whitespace are ignored.
#' @details The nine Quito locations are retained from AirEcuador 0.2.0.
#'   Cuenca shows the IERSE/UDA station. Its reference location comes from
#'   the geographic metadata of the IERSE air-quality portal. The popup
#'   identifies the provider and coordinate source.
#' @references IERSE/UDA air-quality portal
#'   <https://ierse.uazuay.edu.ec/aire/>.
#' @return A `leaflet` HTML widget. Map tiles are downloaded by the browser
#'   when the widget is displayed.
#' @examples
#' if (requireNamespace("leaflet", quietly = TRUE)) {
#'   quito <- mapa_estaciones()
#'   cuenca <- mapa_estaciones(ciudad = "Cuenca")
#' }
#' @export
mapa_estaciones <- function(ciudad = "Quito") {
  estaciones <- .estaciones_mapa(ciudad)
  if (!requireNamespace("leaflet", quietly = TRUE)) {
    stop("The optional package 'leaflet' must be installed to display the map.",
         call. = FALSE)
  }
  nota <- rep("Ubicaciones heredadas del paquete; operacion actual sin verificar.",
               nrow(estaciones))
  es_uda <- estaciones$codigo == "UDA"
  if (any(es_uda)) {
    nota[es_uda] <- paste0(
      "Ubicacion de referencia: metadatos geograficos del portal IERSE.",
      "<br>Posicion exacta del instrumento sin verificar.",
      "<br>Descarga implementada mediante las funciones Cuenca (UDA).",
      "<br><a href=\"", estaciones$fuente_coordenadas[es_uda],
      "\" target=\"_blank\" rel=\"noopener noreferrer\">Portal IERSE/UDA</a>")
  }
  mapa <- leaflet::leaflet(data = estaciones)
  mapa <- leaflet::addProviderTiles(mapa, "OpenTopoMap")
  mapa <- leaflet::addCircleMarkers(
    mapa, lng = estaciones$longitud, lat = estaciones$latitud,
    popup = paste0("<b>", estaciones$nombre, " (", estaciones$codigo,
                   ")</b><br>", estaciones$ciudad, "<br>Red: ",
                   estaciones$red, "<br>", nota),
    label = estaciones$nombre,
    labelOptions = leaflet::labelOptions(permanent = FALSE, textsize = "12px",
                                         direction = "auto"),
    color = ifelse(estaciones$descarga_implementada, "green", "#b35c00"),
    radius = 8, stroke = TRUE, fillOpacity = 0.8)
  if (estaciones$ciudad[1L] == "Quito") {
    return(leaflet::setView(mapa, lng = -78.5, lat = -0.2, zoom = 11))
  }
  leaflet::fitBounds(
    mapa, lng1 = min(estaciones$longitud) - 0.008,
    lat1 = min(estaciones$latitud) - 0.008,
    lng2 = max(estaciones$longitud) + 0.008,
    lat2 = max(estaciones$latitud) + 0.008)
}

.catalogo_estaciones_mapa <- function() {
  quito <- data.frame(
    ciudad = "Quito", red = "Secretaria de Ambiente - Quito",
    codigo = c("BELISARIO", "CARAPUNGO", "CENTRO", "COTOCOLLAO", "EL_CAMAL",
                "GUAMANI", "LOS_CHILLOS", "TUMBACO", "SAN_ANTONIO"),
    nombre = c("BELISARIO", "CARAPUNGO", "CENTRO", "COTOCOLLAO", "EL_CAMAL",
                "GUAMANI", "LOS_CHILLOS", "TUMBACO", "SAN_ANTONIO"),
    longitud = c(-78.495986, -78.449809, -78.514005, -78.497222, -78.510000,
                  -78.553416, -78.455248, -78.403253, -78.448001),
    latitud = c(-0.184719, -0.095472, -0.221393, -0.107777, -0.250000,
                 -0.333949, -0.297062, -0.214933, -0.009222),
    anio_coordenadas = NA_integer_, fuente_coordenadas = NA_character_,
    descarga_implementada = TRUE,
    stringsAsFactors = FALSE
  )
  uda <- data.frame(
    ciudad = "Cuenca", red = "IERSE - Universidad del Azuay",
    codigo = "UDA", nombre = "Universidad del Azuay",
    longitud = -79.0005447, latitud = -2.9190715,
    anio_coordenadas = NA_integer_,
    fuente_coordenadas = "https://ierse.uazuay.edu.ec/aire/",
    descarga_implementada = TRUE, stringsAsFactors = FALSE)
  rbind(quito, uda)
}

.estaciones_mapa <- function(ciudad = "Quito") {
  catalogo <- .catalogo_estaciones_mapa()
  ciudades <- unique(catalogo$ciudad)
  error <- paste0("ciudad must be one of: ", paste(ciudades, collapse = ", "),
                  ".")
  if (!is.character(ciudad) || length(ciudad) != 1L || is.na(ciudad)) {
    stop(error, call. = FALSE)
  }
  indice <- match(tolower(trimws(ciudad)), tolower(ciudades))
  if (is.na(indice)) stop(error, call. = FALSE)
  salida <- catalogo[catalogo$ciudad == ciudades[indice], , drop = FALSE]
  rownames(salida) <- NULL
  salida
}
