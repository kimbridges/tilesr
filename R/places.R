## ---- Places and frames ----------------------------------------------------------

#' A UTM coordinate system for a place
#'
#' Picks the UTM zone (north or south) at the center of `x`, so that distances
#' and areas can be measured in meters. Tiles, surfaces and densities all need
#' a projected coordinate system.
#'
#' @param x An `sf` or `sfc` object, or a `bbox`, in any coordinate system.
#' @return An `sf::crs` object.
#' @examples
#' v <- sf::st_as_sf(phutai_villages, coords = c("lon", "lat"), crs = 4326)
#' utm_crs(v)
#' @export
utm_crs <- function(x) {
  if (inherits(x, "bbox")) x <- sf::st_as_sfc(x)
  b <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(x)), 4326))
  lon <- (b[["xmin"]] + b[["xmax"]]) / 2
  lat <- (b[["ymin"]] + b[["ymax"]]) / 2
  zone <- floor((lon + 180) / 6) + 1
  sf::st_crs((if (lat >= 0) 32600 else 32700) + zone)
}

## stop unless x is projected (meters)
check_projected <- function(x, what = "points") {
  if (is.na(sf::st_crs(x))) stop("`", what, "` has no coordinate reference.", call. = FALSE)
  if (sf::st_is_longlat(x)) {
    stop("`", what, "` uses longitude and latitude. Transform it first, for example ",
         "with sf::st_transform(x, utm_crs(x)).", call. = FALSE)
  }
  invisible(TRUE)
}

#' The study area around a set of points
#'
#' The convex hull of the points, widened by `buffer`. Tiles and surfaces need
#' an edge; this is the simplest honest one, since it reaches only a set
#' distance beyond the outermost points.
#'
#' @param points An `sf` object of points, projected (meters).
#' @param buffer Distance in meters added around the hull.
#' @return An `sfc` polygon.
#' @examples
#' v <- sf::st_as_sf(phutai_villages, coords = c("lon", "lat"), crs = 4326)
#' v <- sf::st_transform(v, utm_crs(v))
#' study_hull(v, 2500)
#' @export
study_hull <- function(points, buffer = 0) {
  check_projected(points)
  sf::st_buffer(sf::st_convex_hull(sf::st_union(sf::st_geometry(points))), buffer)
}
