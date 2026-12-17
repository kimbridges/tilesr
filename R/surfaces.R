## ---- Surfaces ---------------------------------------------------------------------

#' Hill shading from an elevation grid
#'
#' Shades each cell by how squarely it faces the light. Light from a single
#' direction leaves slopes facing away from it black, so by default four
#' directions are blended, weighted toward the northwest (the cartographer's
#' convention: light from the upper left reads as relief, from the lower
#' right it can read as inside out).
#'
#' Gentle terrain barely shades at its true relief. `exaggeration` multiplies
#' the heights before slopes are computed; it changes only the shading, not
#' the elevations. Say how much you used.
#'
#' @param dem A `terra::SpatRaster` of elevation, projected (meters).
#' @param azimuths Directions the light comes from, in degrees clockwise from north.
#' @param weights Weight of each direction; rescaled to sum to 1.
#' @param altitude Height of the light above the horizon, in degrees.
#' @param exaggeration Vertical exaggeration applied before shading.
#' @param stretch Lower and upper quantiles mapped to black and white, for contrast.
#' @param gamma Power applied after stretching; above 1 darkens the mid-tones.
#' @param limits Optional raw shade values mapped to black and white, in place
#'   of `stretch`: pass `attr(other, "limits")` to give two shadings the same
#'   contrast, so they compare fairly.
#' @return A `terra::SpatRaster` with values from 0 (dark) to 1 (light); the
#'   raw values mapped to black and white are in `attr(, "limits")`.
#' @examples
#' dem <- terra::rast(volcano, extent = terra::ext(0, 610, 0, 870), crs = "EPSG:32605")
#' hs <- hillshade(dem, exaggeration = 2)
#' terra::plot(hs, col = grey.colors(100), legend = FALSE)
#' @export
hillshade <- function(dem, azimuths = c(225, 270, 315, 360), weights = c(0.15, 0.25, 0.45, 0.15),
                      altitude = 45, exaggeration = 1, stretch = c(0.01, 0.995), gamma = 1, limits = NULL) {
  if (length(azimuths) != length(weights)) stop("`azimuths` and `weights` must have the same length.", call. = FALSE)
  if (terra::is.lonlat(dem)) stop("`dem` uses longitude and latitude; project it first.", call. = FALSE)
  weights <- weights / sum(weights)
  z <- dem * exaggeration
  sl <- terra::terrain(z, "slope", unit = "radians")
  as <- terra::terrain(z, "aspect", unit = "radians")
  hs <- Reduce(`+`, Map(function(a, w) w * terra::shade(sl, as, angle = altitude, direction = a), azimuths, weights))
  if (is.null(limits)) {
    q <- terra::global(hs, stats::quantile, probs = stretch, na.rm = TRUE)
    limits <- c(q[[1]], q[[2]])
  }
  hs <- terra::clamp((hs - limits[1]) / (limits[2] - limits[1]), 0, 1)
  if (gamma != 1) hs <- hs^gamma
  names(hs) <- "shade"
  attr(hs, "limits") <- limits
  hs
}

#' Spread values at points into a surface
#'
#' An isopleth map's surface: a value estimated everywhere between the points.
#' The surface is kept inside `mask`, so it does not claim values far from any
#' point. Two methods:
#' \describe{
#'   \item{`"idw"`}{Inverse-distance weighting: nearer points count more. It
#'     passes exactly through every point, so a point unlike its neighbors
#'     becomes a "bull's-eye" ring. Raising `power` sharpens the rings.}
#'   \item{`"loess"`}{A smooth local regression on the coordinates. It does not
#'     pass through the points; it shows the broad trend, with no bull's-eyes.
#'     `span` sets how much of the data each local fit uses.}
#' }
#'
#' @param points An `sf` object of points, projected (meters).
#' @param value Name of the numeric column to spread.
#' @param cell Cell size of the surface, in meters.
#' @param power Inverse-distance power (method `"idw"`).
#' @param method `"idw"` or `"loess"`.
#' @param span Smoothing span (method `"loess"`), between 0 and 1 or more.
#' @param mask Polygon (`sf` or `sfc`) the surface is kept inside. Default:
#'   [study_hull()] of the points widened by `buffer`.
#' @param buffer Used only when `mask` is `NULL`.
#' @return A `terra::SpatRaster` named after `value`.
#' @examples
#' v <- sf::st_as_sf(phutai_villages, coords = c("lon", "lat"), crs = 4326)
#' v <- sf::st_transform(v, utm_crs(v))
#' s <- interpolate_surface(v, "plants", cell = 250, buffer = 2500)
#' terra::plot(s)
#' @export
interpolate_surface <- function(points, value, cell = 200, power = 2, mask = NULL, buffer = 0,
                                method = c("idw", "loess"), span = 0.75) {
  method <- match.arg(method)
  check_projected(points)
  if (!value %in% names(points)) stop("No column '", value, "' in `points`.", call. = FALSE)
  if (is.null(mask)) mask <- study_hull(points, buffer)
  mask <- sf::st_transform(sf::st_geometry(mask), sf::st_crs(points))
  g <- terra::rast(terra::ext(terra::vect(mask)), resolution = cell, crs = sf::st_crs(points)$wkt)
  gd <- as.data.frame(terra::xyFromCell(g, seq_len(terra::ncell(g))))
  names(gd) <- c("X", "Y")
  xy <- sf::st_coordinates(points)
  d <- data.frame(X = xy[, 1], Y = xy[, 2], v = sf::st_drop_geometry(points)[[value]])
  d <- d[!is.na(d$v), ]
  if (method == "idw") {
    est <- gstat::idw(v ~ 1, locations = ~ X + Y, data = d, newdata = gd, idp = power, debug.level = 0)$var1.pred
  } else {
    fit <- stats::loess(v ~ X + Y, data = d, span = span, degree = 2,
                        control = stats::loess.control(surface = "direct"))
    est <- as.numeric(stats::predict(fit, gd))
  }
  terra::values(g) <- est
  g <- terra::mask(g, terra::vect(mask))
  names(g) <- value
  g
}
