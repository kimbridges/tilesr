## ---- An isopleth from measured points (chapter 6) ------------------------------------------

#' Figure: a surface interpolated from measured points
#'
#' The second way to make an isopleth: not from a model (as with travel
#' times) but by spreading values measured at points into a surface
#' ([interpolate_surface()]), drawn in stepped classes with contour lines and
#' the points on top, over optional hill shading.
#'
#' @param points An `sf` object of points (projected, or transformed to UTM).
#' @param value Name of the numeric column to interpolate.
#' @param breaks Class breaks for the fill.
#' @param palette Colors, one more than `breaks`.
#' @param limits Range of the fill scale.
#' @param contour_every Spacing of the contour lines.
#' @param dem Optional elevation `SpatRaster` for hill shading.
#' @param exaggeration Vertical exaggeration for the shading.
#' @param buffer The surface is kept within this distance (m) of the outer points;
#'   the view adds as much again.
#' @param cell,power Surface cell size (m) and inverse-distance power.
#' @param value_title Legend title.
#' @param title,subtitle Labels.
#' @return A ggplot object; the surface is in `attr(, "surface")`.
#' @examples
#' v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
#' fig_isopleth(v, "plants", value_title = "Plants named")
#' @export
fig_isopleth <- function(points, value, breaks = c(100, 150, 200, 300), palette = c("#f7fcb9", "#c2e699", "#78c679", "#31a354", "#006837"),
                         limits = NULL, contour_every = 50, dem = NULL, exaggeration = 3, buffer = 2500, cell = 200, power = 2,
                         value_title = value, title = NULL, subtitle = NULL) {
  if (isTRUE(sf::st_is_longlat(points))) points <- sf::st_transform(points, utm_crs(points))
  crs <- sf::st_crs(points)
  hull <- study_hull(points, buffer)
  view <- sf::st_bbox(sf::st_buffer(hull, buffer))
  s <- interpolate_surface(points, value, cell = cell, power = power, mask = hull)
  rng <- range(terra::values(s), na.rm = TRUE)
  if (is.null(limits)) limits <- c(min(0, rng[1]), max(rng[2], utils::tail(breaks, 1) * 1.5))
  levs <- seq(contour_every, floor(rng[2] / contour_every) * contour_every, by = contour_every)
  base <- list()
  if (!is.null(dem)) {
    if (!terra::same.crs(dem, crs$wkt)) dem <- terra::project(dem, crs$wkt, method = "bilinear")
    hs <- hillshade(terra::crop(dem, terra::ext(view[c(1, 3, 2, 4)])), exaggeration = exaggeration)
    g <- (0.25 + 0.75 * hs) * 255
    base <- list(tidyterra::geom_spatraster_rgb(data = c(g, g, g), maxcell = 3e6))
  }
  xy <- sf::st_coordinates(points)
  g <- ggplot() + base +
    tidyterra::geom_spatraster(data = s, alpha = 0.7, maxcell = 1e6) +
    scale_fill_stepsn(colours = palette, breaks = breaks, limits = limits, na.value = NA, name = value_title) +
    tidyterra::geom_spatraster_contour(data = s, breaks = levs, colour = "grey20", linewidth = 0.25) +
    geom_point(data = data.frame(X = xy[, 1], Y = xy[, 2]), aes(.data$X, .data$Y), size = 0.6) +
    coord_sf(crs = crs, datum = NA, expand = FALSE, xlim = view[c(1, 3)], ylim = view[c(2, 4)]) +
    labs(title = title, subtitle = subtitle) +
    theme_void(base_size = 8) +
    theme(plot.title = element_text(size = 8.5, face = "bold"), plot.subtitle = element_text(size = 7, colour = "grey30"),
          legend.key.size = grid::unit(3, "mm"), legend.text = element_text(size = 6.5), legend.title = element_text(size = 7))
  attr(g, "surface") <- s
  g
}
