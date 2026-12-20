## ---- Figure: one set of points drawn four ways --------------------------------------

#' Figure: one set of points as a point, tile, choropleth and isopleth map
#'
#' Draws the same values at points four ways, the four kinds of map in the
#' document: (a) the points themselves, (b) a tile around each point,
#' (c) the points summarized within areas drawn beforehand, and (d) a surface
#' interpolated between the points. All four panels share one set of value
#' classes and one legend, so they can be compared directly.
#'
#' Works for any points with a numeric value: villages and plant knowledge,
#' rain gauges and rainfall, wells and water depth. Without `areas`, the
#' choropleth uses a hexagon grid laid over the study area.
#'
#' @param points An `sf` object of points with a numeric column `value`. If
#'   it uses longitude and latitude it is transformed with [utm_crs()].
#' @param value Name of the numeric column to map.
#' @param areas Optional `sf` polygons for the choropleth (e.g. from
#'   [get_admin_areas()]). Default: a hexagon grid of about `hex_cells` cells.
#' @param area_label Optional name of a column of `areas` used to label the
#'   areas that hold points.
#' @param dem Optional elevation grid (e.g. from [get_dem()]) shaded under every panel.
#' @param breaks Inner class limits; see [value_classes()].
#' @param palette Colors, one per class. Default: a yellow-green ramp.
#' @param value_title Legend title.
#' @param noun Singular and plural words for the points, used in panel titles.
#' @param point_label Optional column of `points` used to label panel a
#'   (needs the package 'ggrepel').
#' @param buffer Distance in meters the study area reaches beyond the outer
#'   points; the view reaches twice as far.
#' @param cell,power Cell size (m) and inverse-distance power for panel d;
#'   see [interpolate_surface()].
#' @param hex_cells Approximate number of hexagons when `areas` is `NULL`.
#' @param exaggeration Vertical exaggeration for the shading; see [hillshade()].
#' @param title,caption Figure title and caption. Default caption: how the
#'   panels were made.
#' @return A patchwork object; print it, or save it with [ggplot2::ggsave()].
#' @examples
#' v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
#' fig_points_four_ways(v, "plants", breaks = c(100, 150, 200, 300),
#'                      value_title = "Plants named", noun = c("village", "villages"))
#' @export
fig_points_four_ways <- function(points, value, areas = NULL, area_label = NULL, dem = NULL,
                                 breaks = NULL, palette = NULL, value_title = value,
                                 noun = c("point", "points"), point_label = NULL,
                                 buffer = 2500, cell = 200, power = 2, hex_cells = 12,
                                 exaggeration = 3, title = NULL, caption = NULL) {
  if (isTRUE(sf::st_is_longlat(points))) points <- sf::st_transform(points, utm_crs(points))
  crs <- sf::st_crs(points)
  v <- sf::st_drop_geometry(points)[[value]]
  if (is.null(v)) stop("No column '", value, "' in `points`.", call. = FALSE)
  cls <- value_classes(v, breaks)
  breaks <- attr(cls, "breaks")
  labs <- levels(cls)
  if (is.null(palette)) palette <- grDevices::hcl.colors(length(labs), "YlGn", rev = TRUE)
  if (length(palette) != length(labs)) stop("`palette` needs ", length(labs), " colors.", call. = FALSE)
  pal <- stats::setNames(palette, labs)
  points$cls <- cls
  xy <- sf::st_coordinates(points)
  points$X <- xy[, 1]
  points$Y <- xy[, 2]
  hull <- study_hull(points, buffer)
  view <- sf::st_bbox(sf::st_buffer(hull, buffer))

  ## the shared pieces
  cs <- coord_sf(crs = crs, datum = NA, expand = FALSE, xlim = view[c(1, 3)], ylim = view[c(2, 4)])
  ## one legend for the classes (shown with the tiles); the other panels use the same scale without it
  fill_classes <- function(show = FALSE) {
    scale_fill_manual(values = pal, limits = labs, drop = FALSE, name = value_title,
                      na.value = NA, na.translate = FALSE, guide = if (show) "legend" else "none")
  }
  base <- list()
  if (!is.null(dem)) {
    if (!terra::same.crs(dem, crs$wkt)) dem <- terra::project(dem, crs$wkt, method = "bilinear")
    hs <- hillshade(terra::crop(dem, terra::ext(view[c(1, 3, 2, 4)])), exaggeration = exaggeration)
    ## drawn as an RGB image (grey 25% to white), so it uses no fill scale of its own
    g <- (0.25 + 0.75 * hs) * 255
    base <- list(tidyterra::geom_spatraster_rgb(data = c(g, g, g), maxcell = 3e6))
  }
  th <- theme_void(base_size = 8) +
    theme(plot.title = element_text(size = 8.5, face = "bold"),
          plot.subtitle = element_text(size = 7, colour = "grey30"),
          plot.tag = element_text(face = "bold", size = 9),
          legend.key.size = grid::unit(3, "mm"), legend.text = element_text(size = 6.5),
          legend.title = element_text(size = 7),
          panel.background = element_rect(fill = if (is.null(dem)) "grey96" else NA, colour = NA))
  dots <- geom_point(data = sf::st_drop_geometry(points), aes(X, Y), size = 0.6)

  ## a: points
  pa <- ggplot() + base +
    geom_sf(data = points, aes(size = .data[[value]], fill = cls), shape = 21, colour = "white", alpha = 0.9) +
    scale_size_area(max_size = 7, name = paste0(value_title, "\n(circle area)"),
                    guide = guide_legend(override.aes = list(fill = "grey55", colour = "white"))) + fill_classes()
  if (!is.null(point_label) && requireNamespace("ggrepel", quietly = TRUE)) {
    pa <- pa + ggrepel::geom_text_repel(data = points, aes(X, Y, label = .data[[point_label]]), size = 1.9,
                                        colour = "grey10", min.segment.length = 0, segment.size = 0.2,
                                        box.padding = 0.25, max.overlaps = 50, seed = 4)
  }
  pa <- pa + cs + th +
    labs(tag = "a", title = "Points",
         subtitle = sprintf("Each %s where it was measured (%d %s);\nnothing fills the space between them", noun[1], nrow(points), noun[2]))

  ## b: tiles
  tiles <- tessellr::tile_points(points[, c(value, "cls")], frame = view, clip = hull)
  pb <- ggplot() + base +
    geom_sf(data = tiles, aes(fill = cls), alpha = 0.7, colour = "white", linewidth = 0.3) + fill_classes(TRUE) +
    dots + cs + th +
    labs(tag = "b", title = "Tiles",
         subtitle = sprintf("Each %s extended halfway to its neighbors;\nVoronoi tiles kept within %s km of the outer %s",
                            noun[1], format(buffer / 1000), noun[2]))

  ## c: choropleth
  if (is.null(areas)) {
    side <- sqrt(as.numeric(sf::st_area(hull)) / hex_cells)
    areas <- sf::st_sf(geometry = sf::st_make_grid(hull, cellsize = side, square = FALSE))
    sub_c <- sprintf("The %s averaged within hexagons\ndrawn before the data", noun[2])
  } else {
    areas <- sf::st_transform(areas, crs)
    sub_c <- sprintf("The %s averaged within areas drawn beforehand;\nareas without %s left empty", noun[2], noun[2])
  }
  ar <- summarise_in_areas(points, areas, value)
  ar$cls <- cut(ar$stat, c(-Inf, breaks, Inf), labels = labs, right = FALSE)
  pc <- ggplot() + base +
    geom_sf(data = ar, aes(fill = cls), alpha = 0.7, colour = "grey15", linewidth = 0.35) + fill_classes() + dots
  if (!is.null(area_label)) {
    lab <- suppressWarnings(sf::st_intersection(ar[ar$n > 0, ], sf::st_as_sfc(view)))
    lab <- suppressWarnings(sf::st_point_on_surface(lab))
    lxy <- sf::st_coordinates(lab)
    lab$X <- lxy[, 1]
    lab$Y <- lxy[, 2]
    lab$txt <- sprintf("%s\n%s (%d %s)", lab[[area_label]], format(round(lab$stat), big.mark = ","),
                       lab$n, ifelse(lab$n == 1, noun[1], noun[2]))
    pc <- pc + geom_label(data = lab, aes(X, Y, label = txt), size = 2, label.size = 0,
                          fill = grDevices::adjustcolor("white", 0.8), lineheight = 0.9)
  }
  pc <- pc + cs + th +
    labs(tag = "c", title = "Choropleth", subtitle = sub_c)

  ## d: isopleth
  s <- interpolate_surface(points, value, cell = cell, power = power, mask = hull)
  sc <- terra::classify(s, cbind(c(-Inf, breaks), c(breaks, Inf), seq_along(labs)), right = FALSE)
  terra::set.cats(sc, layer = 1, value = data.frame(id = seq_along(labs), cls = labs))
  pd <- ggplot() + base +
    tidyterra::geom_spatraster(data = sc, alpha = 0.7, maxcell = 1e6) + fill_classes() +
    tidyterra::geom_spatraster_contour(data = s, breaks = breaks, colour = "grey20", linewidth = 0.25) +
    dots + cs + th +
    labs(tag = "d", title = "Isopleth",
         subtitle = sprintf("A surface interpolated between the %s (inverse\ndistance, power %g); bull's-eyes ring single %s",
                            noun[2], power, noun[2]))

  if (is.null(caption)) {
    caption <- sprintf("%d %s. Tiles and surface kept within %s km of the outer %s; surface on %g m cells.%s Made with the R package tilesr.",
                       nrow(points), noun[2], format(buffer / 1000), noun[2], cell,
                       if (!is.null(dem)) sprintf(" Hill shading: light from the northwest, relief %gx.", exaggeration) else "")
  }
  patchwork::wrap_plots(pa, pb, pc, pd, ncol = 2) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(title = title, caption = caption,
                               theme = theme(plot.title = element_text(size = 9, face = "bold"),
                                             plot.caption = element_text(size = 6, hjust = 0, colour = "grey35")))
}
