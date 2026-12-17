## ---- Figure: the four kinds of map, with what sets them apart ---------------------------

## the three questions that tell the four kinds apart (chapter 1)
four_kinds_properties <- list(
  point = c("nothing", "none", "what was found at that spot"),
  tile  = c("each point's own area", "the points: halfway between neighbors", "its one point's value or category"),
  choro = c("areas drawn first (counties, zones, a grid)", "outside the data", "a summary of the points inside it"),
  iso   = c("a surface estimated between points", "the values: lines of equal value", "an estimate made from the nearby points"))

#' Figure: the four kinds of map, side by side
#'
#' One set of points drawn as a point map and a tile map (colored by a
#' category) and as a choropleth and an isopleth map (shaded by a value),
#' each with a strip answering the three questions that tell the kinds
#' apart: what fills the gaps, where the boundaries come from, and what a
#' place shows. With no arguments it draws the document's schematic (chapter 1).
#'
#' @param points An `sf` object of points, projected (meters).
#' @param category Name of a categorical column, for the point and tile maps.
#' @param value Name of a numeric column, for the choropleth and isopleth maps.
#' @param areas `sf` polygons for the choropleth (areas drawn before the data).
#' @param frame Polygon (`sf` or `sfc`) bounding the maps; tiles and surface stay inside it.
#' @param surface Method for the isopleth surface; see [interpolate_surface()].
#' @param span,power Settings for the surface method.
#' @param category_colors Named colors, one per category.
#' @param value_colors Colors for the value ramp, low to high.
#' @param strip Draw the property strip under each map.
#' @param title,subtitle,caption Text for the figure.
#' @return A patchwork object.
#' @examples
#' fig_four_kinds()
#' @export
fig_four_kinds <- function(points = schematic_points(), category = "category", value = "value",
                           areas = schematic_districts(), frame = schematic_frame(),
                           surface = c("loess", "idw"), span = 0.9, power = 2,
                           category_colors = NULL,
                           value_colors = c("#FFF3C4", "#FCD27A", "#F5A04A", "#E0662A", "#B23A1C"),
                           strip = TRUE,
                           title = "Only a few kinds of maps: what happens to the points?",
                           subtitle = NULL, caption = NULL) {
  surface <- match.arg(surface)
  check_projected(points)
  frame <- sf::st_transform(sf::st_geometry(frame), sf::st_crs(points))
  areas <- sf::st_transform(areas, sf::st_crs(points))
  cats <- levels(factor(sf::st_drop_geometry(points)[[category]]))
  if (is.null(category_colors)) {
    category_colors <- stats::setNames(grDevices::hcl.colors(max(3, length(cats)), "Dark 3")[seq_along(cats)], cats)
  }
  points$.cat <- factor(sf::st_drop_geometry(points)[[category]], levels = cats)
  bb <- sf::st_bbox(frame)
  side <- max(bb[3] - bb[1], bb[4] - bb[2])

  ## the four layers
  tiles <- tessellr::tile_points(points[, ".cat"], frame = frame)
  ar <- summarise_in_areas(points, areas, value)
  s <- interpolate_surface(points, value, cell = side / 160, power = power, mask = frame,
                           method = surface, span = span)
  gr <- as.data.frame(s, xy = TRUE, na.rm = TRUE)
  names(gr) <- c("x", "y", "z")
  brk <- pretty(range(gr$z), 6)

  fr <- geom_sf(data = frame, fill = NA, colour = "grey45", linewidth = 0.4)
  co <- coord_sf(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], expand = FALSE, datum = NA)
  th <- theme_void(base_size = 8) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold", size = 10.5, hjust = 0, margin = margin(0, 0, 2, 0)),
          plot.subtitle = element_text(size = 7.8, colour = "grey20", hjust = 0, margin = margin(0, 0, 5, 0)),
          plot.margin = margin(4, 10, 2, 10))
  wdot <- geom_sf(data = points, shape = 21, fill = "white", colour = "grey15", size = 1.9, stroke = 0.35)
  cat_scale <- scale_fill_manual(values = category_colors)

  m_point <- ggplot() + fr +
    geom_sf(data = points, aes(fill = .data$.cat), shape = 21, colour = "grey15", size = 3.2, stroke = 0.35) +
    cat_scale + co + th + labs(title = "1  Point map", subtitle = "The points are kept. Nothing fills the gaps.")
  m_tile <- ggplot() +
    geom_sf(data = tiles, aes(fill = .data$.cat), colour = "white", linewidth = 0.6, alpha = 0.85) + cat_scale +
    geom_sf(data = points, aes(fill = .data$.cat), shape = 21, colour = "grey15", size = 2.2, stroke = 0.35) + fr +
    co + th + labs(title = "2  Tile map", subtitle = "The points are extended: each claims the area nearest to it.")
  m_choro <- ggplot() +
    geom_sf(data = ar, aes(fill = .data$stat), colour = "grey25", linewidth = 0.6) +
    scale_fill_gradientn(colours = value_colors, limits = range(brk)) + wdot + fr +
    co + th + labs(title = "3  Choropleth map", subtitle = "The points are poured into areas drawn before the data.")
  m_iso <- ggplot() +
    geom_contour_filled(data = gr, aes(.data$x, .data$y, z = .data$z), breaks = brk) +
    scale_fill_manual(values = grDevices::colorRampPalette(value_colors)(length(brk) - 1), drop = FALSE) +
    geom_contour(data = gr, aes(.data$x, .data$y, z = .data$z), breaks = brk, colour = "grey35", linewidth = 0.25) +
    wdot + fr + co + th +
    labs(title = "4  Isopleth map", subtitle = "The points are spread into a surface between them.")

  cell <- function(m, k) {
    if (!strip) return(m)
    rowlab <- c("Fills the gaps with", "Boundaries come from", "A place shows")
    d <- data.frame(y = 3:1, lab = rowlab, val = four_kinds_properties[[k]])
    st <- ggplot(d) +
      geom_text(aes(0, .data$y, label = .data$lab), hjust = 0, size = 2.55, colour = "grey40", fontface = "bold") +
      geom_text(aes(0.37, .data$y, label = .data$val), hjust = 0, size = 2.55, colour = "grey10") +
      scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
      scale_y_continuous(limits = c(0.5, 3.5), expand = c(0, 0)) +
      theme_void() + theme(plot.margin = margin(2, 10, 8, 10))
    patchwork::wrap_plots(m, st, ncol = 1, heights = c(1, 0.24))
  }
  if (is.null(subtitle)) {
    subtitle <- sprintf("The same %d points, each with a category (dot color in 1 and 2) or a value (shading in 3 and 4), drawn four ways.\nThe kind of map is decided by what is done with the space between the points.", nrow(points))
  }
  if (is.null(caption)) {
    caption <- sprintf("Tile boundaries are Voronoi (halfway) lines; the surface is %s through the %d values;\neach area shows the mean of the points inside it. Made with the R package tilesr.",
                       if (surface == "loess") "a smooth local regression" else "inverse-distance weighting", nrow(points))
  }
  patchwork::wrap_plots(cell(m_point, "point"), cell(m_tile, "tile"), cell(m_choro, "choro"), cell(m_iso, "iso"), ncol = 2) +
    patchwork::plot_annotation(
      title = title, subtitle = subtitle, caption = caption,
      theme = theme(plot.title = element_text(size = 12, face = "bold"),
                    plot.subtitle = element_text(size = 8, colour = "grey25", margin = margin(2, 0, 8, 0)),
                    plot.caption = element_text(size = 6.2, colour = "grey40", hjust = 0),
                    plot.margin = margin(8, 6, 6, 6)))
}
