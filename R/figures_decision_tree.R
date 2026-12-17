## ---- Figure: choosing a map (chapter 9) ----------------------------------------------

#' Invented items to count in tiles
#'
#' Items located independently of the schematic points (most of them
#' clustered toward the north-west, the rest scattered), for showing tiles
#' used as containers.
#'
#' @param n_clustered,n_scattered Numbers of clustered and scattered items.
#' @inheritParams schematic_points
#' @return An `sf` object of points.
#' @export
schematic_items <- function(n_clustered = 40, n_scattered = 20, size = 1000, seed = 12) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  d <- data.frame(x = c(stats::rbeta(n_clustered, 2, 5), stats::runif(n_scattered)),
                  y = c(stats::rbeta(n_clustered, 5, 2), stats::runif(n_scattered))) * size
  sf::st_as_sf(d, coords = c("x", "y"), crs = 32605)
}

## small schematic maps used as a key in the decision tree
schematic_thumbnails <- function(category_colors, value_colors) {
  pts <- schematic_points(); fr <- schematic_frame(); ds <- schematic_districts(); items <- schematic_items()
  tiles <- tessellr::tile_points(pts[, "category"], frame = fr)
  tiles$count <- lengths(sf::st_intersects(tiles, items))
  ar <- summarise_in_areas(pts, ds, "value")
  s <- interpolate_surface(pts, "value", cell = 1000 / 160, mask = fr, method = "loess", span = 0.9)
  gr <- as.data.frame(s, xy = TRUE, na.rm = TRUE); names(gr) <- c("x", "y", "z")
  brk <- pretty(range(gr$z), 6)
  frame <- geom_sf(data = fr, fill = NA, colour = "grey55", linewidth = 0.3)
  co <- coord_sf(xlim = c(0, 1000), ylim = c(0, 1000), expand = FALSE, datum = NA)
  th <- theme_void() + theme(legend.position = "none", plot.margin = margin(1, 1, 1, 1))
  dot <- function(fill, size) geom_sf(data = pts, shape = 21, fill = fill, colour = "grey15", size = size, stroke = 0.3)
  cs <- scale_fill_manual(values = category_colors)
  list(
    point = ggplot() + frame + geom_sf(data = pts, aes(fill = .data$category), shape = 21, colour = "grey15", size = 2.2, stroke = 0.3) + cs + co + th,
    choro = ggplot() + geom_sf(data = ar, aes(fill = .data$stat), colour = "grey35", linewidth = 0.35) +
      scale_fill_gradientn(colours = value_colors, limits = range(brk)) + dot("white", 1.1) + frame + co + th,
    iso = ggplot() + geom_contour_filled(data = gr, aes(.data$x, .data$y, z = .data$z), breaks = brk) +
      scale_fill_manual(values = grDevices::colorRampPalette(value_colors)(length(brk) - 1), drop = FALSE) +
      geom_contour(data = gr, aes(.data$x, .data$y, z = .data$z), breaks = brk, colour = "grey40", linewidth = 0.2) +
      dot("white", 1.1) + frame + co + th,
    tile = ggplot() + geom_sf(data = tiles, aes(fill = .data$category), colour = "white", linewidth = 0.35, alpha = 0.85) + cs +
      geom_sf(data = pts, aes(fill = .data$category), shape = 21, colour = "grey15", size = 1.4, stroke = 0.3) + frame + co + th,
    cont = ggplot() + geom_sf(data = tiles, aes(fill = .data$count), colour = "grey45", linewidth = 0.3) +
      scale_fill_gradient(low = "#F4F8FB", high = "#5B8DB8") +
      geom_sf(data = items, shape = 4, size = 0.7, stroke = 0.35, colour = "grey15") + frame + co + th)
}

#' Figure: choosing a map, a decision tree
#'
#' The document's guide to choosing among the four kinds of map (and tiles
#' used as containers), as a sequence of yes-or-no questions, with a small
#' schematic map beside each answer as a key. The questions and chapter
#' numbers are those of *The Missing Maps*; the key maps come from
#' [schematic_points()].
#'
#' @param category_colors,value_colors Colors for the key maps.
#' @return A ggplot object; save it at about 6.4 by 8.9 inches.
#' @examples
#' \donttest{
#' fig_decision_tree()
#' }
#' @export
fig_decision_tree <- function(category_colors = c(A = "#1D9E75", B = "#EF9F27", C = "#7F77DD"),
                              value_colors = c("#FFF3C4", "#FCD27A", "#F5A04A", "#E0662A", "#B23A1C")) {
  thumbs <- lapply(schematic_thumbnails(category_colors, value_colors), ggplotGrob)
  qc <- c(fill = "#EEEDFE", line = "#534AB7", text = "#3C3489", sub = "#534AB7")
  lc <- c(fill = "#E1F5EE", line = "#0F6E56", text = "#085041", sub = "#0F6E56")
  gc <- c(fill = "#F1F1F1", line = "#878787", text = "#2C2C2C", sub = "#5E5E5E")
  box <- function(x0, x1, y0, y1, col, title, sub, tx = (x0 + x1) / 2, hj = 0.5) list(
    annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = col["fill"], colour = col["line"], linewidth = 0.35),
    annotate("text", x = tx, y = (y0 + y1) / 2 + 1.9, label = title, colour = col["text"], fontface = "bold", size = 3.15, hjust = hj, lineheight = 0.95),
    annotate("text", x = tx, y = (y0 + y1) / 2 - 2.0, label = sub, colour = col["sub"], size = 2.65, hjust = hj, lineheight = 0.95))
  leaf <- function(x0, x1, y0, y1, key, title, sub) {
    s <- (y1 - y0) - 2.4
    list(annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = lc["fill"], colour = lc["line"], linewidth = 0.35),
         annotation_custom(thumbs[[key]], xmin = x0 + 1.2, xmax = x0 + 1.2 + s, ymin = y0 + 1.2, ymax = y1 - 1.2),
         annotate("text", x = x0 + s + 3.4, y = (y0 + y1) / 2 + 2.3, label = title, colour = lc["text"], fontface = "bold", size = 3.15, hjust = 0),
         annotate("text", x = x0 + s + 3.4, y = (y0 + y1) / 2 - 2.6, label = sub, colour = lc["sub"], size = 2.65, hjust = 0, lineheight = 0.95))
  }
  arr <- function(x0, y0, x1, y1) annotate("segment", x = x0, y = y0, xend = x1, yend = y1, colour = "grey35", linewidth = 0.35,
                                           arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "open"))
  lab <- function(x, y, t) annotate("text", x = x, y = y, label = t, size = 2.6, colour = "grey30")
  QX <- c(3, 47); LX <- c(53, 97); qm <- mean(QX)
  ggplot() + coord_fixed(xlim = c(0, 100), ylim = c(0, 132), expand = FALSE) + theme_void() +
    box(QX[1], QX[2], 120, 128, gc, "You have points", "each with a value or a category") + arr(qm, 120, qm, 112.6) +
    box(QX[1], QX[2], 104, 112, qc, "Show only where things are?", "no filling between the points") +
    arr(QX[2], 108, LX[1] - 0.6, 108) + lab(50, 110, "yes") +
    leaf(LX[1], LX[2], 100, 116, "point", "Point map", "dots where things were\nfound  (ch. 2)") +
    arr(qm, 104, qm, 94.6) + lab(qm + 2.2, 99, "no") +
    box(QX[1], QX[2], 86, 94, qc, "Areas that already matter?", "counties, zones, tracts, a grid") +
    arr(QX[2], 90, LX[1] - 0.6, 90) + lab(50, 92, "yes") +
    leaf(LX[1], LX[2], 82, 98, "choro", "Choropleth", "fills areas drawn first;\nchoose a denominator  (ch. 5)") +
    arr(qm, 86, qm, 76.6) + lab(qm + 2.2, 81, "no") +
    box(QX[1], QX[2], 68, 76, qc, "Smooth across the gaps?", "temperature, travel time") +
    arr(QX[2], 72, LX[1] - 0.6, 72) + lab(50, 74, "yes") +
    leaf(LX[1], LX[2], 64, 80, "iso", "Isopleth", "values spread to a surface;\nadd relief  (ch. 6, 7)") +
    arr(qm, 68, qm, 62.6) + lab(qm + 2.2, 65.3, "no") +
    leaf(QX[1], QX[2], 46, 62, "tile", "Tile map", "each point claims the area\nnearest to it  (ch. 3)") +
    arr(qm, 46, qm, 40.6) +
    box(QX[1], QX[2], 32, 40, qc, "Count other things inside?", "items located independently") +
    arr(QX[2], 36, LX[1] - 0.6, 36) + lab(50, 38, "yes") +
    leaf(LX[1], LX[2], 28, 44, "cont", "Tiles as containers", "count what falls in each\ntile  (ch. 4)") +
    box(3, 97, 14.5, 23.5, gc, "Mapping a large part of the globe?  Choose the projection  (ch. 8)",
        "Every flat map gives something up. Keep true what matters: area, shape, distance, or a route.") +
    box(3, 97, 3, 12, gc, "Cautions before you trust the map  (Part III)",
        "An expert map to check against?  (ch. 10)     A category that changes gradually?  (ch. 11)") +
    labs(title = "Choosing a map: a guide to Parts I and II",
         subtitle = "Start with what you have, points, and answer the questions in order.\nThe small maps are a key: the same 16 points, drawn each way.",
         caption = "Schematic key maps: invented points and districts (tilesr::schematic_points()). Made with the R package tilesr.") +
    theme(plot.title = element_text(size = 11, face = "bold", margin = margin(0, 0, 3, 0)),
          plot.subtitle = element_text(size = 7.5, colour = "grey25"),
          plot.caption = element_text(size = 6, colour = "grey40", hjust = 0), plot.margin = margin(8, 8, 6, 8),
          plot.title.position = "plot", plot.caption.position = "plot")
}
