## ---- Figures: tiles along a line ---------------------------------------------------------

## ratio classes for counts against expectation
ratio_classes <- function(observed, expected) {
  r <- ifelse(observed < 0.5, NA, observed / expected)
  k <- cut(r, c(0, 0.5, 2, 5, Inf), labels = c("< 0.5", "0.5\u20132", "2\u20135", "> 5"), right = FALSE)
  factor(ifelse(is.na(k), "None", as.character(k)), levels = c("None", "< 0.5", "0.5\u20132", "2\u20135", "> 5"))
}

#' Figure: tiles along a line, colored by count against expectation
#'
#' Each stretch of line (shore, river) is drawn in the color of its tile's
#' count divided by the count expected from its length. Tiles with nothing
#' are thin and grey; the tiles with the most are labeled with their counts.
#'
#' @param tiles The result of [tiles_along_line()].
#' @param observed Counts per tile, e.g. from [share_in_tiles()].
#' @param size Size used for the expectation. Default: length of line in each tile.
#' @param context Optional `sf` polygons drawn beneath (states, land).
#' @param n_labels Number of tiles to label, those with the largest counts.
#' @param label_nudge Horizontal shift of the labels, in meters (negative = to the west).
#' @param xlim,ylim Optional map limits, in the tiles' coordinate reference.
#' @param legend Show the legend.
#' @param legend_title Legend title.
#' @param title Panel title.
#' @return A ggplot object.
#' @export
fig_line_tiles <- function(tiles, observed, size = tiles$places_kept$line_km, context = NULL, n_labels = 9,
                           label_nudge = -230000, xlim = NULL, ylim = NULL, legend = TRUE,
                           legend_title = "Count \u00f7 expected\n(line length)", title = NULL) {
  crs <- tiles$network$crs
  ex <- size / sum(size) * sum(observed)
  s <- tiles$segments
  s$cls <- ratio_classes(observed, ex)[s$owner]
  pal <- c("None" = "grey80", "< 0.5" = "#92c5de", "0.5\u20132" = "#fddbc7", "2\u20135" = "#ef8a62", "> 5" = "#b2182b")
  pk <- tiles$places_kept
  L <- data.frame(name = pk$tile_name, obs = observed, x = tiles$network$nodes$x[pk$node], y = tiles$network$nodes$y[pk$node])
  L <- L[order(L$obs, decreasing = TRUE), ][seq_len(min(n_labels, nrow(L))), ]
  L$lab <- sprintf("%s (%d)", L$name, round(L$obs))
  bb <- sf::st_bbox(s)
  if (is.null(xlim)) xlim <- c(bb[[1]] + min(0, label_nudge * 1.4), bb[[3]])
  if (is.null(ylim)) ylim <- bb[c(2, 4)]
  g <- ggplot()
  if (!is.null(context)) g <- g + geom_sf(data = sf::st_transform(context, crs), fill = "grey96", colour = "grey75", linewidth = 0.15)
  g <- g + geom_sf(data = s[s$cls == "None", ], aes(colour = .data$cls), linewidth = 0.35) +
    geom_sf(data = s[s$cls != "None", ], aes(colour = .data$cls), linewidth = 1.1) +
    geom_point(data = L, aes(.data$x, .data$y), size = 0.8)
  if (requireNamespace("ggrepel", quietly = TRUE)) {
    g <- g + ggrepel::geom_text_repel(data = L, aes(.data$x, .data$y, label = .data$lab), size = 2.1, nudge_x = label_nudge,
                                      direction = "y", hjust = 1, segment.size = 0.2, segment.colour = "grey40",
                                      min.segment.length = 0, box.padding = 0.15, seed = 3)
  }
  g + scale_colour_manual(values = pal, drop = FALSE, name = legend_title) +
    coord_sf(crs = crs, xlim = xlim, ylim = ylim, expand = FALSE, datum = NA) +
    labs(title = title) + theme_void(base_size = 8) +
    theme(plot.title = element_text(size = 8), plot.tag = element_text(face = "bold", size = 9),
          legend.position = if (legend) "right" else "none", legend.key.size = grid::unit(3, "mm"),
          legend.title = element_text(size = 7), legend.text = element_text(size = 7))
}

#' Figure: a line unrolled, with counts per tile above and below
#'
#' The line (a coast, a river) is straightened: the horizontal axis is
#' distance along it from `origin`, and each tile is a bar as wide as its
#' stretch, as tall as its count per kilometer. One series is drawn above
#' the axis and an optional second one below, for comparison.
#'
#' @param tiles The result of [tiles_along_line()].
#' @param series A named list of one or two count vectors (per tile).
#' @param origin Longitude and latitude where the unrolled line starts.
#' @param markers Optional data frame of reference places: `name`, `lon`, `lat`.
#' @param colors Fill colors, one per series.
#' @param max_piece_km Tiles spanning more than this along the line (split
#'   across a gap in the network) are left out.
#' @param x_label,y_label,title Axis labels and title.
#' @return A ggplot object.
#' @export
fig_unrolled <- function(tiles, series, origin, markers = NULL, colors = c("#1b7837", "#5e3c99"),
                         max_piece_km = 400, x_label = "Distance along the line (km)",
                         y_label = "Count per km", title = NULL) {
  nd <- unroll_line(tiles$network, origin)
  m <- nd[!is.na(nd$pos_km), ]
  ext <- do.call(rbind, lapply(split(m, m$owner), function(z) data.frame(owner = z$owner[1], x0 = min(z$pos_km), x1 = max(z$pos_km))))
  ext <- ext[(ext$x1 - ext$x0) < max_piece_km, ]
  km <- pmax(tiles$places_kept$line_km, 0.5)
  D <- do.call(rbind, lapply(seq_along(series), function(i) {
    data.frame(ext, d = (if (i == 1) 1 else -1) * series[[i]][ext$owner] / km[ext$owner], series = names(series)[i])
  }))
  D$series <- factor(D$series, levels = names(series))
  g <- ggplot(D) + geom_rect(aes(xmin = .data$x0, xmax = .data$x1, ymin = 0, ymax = .data$d, fill = .data$series)) +
    geom_hline(yintercept = 0, linewidth = 0.2)
  if (!is.null(markers)) {
    ll <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(m, coords = c("x", "y"), crs = tiles$network$crs), 4326))
    markers$pos <- vapply(seq_len(nrow(markers)), function(i) m$pos_km[which.min((ll[, 1] - markers$lon[i])^2 + (ll[, 2] - markers$lat[i])^2)], numeric(1))
    g <- g + geom_vline(data = markers, aes(xintercept = .data$pos), linewidth = 0.2, colour = "grey60", linetype = "22") +
      annotate("text", x = markers$pos, y = max(D$d) * 1.04, label = markers$name, angle = 90, hjust = 0, vjust = -0.3,
               size = 2.1, colour = "grey30")
  }
  g + scale_fill_manual(values = stats::setNames(colors[seq_along(series)], names(series)), name = NULL) +
    scale_y_continuous(labels = function(v) abs(v), expand = expansion(mult = c(0.03, 0.03)),
                       limits = c(min(D$d, 0), max(D$d) * (if (is.null(markers)) 1.05 else 2.1))) +
    scale_x_continuous(expand = expansion(mult = 0.005)) +
    labs(x = x_label, y = y_label, title = title) + theme_minimal(base_size = 8) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = c(0.92, 0.2),
          plot.title = element_text(size = 8), plot.tag = element_text(face = "bold", size = 9))
}
