## ---- Figure: how a tile map is built, in three steps (chapter 1) --------------------------

#' Tiles for labeled points in a rectangular frame
#'
#' Gives each point the part of the frame nearer to it than to any other
#' point (its tile), and merges neighboring tiles that share a label into
#' regions. Coordinates are plain numbers, so this works on a sketch as
#' well as on a map.
#'
#' @param points A data frame with a position and a label for each point.
#' @param x,y,label,name Names of the columns that hold the position, the
#'   label and (optionally) a name for each point.
#' @param frame The frame as `c(xmin, xmax, ymin, ymax)`; by default the
#'   points' range, padded by a tenth on each side.
#' @return A list: `tiles` (an `sf` data frame, one tile per point, in the
#'   order of `points`), `regions` (one polygon per label), `points` (an
#'   `sf` data frame) and `frame` (the frame polygon).
#' @examples
#' p <- data.frame(x = c(1, 4, 2, 8), y = c(1, 2, 7, 5), label = c("A", "A", "B", "C"))
#' tb <- tile_labeled_points(p, frame = c(0, 10, 0, 10))
#' tb$tiles
#' @export
tile_labeled_points <- function(points, x = "x", y = "y", label = "label", name = NULL, frame = NULL) {
  d <- as.data.frame(points)
  xy <- cbind(as.numeric(d[[x]]), as.numeric(d[[y]]))
  if (anyNA(xy)) stop("every point needs a position")
  if (anyDuplicated(xy)) stop("two points share a position")
  if (is.null(frame)) {
    pad <- 0.1 * max(diff(range(xy[, 1])), diff(range(xy[, 2])))
    frame <- c(range(xy[, 1]) + c(-pad, pad), range(xy[, 2]) + c(-pad, pad))
  }
  box <- sf::st_sfc(sf::st_polygon(list(rbind(c(frame[1], frame[3]), c(frame[2], frame[3]), c(frame[2], frame[4]),
                                              c(frame[1], frame[4]), c(frame[1], frame[3])))))
  pts <- sf::st_sfc(lapply(seq_len(nrow(xy)), function(i) sf::st_point(xy[i, ])))
  if (any(!sf::st_within(pts, box, sparse = FALSE)[, 1])) stop("every point must lie inside the frame")
  v <- sf::st_collection_extract(sf::st_voronoi(sf::st_union(pts), envelope = box), "POLYGON")
  v <- sf::st_sfc(lapply(v, function(g) sf::st_intersection(g, box[[1]])))
  own <- vapply(sf::st_intersects(pts, v), function(i) i[1], integer(1))
  lab <- as.character(d[[label]])
  nm <- if (is.null(name)) as.character(seq_len(nrow(d))) else as.character(d[[name]])
  tiles <- sf::st_sf(name = nm, label = lab, geometry = v[own])
  tiles$area <- as.numeric(sf::st_area(tiles))
  labs <- unique(lab)
  regions <- sf::st_sf(label = labs, geometry = do.call(c, lapply(labs, function(l) sf::st_union(tiles[tiles$label == l, ]))))
  list(tiles = tiles, regions = regions, points = sf::st_sf(name = nm, label = lab, geometry = pts), frame = box)
}

#' Figure: how a tile map is built
#'
#' Three panels on one set of labeled points: (a) the points in their
#' frame, with nothing between them; (b) one tile edge, the line halfway
#' between two neighbors and at right angles to the line that joins them;
#' (c) the tiles, colored by label, with neighbors of the same label merged
#' into regions whose borders come from the points themselves (chapter 1).
#'
#' @inheritParams tile_labeled_points
#' @param pair Two neighboring points for panel b, by name (with `name`) or
#'   by row number.
#' @param colors Named colors, one per label.
#' @param titles Titles of the three panels.
#' @param title,caption Text for the whole figure.
#' @return A patchwork object, with the tiles (see [tile_labeled_points()])
#'   in `attr(, "tiles")`.
#' @examples
#' p <- data.frame(x = c(1.4, 3.8, 2.1, 1.2, 3.6, 6.3, 5.6, 8.4, 7.6),
#'                 y = c(1.8, 1.3, 4.6, 7.9, 6.4, 7.2, 4.1, 5.6, 2.1),
#'                 label = c("A", "A", "A", "B", "B", "B", "C", "C", "C"))
#' fig_tile_basics(p, frame = c(0, 10, 0, 10), pair = c(3, 5))
#' @export
fig_tile_basics <- function(points, x = "x", y = "y", label = "label", name = NULL, frame = NULL,
                            pair = c(1, 2), colors = NULL,
                            titles = c("The points:\nnothing fills the gaps",
                                       "One edge: halfway\nbetween two neighbors",
                                       "The tiles: each point\nclaims its nearest area"),
                            title = NULL, caption = NULL) {
  tb <- tile_labeled_points(points, x, y, label, name, frame)
  ti <- tb$tiles; pt <- tb$points; box <- tb$frame
  labs <- sort(unique(ti$label))
  if (is.null(colors)) colors <- stats::setNames(grDevices::hcl.colors(max(3, length(labs)), "Dark 3")[seq_along(labs)], labs)
  k <- if (is.character(pair)) match(pair, ti$name) else pair
  if (length(k) != 2 || anyNA(k)) stop("`pair` must name two of the points")
  edge <- sf::st_intersection(sf::st_boundary(ti$geometry[k[1]]), sf::st_boundary(ti$geometry[k[2]]))
  edge <- suppressWarnings(sf::st_collection_extract(edge, "LINESTRING"))
  if (length(edge) == 0 || as.numeric(sum(sf::st_length(edge))) == 0) stop("the two points in `pair` are not neighbors")
  a <- sf::st_coordinates(pt[k[1], ]); b <- sf::st_coordinates(pt[k[2], ])
  join <- data.frame(x = a[1], y = a[2], xend = b[1], yend = b[2])
  mid <- data.frame(x = (a[1] + b[1]) / 2, y = (a[2] + b[2]) / 2)
  bb <- sf::st_bbox(box); off <- 0.025 * max(bb[3] - bb[1], bb[4] - bb[2])
  pd <- cbind(sf::st_drop_geometry(pt), sf::st_coordinates(pt))
  ## borders between labels: the region outlines, less the frame
  inner <- sf::st_difference(sf::st_union(sf::st_boundary(tb$regions)), sf::st_buffer(sf::st_boundary(box), 1e-6 * (bb[3] - bb[1])))
  ## plain coordinates, drawn with coord_fixed so the three panels match exactly
  xy_df <- function(g) {
    cc <- as.data.frame(sf::st_coordinates(g)); L <- grep("^L", names(cc))
    cc$grp <- do.call(paste, c(cc[L], sep = ".")); cc
  }
  tdf <- xy_df(ti); tdf$label <- ti$label[tdf[[max(grep("^L", names(tdf)))]]]
  edf <- xy_df(sf::st_boundary(ti)); idf <- xy_df(inner); gdf <- xy_df(edge)
  frm <- data.frame(xmin = bb[[1]], xmax = bb[[3]], ymin = bb[[2]], ymax = bb[[4]])
  base <- function(ttl) {
    ggplot2::ggplot() +
      ggplot2::coord_fixed(xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], expand = FALSE) +
      ggplot2::labs(subtitle = ttl, x = NULL, y = NULL) +
      ggplot2::theme_void(base_size = 8) +
      ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 7.5, face = "bold", margin = ggplot2::margin(b = 3)),
                     plot.tag = ggplot2::element_text(face = "bold", size = 9), legend.position = "none",
                     plot.margin = ggplot2::margin(3, 6, 3, 6))
  }
  framed <- function(p) p + ggplot2::geom_rect(data = frm, ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax),
                                               fill = NA, colour = "grey40", linewidth = 0.5)
  dots <- function(p) p +
    ggplot2::geom_point(data = pd, ggplot2::aes(.data$X, .data$Y, fill = .data$label), shape = 21, size = 2.4, colour = "white", stroke = 0.5) +
    ggplot2::geom_text(data = pd, ggplot2::aes(.data$X - off, .data$Y + off, label = .data$label, colour = .data$label),
                       hjust = 1, vjust = 0, size = 2.9, fontface = "bold") +
    ggplot2::scale_fill_manual(values = colors) + ggplot2::scale_colour_manual(values = colors)
  pa <- dots(framed(base(titles[1]))) + ggplot2::labs(tag = "a")
  pb <- dots(framed(base(titles[2]) +
    ggplot2::geom_path(data = edf, ggplot2::aes(.data$X, .data$Y, group = .data$grp), colour = "grey80", linewidth = 0.3) +
    ggplot2::geom_segment(data = join, ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend),
                          linetype = "22", colour = "grey35", linewidth = 0.4) +
    ggplot2::geom_path(data = gdf, ggplot2::aes(.data$X, .data$Y, group = .data$grp), colour = "black", linewidth = 1.1, lineend = "round") +
    ggplot2::geom_point(data = mid, ggplot2::aes(.data$x, .data$y), shape = 4, size = 1.8, stroke = 0.6))) + ggplot2::labs(tag = "b")
  pc <- dots(framed(base(titles[3]) +
    ggplot2::geom_polygon(data = tdf, ggplot2::aes(.data$X, .data$Y, group = .data$grp, fill = .data$label), colour = "white", linewidth = 0.35, alpha = 0.55) +
    ggplot2::geom_path(data = idf, ggplot2::aes(.data$X, .data$Y, group = .data$grp), colour = "grey15", linewidth = 0.8, lineend = "round"))) +
    ggplot2::labs(tag = "c")
  p <- patchwork::wrap_plots(pa, pb, pc, nrow = 1)
  if (!is.null(title) || !is.null(caption)) {
    p <- p + patchwork::plot_annotation(title = title, caption = caption,
      theme = ggplot2::theme(plot.title = ggplot2::element_text(size = 9.5, face = "bold"),
                             plot.caption = ggplot2::element_text(size = 6, hjust = 0, colour = "grey35")))
  }
  attr(p, "tiles") <- tb
  p
}
