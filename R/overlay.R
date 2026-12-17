## ---- The overlay: tiles on an expert map (chapter 10) ----------------------------------

#' Tiles on a grid: each cell takes the value of its nearest point
#'
#' Voronoi tiles drawn on a raster grid. With `within`, a cell may only take
#' the value of a point that lies in the same class of `within` (a canopy
#' height class, a soil, a geology unit): the tiles then follow the
#' boundaries that `within` already shows, instead of drawing straight lines
#' halfway between points. Cells whose class holds no point stay NA.
#'
#' @param template A `terra::SpatRaster` that gives the grid.
#' @param points An `sf` object of points in the grid's CRS, or a data frame
#'   with columns `x` and `y`.
#' @param value Name of the column in `points` holding each point's value
#'   (a class number, or any number).
#' @param within Optional SpatRaster of classes on the same grid.
#' @return A SpatRaster named `value`.
#' @examples
#' r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0, ymax = 10)
#' p <- data.frame(x = c(2, 8), y = c(5, 5), v = 1:2)
#' terra::values(assign_nearest(r, p, "v"))[c(1, 10)]
#' @export
assign_nearest <- function(template, points, value, within = NULL) {
  pxy <- if (inherits(points, "sf")) sf::st_coordinates(points)[, 1:2, drop = FALSE] else as.matrix(points[, c("x", "y")])
  pv <- if (inherits(points, "sf")) sf::st_drop_geometry(points)[[value]] else points[[value]]
  xy <- terra::xyFromCell(template, seq_len(terra::ncell(template)))
  cv <- if (!is.null(within)) terra::values(within)[, 1] else NULL
  pc <- if (!is.null(within)) terra::extract(within, pxy)[, 1] else NULL
  best <- rep(Inf, nrow(xy)); out <- rep(NA, nrow(xy))
  for (i in seq_len(nrow(pxy))) {
    d <- (xy[, 1] - pxy[i, 1])^2 + (xy[, 2] - pxy[i, 2])^2
    if (!is.null(cv)) d[is.na(cv) | cv != pc[i]] <- Inf
    w <- d < best; best[w] <- d[w]; out[w] <- pv[i]
  }
  r <- terra::setValues(terra::rast(template, nlyrs = 1), out)
  names(r) <- value
  r
}

#' How well two class maps agree, by area and by boundary
#'
#' @param map,reference SpatRasters of class numbers on the same grid.
#' @param tolerance Distance (m): a reference boundary cell counts as found if
#'   a boundary of `map` lies within this distance.
#' @return A one-row data frame: `agreement` (share of the reference's cells
#'   with the same class) and `boundary_found` (share of the reference's
#'   boundary cells found).
#' @export
class_agreement <- function(map, reference, tolerance = 50) {
  rv <- terra::values(reference)[, 1]
  mv <- terra::values(terra::resample(map, reference, method = "near"))[, 1]
  ok <- !is.na(rv)
  edge <- function(v) terra::boundaries(terra::setValues(terra::rast(reference, nlyrs = 1), v), classes = TRUE, directions = 4)
  eR <- terra::values(edge(rv))[, 1] == 1
  dM <- terra::values(terra::distance(terra::classify(edge(mv), cbind(0, NA))))[, 1]
  data.frame(agreement = mean(!is.na(mv[ok]) & mv[ok] == rv[ok]),
             boundary_found = mean(dM[eR] <= tolerance, na.rm = TRUE))
}

#' Figure: how a result improves with sample size
#'
#' Repeated draws at each sample size (from a simulation) summarized as the
#' median with an interquartile band, one line per method.
#'
#' @param draws A data frame with one row per draw.
#' @param n Name of the sample-size column.
#' @param methods Named character vector: names are columns of `draws`
#'   holding the result of each method (shares, 0 to 1), values are labels.
#' @param colors Colors, one per method.
#' @param x_label,y_label,subtitle Labels.
#' @param log_x Log scale for the sample size?
#' @return A ggplot object; the summary table is in `attr(, "summary")`.
#' @export
fig_sample_curve <- function(draws, n, methods, colors = c("#7F7F7F", "#1E5631"),
                             x_label = "Sample size", y_label = "Agreement (%)", subtitle = NULL, log_x = TRUE) {
  sz <- sort(unique(draws[[n]]))
  cd <- do.call(rbind, lapply(names(methods), function(m) {
    s <- lapply(sz, function(k) stats::quantile(draws[[m]][draws[[n]] == k], c(0.5, 0.25, 0.75), names = FALSE))
    data.frame(n = sz, method = methods[[m]], med = vapply(s, `[`, 0, 1), lo = vapply(s, `[`, 0, 2), hi = vapply(s, `[`, 0, 3))
  }))
  cd$method <- factor(cd$method, levels = unname(methods))
  pal <- stats::setNames(colors[seq_along(methods)], unname(methods))
  g <- ggplot(cd, aes(.data$n, 100 * .data$med, colour = .data$method, fill = .data$method)) +
    geom_ribbon(aes(ymin = 100 * .data$lo, ymax = 100 * .data$hi), alpha = 0.18, colour = NA) +
    geom_line(linewidth = 0.6) + geom_point(size = 1.2) +
    scale_colour_manual(values = pal) + scale_fill_manual(values = pal) +
    labs(x = x_label, y = y_label, subtitle = subtitle, colour = NULL, fill = NULL) +
    theme_classic(base_size = 8) +
    theme(plot.subtitle = element_text(size = 7.5, face = "bold", lineheight = 1.05), legend.position = "inside",
          legend.position.inside = c(0.62, 0.15), legend.background = element_blank(), axis.line = element_line(linewidth = 0.3))
  if (log_x) g <- g + scale_x_log10(breaks = sz)
  attr(g, "summary") <- cd
  g
}

#' Figure: tiles laid on a reference map
#'
#' Three panels: (A) the reference map (an expert's vegetation map, a soil
#' survey), (B) the map made from tiles, and (C) the two laid together, with
#' cells where they disagree in orange and the reference map's boundaries in
#' black. The points the tiles grew from are shown as white dots. Works for
#' any two categorical grids with the same classes, e.g. from
#' [tessellr::constrained_voronoi()].
#'
#' @param reference,tiles `terra::SpatRaster`s of class numbers on the same grid.
#' @param classes Class names, in the order of the class numbers.
#' @param colors Colors, one per class.
#' @param points Optional `sf` points (the releves, the samples).
#' @param titles Titles for the three panels.
#' @param tolerance Distance (m) for the boundary statistic in panel C's title.
#' @param reference_name What to call the reference map in panel C ("the expert").
#' @return A list of three ggplot objects (`a`, `b`, `c`), with the share of
#'   cells in the same class in `attr(, "agreement")` and the share of the
#'   reference's boundary cells within `tolerance` of a tile edge in `attr(, "boundary_found")`.
#' @export
fig_overlay <- function(reference, tiles, classes, colors, points = NULL,
                        titles = c("A. The reference map", "B. The map from tiles", "C. B laid on A"), tolerance = 50,
                        reference_name = "the reference map") {
  xy <- terra::xyFromCell(reference, seq_len(terra::ncell(reference)))
  rv <- terra::values(reference)[, 1]
  tv <- terra::values(terra::resample(tiles, reference, method = "near"))[, 1]
  x0 <- terra::xmin(reference); y0 <- terra::ymin(reference)
  df <- data.frame(x = (xy[, 1] - x0) / 1000, y = (xy[, 2] - y0) / 1000, ref = rv, til = tv)
  ca <- class_agreement(tiles, reference, tolerance)
  agree <- ca$agreement; found <- ca$boundary_found
  df$state <- ifelse(is.na(df$ref), NA, ifelse(!is.na(df$til) & df$til == df$ref, "Same class", "Different class"))
  eR <- terra::boundaries(terra::setValues(terra::rast(reference, nlyrs = 1), rv), classes = TRUE, directions = 4)
  eb <- as.data.frame(eR, xy = TRUE); names(eb)[3] <- "b"; eb <- eb[eb$b == 1, ]
  eb$x <- (eb$x - x0) / 1000; eb$y <- (eb$y - y0) / 1000
  rp <- if (!is.null(points)) { p <- sf::st_coordinates(sf::st_transform(points, terra::crs(reference))); data.frame(x = (p[, 1] - x0) / 1000, y = (p[, 2] - y0) / 1000) } else NULL
  pal <- stats::setNames(colors, classes)
  lev <- classes[sort(unique(stats::na.omit(c(rv, tv))))]
  th <- theme_void(base_size = 8) + theme(plot.subtitle = element_text(size = 7.5, face = "bold", lineheight = 1.05))
  dots <- if (!is.null(rp)) geom_point(data = rp, aes(.data$x, .data$y), shape = 21, fill = "white", colour = "black", size = 1.3, stroke = 0.35) else NULL
  mp <- function(v, ttl) {
    d <- df; d$cls <- factor(classes[d[[v]]], levels = lev)
    ggplot(d, aes(.data$x, .data$y)) + geom_raster(aes(fill = .data$cls)) +
      scale_fill_manual(name = NULL, values = pal, na.value = "white", drop = FALSE, na.translate = FALSE) + dots +
      coord_equal(expand = FALSE) + labs(subtitle = ttl) + th
  }
  pc <- ggplot(df, aes(.data$x, .data$y)) + geom_raster(aes(fill = .data$state)) +
    scale_fill_manual(values = c("Same class" = "#E9EEF2", "Different class" = "#D8743F"), na.value = "white") +
    geom_tile(data = eb, fill = "grey15", width = 0.005, height = 0.005) + dots +
    coord_equal(expand = FALSE) + th + theme(legend.position = "none") +
    labs(subtitle = sprintf("%s. Orange: a different class (%.0f%%).\nBlack: %s's boundaries, %.0f%% of them\nwithin %g m of a tile edge",
                            titles[3], 100 * (1 - agree), reference_name, 100 * found, tolerance))
  out <- list(a = mp("ref", titles[1]), b = mp("til", titles[2]), c = pc)
  attr(out, "agreement") <- agree
  attr(out, "boundary_found") <- found
  out
}
