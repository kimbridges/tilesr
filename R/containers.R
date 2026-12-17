## ---- Tiles as containers: frames, networks and expectations (chapter 4) -------------------

#' A street (or trail) network, noded at every crossing
#'
#' Unions the lines so that they are split wherever they cross, cuts them
#' into pieces no longer than `max_segment`, and builds a graph whose edges
#' carry their lengths. Distances on it follow the streets.
#'
#' @param lines An `sf` object of lines (any planar coordinates: meters, or
#'   map units as in a digitized historical map).
#' @param max_segment Longest piece, in the lines' units.
#' @return A list: `nodes` (matrix of x, y), `edges` (data frame `from`,
#'   `to`, `length`, and the piece's end coordinates `x1, y1, x2, y2`),
#'   `graph` (igraph) and `crs`.
#' @export
street_network <- function(lines, max_segment = 0.1) {
  net <- sf::st_cast(sf::st_union(sf::st_geometry(lines)), "LINESTRING")
  net <- sf::st_segmentize(net, max_segment)
  seg <- do.call(rbind, lapply(seq_along(net), function(i) {
    xy <- sf::st_coordinates(net[i])[, 1:2]
    cbind(xy[-nrow(xy), , drop = FALSE], xy[-1, , drop = FALSE])
  }))
  key <- function(x, y) paste(round(x, 6), round(y, 6))
  k1 <- key(seg[, 1], seg[, 2]); k2 <- key(seg[, 3], seg[, 4])
  nodes <- unique(c(k1, k2))
  nxy <- matrix(as.numeric(do.call(rbind, strsplit(nodes, " "))), ncol = 2)
  len <- sqrt((seg[, 1] - seg[, 3])^2 + (seg[, 2] - seg[, 4])^2)
  e <- data.frame(from = match(k1, nodes), to = match(k2, nodes), length = len,
                  x1 = seg[, 1], y1 = seg[, 2], x2 = seg[, 3], y2 = seg[, 4])
  g <- igraph::graph_from_data_frame(e[, c("from", "to")], directed = FALSE, vertices = data.frame(name = seq_along(nodes)))
  igraph::E(g)$weight <- len
  list(nodes = nxy, edges = e, graph = g, crs = sf::st_crs(lines))
}

#' Tiles by travel distance on a network
#'
#' Each source (a pump, a town, a trailhead) claims the parts of the network
#' nearer to it along the network than to any other source, and each point
#' (a death, a collecting site) goes to the source nearest along the
#' network. Points and sources join the network at their nearest node; the
#' short step to it is added to the distance.
#'
#' @param sources An `sf` object of points.
#' @param network A network from [street_network()].
#' @param points Optional `sf` object of points to assign.
#' @return A list: `edges` (an `sf` object of network pieces with their
#'   `source`, the row of `sources`), `length` (network length nearest each
#'   source), and, with `points`, `points` (with `source` and `dist`).
#' @export
network_tiles <- function(sources, network, points = NULL) {
  nxy <- network$nodes
  near <- function(p) {
    xy <- sf::st_coordinates(p)
    idx <- apply(xy, 1, function(q) which.min((nxy[, 1] - q[1])^2 + (nxy[, 2] - q[2])^2))
    list(idx = idx, off = sqrt((nxy[idx, 1] - xy[, 1])^2 + (nxy[idx, 2] - xy[, 2])^2))
  }
  sn <- near(sources)
  D <- igraph::distances(network$graph, v = sn$idx, to = igraph::V(network$graph)) + sn$off
  node_src <- apply(D, 2, function(d) if (all(!is.finite(d))) NA_integer_ else which.min(d))
  e <- network$edges
  e_src <- node_src[e$from]
  len <- tapply(e$length, factor(e_src, levels = seq_len(nrow(sources))), sum)
  edges <- sf::st_sf(source = e_src, geometry = sf::st_sfc(lapply(seq_len(nrow(e)), function(i)
    sf::st_linestring(matrix(c(e$x1[i], e$y1[i], e$x2[i], e$y2[i]), ncol = 2, byrow = TRUE))), crs = network$crs))
  out <- list(edges = edges, length = ifelse(is.na(len), 0, as.numeric(len)))
  if (!is.null(points)) {
    pn <- near(points)
    points$source <- node_src[pn$idx]
    points$dist <- apply(D[, pn$idx, drop = FALSE], 2, min) + pn$off
    out$points <- points
  }
  out
}

#' A hexagon frame cut to land
#'
#' A neutral grid of hexagons laid over an area and cut to its edge, for
#' counting when no source is known in advance. Hexagons have no long
#' straight runs of edge, so they favor no direction.
#'
#' @param area An `sf` or `sfc` polygon, projected (meters).
#' @param size Distance between opposite sides of a hexagon, in meters.
#' @return An `sf` object of tiles with `tile` (id) and `area_km2`.
#' @examples
#' hex_tiles(schematic_frame(), 200)
#' @export
hex_tiles <- function(area, size) {
  check_projected(area, "area")
  land <- sf::st_union(sf::st_geometry(area))
  hx <- sf::st_sf(geometry = sf::st_make_grid(land, cellsize = size, square = FALSE))
  hx <- hx[lengths(sf::st_intersects(hx, land)) > 0, ]
  t <- suppressWarnings(sf::st_intersection(hx, land))
  t <- t[sf::st_dimension(t) == 2, ]
  t$tile <- seq_len(nrow(t))
  t$area_km2 <- as.numeric(sf::st_area(t)) / 1e6
  t
}

#' Distance to the nearest line, as a grid
#'
#' Rasterizes lines (roads, trails, streams) and returns, for every cell
#' over an area, the distance to the nearest one, in km.
#'
#' @param lines An `sf` object of lines.
#' @param area An `sf` or `sfc` polygon giving the extent.
#' @param resolution Cell size, in meters.
#' @return A `terra::SpatRaster` of distance in km, in the area's coordinate reference.
#' @export
distance_raster <- function(lines, area, resolution = 250) {
  check_projected(area, "area")
  tmpl <- terra::rast(terra::ext(terra::vect(sf::st_geometry(area))), resolution = resolution, crs = sf::st_crs(area)$wkt)
  lines <- sf::st_transform(lines, sf::st_crs(area))
  r <- terra::rasterize(terra::vect(lines), tmpl, field = 1, touches = TRUE)
  d <- terra::distance(r) / 1000
  names(d) <- "dist_km"
  d
}

#' Tile, area and covariates of every cell of a grid
#'
#' The cells of a grid (a rainfall or elevation raster) become the units
#' for an expectation: each cell's area, its value of every covariate, and
#' the tile it falls in.
#'
#' @param template A `terra::SpatRaster` whose cells are used (often the
#'   coarsest covariate); cells that are `NA` in it are dropped.
#' @param covariates A named list of `terra::SpatRaster`s, read at the cell centers.
#' @param tiles An `sf` object of tiles with a column `tile`.
#' @return A data frame: `cell`, `area_km2`, one column per covariate, and `tile`.
#' @export
raster_cells <- function(template, covariates, tiles) {
  v <- terra::values(template, mat = FALSE)
  cells <- which(!is.na(v))
  xy <- terra::xyFromCell(template, cells)
  d <- data.frame(cell = cells, area_km2 = terra::values(terra::cellSize(template, unit = "km"), mat = FALSE)[cells])
  pt <- terra::vect(xy, crs = terra::crs(template))
  for (k in names(covariates)) {
    d[[k]] <- terra::extract(covariates[[k]], terra::project(pt, terra::crs(covariates[[k]])))[, 2]
  }
  cp <- sf::st_transform(sf::st_as_sf(data.frame(xy), coords = c("x", "y"), crs = sf::st_crs(terra::crs(template))), sf::st_crs(tiles))
  d$tile <- vapply(sf::st_intersects(cp, tiles), function(i) if (length(i)) tiles$tile[i[1]] else NA_integer_, integer(1))
  d
}

#' What each tile should hold, given its environment
#'
#' An expectation that goes beyond area: the density of sites is modeled
#' from banded covariates (elevation band, rainfall band, distance to a road
#' band...) by a quasi-Poisson model with the land area as offset, predicted
#' for every grid cell, and summed over each tile. The result is scaled so
#' that the expectations add up to the observed total. Each added covariate
#' is an explanation that the tiles' counts can be tested against.
#'
#' @param cells The result of [raster_cells()], with banded covariates added (factors).
#' @param sites A data frame of sites with the same banded columns.
#' @param terms Names of the banded columns to use.
#' @param tiles The tile ids, in the order wanted (e.g. `tiles$tile`).
#' @param total Total to scale to (usually the sum of the observed counts).
#' @return A numeric vector of expected counts per tile; the fitted model is
#'   in `attr(, "fit")` and its explained deviance in `attr(, "deviance_explained")`.
#' @export
expected_from_covariates <- function(cells, sites, terms, tiles, total) {
  f1 <- stats::as.formula(paste("area_km2 ~", paste(terms, collapse = "+")))
  la <- stats::aggregate(f1, cells, sum)
  sites$.one <- 1
  ns <- stats::aggregate(stats::as.formula(paste(".one ~", paste(terms, collapse = "+"))), sites, sum)
  names(ns)[ncol(ns)] <- "n"
  d <- merge(la, ns, all.x = TRUE)
  d$n[is.na(d$n)] <- 0
  dm <- d[d$area_km2 >= 1, ]
  fit <- stats::glm(stats::as.formula(paste("n ~", paste(terms, collapse = "+"), "+ offset(log(area_km2))")),
                    family = stats::quasipoisson, data = dm)
  ok <- Reduce(`&`, lapply(terms, function(t) cells[[t]] %in% dm[[t]]))
  rate <- rep(sum(dm$n) / sum(dm$area_km2), nrow(cells))
  nd <- cells[ok, terms, drop = FALSE]
  nd$area_km2 <- 1
  rate[ok] <- stats::predict(fit, newdata = nd, type = "response")
  E <- tapply(rate * cells$area_km2, factor(cells$tile, levels = tiles), sum)
  E[is.na(E)] <- 0
  E <- as.numeric(E) / sum(E) * total
  attr(E, "fit") <- fit
  attr(E, "deviance_explained") <- 1 - fit$deviance / fit$null.deviance
  E
}

#' Voronoi tiles within each part of a frame
#'
#' Builds tiles around points separately within each part of a frame (each
#' island, each watershed), so that no tile reaches across water to a point
#' on another island. A part with one point is one tile.
#'
#' @param points An `sf` object of points, projected (meters).
#' @param frame An `sf` or `sfc` polygon (multi-part).
#' @param min_area_km2 Parts smaller than this are dropped.
#' @param snap Points within this many meters of a part (offshore landmarks,
#'   coastal points) are counted in it.
#' @param merge_within Points whose coordinates round to the same multiple of
#'   this many meters are treated as one (the first is kept); 0 for none.
#' @return An `sf` object of tiles with the points' attributes, `part` and `area_km2`.
#' @export
tile_points_by_part <- function(points, frame, min_area_km2 = 40, snap = 500, merge_within = 0) {
  check_projected(points)
  parts <- sf::st_cast(sf::st_union(sf::st_geometry(frame)), "POLYGON")
  parts <- sf::st_sf(part = seq_along(parts), km2 = as.numeric(sf::st_area(parts)) / 1e6, geometry = parts)
  parts <- parts[parts$km2 >= min_area_km2, ]
  points$part <- vapply(sf::st_intersects(sf::st_buffer(points, snap), parts), function(i) if (length(i)) parts$part[i[1]] else NA_integer_, integer(1))
  points <- points[!is.na(points$part), ]
  if (merge_within > 0) points <- points[!duplicated(round(sf::st_coordinates(points) / merge_within)), ]
  out <- do.call(rbind, lapply(split(points, points$part), function(p) {
    fr <- parts[parts$part == p$part[1], ]
    if (nrow(p) == 1) return(sf::st_sf(sf::st_drop_geometry(p), geometry = sf::st_geometry(fr)))
    v <- sf::st_collection_extract(sf::st_voronoi(sf::st_union(p), envelope = sf::st_as_sfc(sf::st_bbox(sf::st_buffer(fr, 5000)))), "POLYGON")
    v <- suppressWarnings(sf::st_intersection(sf::st_sf(geometry = v), fr[, 0]))
    v <- v[sf::st_dimension(v) == 2, ]
    j <- vapply(sf::st_intersects(v, p), function(i) if (length(i)) i[1] else NA_integer_, integer(1))
    sf::st_sf(sf::st_drop_geometry(p)[j, , drop = FALSE], geometry = sf::st_geometry(v))
  }))
  out$area_km2 <- as.numeric(sf::st_area(out)) / 1e6
  out
}

#' How concentrated would counts be by chance?
#'
#' The dissimilarity of counts from an expectation is the share that would
#' have to move for the two to match. Even a random scatter has some; this
#' scatters the same total at random in proportion to `size`, many times,
#' and reports what the dissimilarity is by chance.
#'
#' @param observed Counts per tile.
#' @param size Size of each tile (the expectation's weights).
#' @param reps Number of random scatters.
#' @param seed Random seed.
#' @return A named vector: `observed` dissimilarity, the `null_mean` and its `null_q99`.
#' @examples
#' dissimilarity_null(c(30, 5, 5, 0), c(1, 1, 1, 1))
#' @export
dissimilarity_null <- function(observed, size, reps = 500, seed = 7) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  tot <- sum(observed); pa <- size / sum(size); n <- round(tot)
  nul <- replicate(reps, { s <- stats::rmultinom(1, n, pa)[, 1]; sum(abs(s - n * pa)) / (2 * n) })
  c(observed = sum(abs(observed - tot * pa)) / (2 * tot), null_mean = mean(nul), null_q99 = unname(stats::quantile(nul, 0.99)))
}

#' Figure: tiles shaded by count against expectation
#'
#' Each tile shaded by its count divided by its expected count, with tiles
#' that hold significantly more than expected outlined in black and those
#' with fewer in blue (see [compare_to_expected()]). Optional labels name
#' places, with leader lines.
#'
#' @param tiles An `sf` object of tiles.
#' @param observed,expected Counts and expectations per tile.
#' @param verdict Optional verdicts per tile (`"more"`, `"fewer"`, ...).
#' @param labels Optional data frame: `name`, `lon`, `lat` (the place) and
#'   `nx`, `ny` (where the label goes), in decimal degrees.
#' @param pad Extra room around the tiles (meters): `c(left, right, bottom, top)`.
#' @param legend_title Legend title.
#' @param legend_position Legend position inside the panel.
#' @param title Panel title.
#' @param none_label Legend label for tiles with nothing in them.
#' @param points Optional `sf` points to draw (small, grey), e.g. the tiles' sources.
#' @return A ggplot object.
#' @export
fig_tile_ratio <- function(tiles, observed, expected, verdict = NULL, labels = NULL, pad = c(0, 0, 0, 0),
                           legend_title = "Count \u00f7 expected", legend_position = c(0.1, 0.22), title = NULL,
                           none_label = "None", points = NULL) {
  tiles$cls <- ratio_classes(observed, expected)
  levels(tiles$cls)[1] <- none_label
  pal <- c("None" = "grey92", "< 0.5" = "#d1e5f0", "0.5\u20132" = "#fddbc7", "2\u20135" = "#ef8a62", "> 5" = "#b2182b")
  g <- ggplot() + geom_sf(data = tiles, aes(fill = .data$cls), colour = "white", linewidth = 0.08)
  if (!is.null(verdict)) {
    g <- g + geom_sf(data = tiles[verdict %in% c("more", "elevated"), ], fill = NA, colour = "black", linewidth = 0.35) +
      geom_sf(data = tiles[verdict %in% c("fewer", "depleted"), ], fill = NA, colour = "#2166ac", linewidth = 0.4)
  }
  if (!is.null(points)) g <- g + geom_sf(data = points, size = 0.15, colour = "grey35")
  if (!is.null(labels)) {
    tr <- function(x, y) sf::st_coordinates(sf::st_transform(sf::st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"), crs = 4326), sf::st_crs(tiles)))
    a <- tr(labels$lon, labels$lat); b <- tr(labels$nx, labels$ny)
    L <- data.frame(name = labels$name, X = a[, 1], Y = a[, 2], NX = b[, 1], NY = b[, 2])
    g <- g + geom_segment(data = L, aes(x = .data$NX, y = .data$NY, xend = .data$X, yend = .data$Y), linewidth = 0.25, colour = "grey30") +
      geom_label(data = L, aes(x = .data$NX, y = .data$NY, label = .data$name), size = 2.4, linewidth = 0, fill = "white", lineheight = 0.9)
  }
  names(pal)[1] <- none_label
  bb <- as.numeric(sf::st_bbox(tiles))
  g + scale_fill_manual(values = pal, name = legend_title, drop = FALSE) +
    coord_sf(crs = sf::st_crs(tiles), datum = NA, expand = FALSE, xlim = bb[c(1, 3)] + pad[1:2] * c(-1, 1),
             ylim = bb[c(2, 4)] + pad[3:4] * c(-1, 1)) +
    labs(title = title) + theme_void(base_size = 8) +
    theme(legend.position = legend_position, legend.key.size = grid::unit(3, "mm"), legend.title = element_text(size = 7),
          legend.text = element_text(size = 7), plot.title = element_text(size = 8), plot.tag = element_text(face = "bold", size = 9))
}

#' Figure: straight-line tiles beside network tiles
#'
#' The same sources and points tiled two ways: (a) Voronoi tiles by straight
#' line, and (b) the network nearest each source by travel distance, with the
#' points whose nearest source changes between the two marked. One source can
#' be highlighted. Snow's Broad Street pump is the classic case.
#'
#' @param sources,points `sf` points.
#' @param network A network from [street_network()].
#' @param focus Row of `sources` to highlight.
#' @param lines Optional lines to draw under panel a (the streets).
#' @param noun Word for the points in the panel titles, e.g. `"deaths"`.
#' @param title,subtitle,caption Text for the figure.
#' @return A patchwork object; the counts are in `attr(, "counts")`.
#' @export
fig_line_vs_network <- function(sources, points, network, focus = 1, lines = NULL, noun = "points",
                                title = NULL, subtitle = NULL, caption = NULL) {
  e <- network$edges
  frame <- sf::st_as_sfc(sf::st_bbox(c(xmin = min(e$x1, e$x2), ymin = min(e$y1, e$y2), xmax = max(e$x1, e$x2), ymax = max(e$y1, e$y2)),
                                     crs = network$crs))
  vor <- sf::st_collection_extract(sf::st_voronoi(sf::st_union(sources), envelope = frame))
  vor <- sf::st_intersection(sf::st_sf(geometry = vor), frame)
  vor$source <- unlist(sf::st_intersects(vor, sources))
  points$by_line <- unlist(lapply(sf::st_intersects(points, vor), function(i) if (length(i)) vor$source[i[1]] else NA_integer_))
  nt <- network_tiles(sources, network, points)
  p <- nt$points
  p$switched <- p$by_line != p$source
  sources$focus <- seq_len(nrow(sources)) == focus
  blue <- "#2166ac"; grey <- "grey70"; dark <- "grey15"; orange <- "#d95f02"
  lim <- sf::st_bbox(frame)
  base <- theme_void(base_size = 9) + theme(plot.title = element_text(size = 9, face = "bold", hjust = 0), plot.margin = margin(4, 4, 4, 4))
  co <- coord_sf(xlim = lim[c(1, 3)], ylim = lim[c(2, 4)], expand = FALSE, datum = NA)
  pa <- ggplot() + geom_sf(data = vor, aes(fill = .data$source == focus), colour = "grey45", linewidth = 0.3) +
    scale_fill_manual(values = c(`TRUE` = "#d1e5f0", `FALSE` = "white"), guide = "none")
  if (!is.null(lines)) pa <- pa + geom_sf(data = lines, colour = grey, linewidth = 0.25)
  pa <- pa + geom_sf(data = p, colour = dark, size = 0.35) +
    geom_sf(data = sources, aes(colour = .data$focus), shape = 17, size = 1.8) +
    scale_colour_manual(values = c(`TRUE` = blue, `FALSE` = "grey35"), guide = "none") + co + base +
    labs(title = sprintf("a  Straight-line tiles: %d %s", sum(p$by_line == focus, na.rm = TRUE), noun[1]))
  pb <- ggplot() + geom_sf(data = nt$edges[nt$edges$source %in% setdiff(seq_len(nrow(sources)), focus), ], colour = grey, linewidth = 0.3) +
    geom_sf(data = nt$edges[nt$edges$source %in% focus, ], colour = blue, linewidth = 0.7) +
    geom_sf(data = p[!p$switched %in% TRUE, ], colour = dark, size = 0.35) + geom_sf(data = p[p$switched %in% TRUE, ], colour = orange, size = 0.6) +
    geom_sf(data = sources[!sources$focus, ], colour = "grey35", shape = 17, size = 1.8) +
    geom_sf(data = sources[sources$focus, ], colour = blue, shape = 17, size = 2.2) + co + base +
    labs(title = sprintf("b  Distance along the network: %d %s", sum(p$source == focus, na.rm = TRUE), noun[1]))
  out <- patchwork::wrap_plots(pa, pb, ncol = 2) +
    patchwork::plot_annotation(title = title, subtitle = subtitle, caption = caption,
      theme = theme(plot.title = element_text(size = 10, face = "bold"), plot.subtitle = element_text(size = 8, colour = "grey30"),
                    plot.caption = element_text(size = 7, colour = "grey40", hjust = 0)))
  attr(out, "counts") <- data.frame(source = seq_len(nrow(sources)), by_line = tabulate(p$by_line, nrow(sources)),
                                    by_network = tabulate(p$source, nrow(sources)), network_length = nt$length,
                                    switched = sum(p$switched, na.rm = TRUE))
  out
}
