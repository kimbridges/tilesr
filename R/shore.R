## ---- Tiles along a line: shorelines, rivers, roads (chapters 3 and 4) ---------------------

#' A line network: nodes along lines, joined where the lines meet
#'
#' Turns lines (a shoreline, a river, a road) into nodes every `step`
#' meters, with edges between neighboring nodes along each line and between
#' line ends closer than `join`. Distances along the network then follow the
#' line, round every bay and headland, rather than cutting across the water.
#'
#' @param lines An `sf` object of lines, projected (meters).
#' @param step Spacing of the nodes, in meters.
#' @param join Line ends closer than this (meters) are joined.
#' @return A list with `nodes` (data frame: `id`, `line`, `k` (order along
#'   its line), `x`, `y`, `comp` (connected piece of the network)), `edges`
#'   (data frame: `a`, `b`, `w` (length in meters)), `graph` (an igraph
#'   graph), `crs` and `lines`.
#' @examples
#' xy <- rbind(c(0, 0), c(5000, 0), c(5000, 3000))
#' ln <- sf::st_sf(geometry = sf::st_sfc(sf::st_linestring(xy), crs = 32605))
#' net <- line_network(ln, step = 500)
#' nrow(net$nodes)
#' @export
line_network <- function(lines, step = 200, join = 100) {
  check_projected(lines, "lines")
  lines <- sf::st_cast(sf::st_cast(sf::st_sf(geometry = sf::st_geometry(lines)), "MULTILINESTRING"), "LINESTRING")
  nd <- do.call(rbind, lapply(seq_len(nrow(lines)), function(i) {
    L <- as.numeric(sf::st_length(lines[i, ]))
    n <- max(2, ceiling(L / step) + 1)
    p <- sf::st_line_sample(lines[i, ], sample = seq(0, 1, length.out = n))
    xy <- sf::st_coordinates(p)[, 1:2, drop = FALSE]
    data.frame(line = i, k = seq_len(nrow(xy)), x = xy[, 1], y = xy[, 2])
  }))
  nd$id <- seq_len(nrow(nd))
  e <- do.call(rbind, lapply(split(nd, nd$line), function(z) data.frame(a = z$id[-nrow(z)], b = z$id[-1])))
  ends <- do.call(rbind, lapply(split(nd, nd$line), function(z) z[c(1, nrow(z)), ]))
  de <- as.matrix(stats::dist(ends[, c("x", "y")]))
  jj <- which(de < join & upper.tri(de), arr.ind = TRUE)
  e <- rbind(e, data.frame(a = ends$id[jj[, 1]], b = ends$id[jj[, 2]]))
  e <- e[e$a != e$b, ]
  e$w <- sqrt((nd$x[e$a] - nd$x[e$b])^2 + (nd$y[e$a] - nd$y[e$b])^2)
  g <- igraph::graph_from_data_frame(e, directed = FALSE, vertices = data.frame(name = nd$id))
  nd$comp <- igraph::components(g)$membership
  list(nodes = nd, edges = e, graph = g, crs = sf::st_crs(lines), lines = sf::st_geometry(lines))
}

#' Tiles along a line: each stretch of shore to its nearest place
#'
#' A tile map for things that lie along a line. Each place (a town, a
#' harbor, a gauge) is attached to the line where it fronts it, and every
#' stretch of the line goes to the place nearest by distance *along the
#' line*. Pieces of line with no place of their own (offshore islands) go to
#' the nearest place in a straight line.
#'
#' @param lines An `sf` object of lines, projected (meters), or a network from [line_network()].
#' @param places An `sf` object of places (points or polygons), in the same coordinate reference.
#' @param name Column of `places` naming each place.
#' @param max_dist Places farther than this (meters) from the line are left out.
#' @param frontage A place is attached to the node nearest its center among
#'   the nodes within its distance to the line plus `frontage` meters.
#' @param step,join Passed to [line_network()] when `lines` is not already a network.
#' @return A list: `network` (with `nodes` gaining `owner`, the row of the
#'   place in `places_kept`, and `dist_km`, the along-line distance to it),
#'   `places_kept` (the places used, with `tile_name`, `node`, `dshore_km` and `line_km`,
#'   the length of line in each tile), and `segments` (an `sf` object of
#'   line pieces with their `owner` and `name`).
#' @examples
#' ln <- sf::st_sf(geometry = sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(10000, 0))), crs = 32605))
#' pl <- sf::st_as_sf(data.frame(town = c("West", "East"), x = c(1000, 8000), y = 300),
#'                    coords = c("x", "y"), crs = 32605)
#' tl <- tiles_along_line(ln, pl, "town", step = 100)
#' tl$places_kept[, c("town", "line_km")]
#' @export
tiles_along_line <- function(lines, places, name, max_dist = 2000, frontage = 500, step = 200, join = 100) {
  net <- if (is.list(lines) && !inherits(lines, "sf") && all(c("nodes", "edges", "graph") %in% names(lines))) lines else line_network(lines, step, join)
  nd <- net$nodes
  places <- sf::st_transform(places, net$crs)
  ndp <- sf::st_as_sf(nd, coords = c("x", "y"), crs = net$crs)
  ln <- sf::st_union(net$lines)
  places$dshore_km <- as.numeric(sf::st_distance(places, ln)) / 1000
  places <- places[places$dshore_km <= max_dist / 1000, ]
  cen <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(places)))
  fr <- sf::st_intersects(sf::st_buffer(places, places$dshore_km * 1000 + frontage), ndp)
  used <- integer(0)
  places$node <- NA_integer_
  for (i in order(places$dshore_km)) {
    ids <- setdiff(fr[[i]], used)
    if (!length(ids)) next
    places$node[i] <- ids[which.min((nd$x[ids] - cen[i, 1])^2 + (nd$y[ids] - cen[i, 2])^2)]
    used <- c(used, places$node[i])
  }
  places <- places[!is.na(places$node), ]
  places$tile_name <- sf::st_drop_geometry(places)[[name]]
  D <- igraph::distances(net$graph, v = as.character(places$node), to = igraph::V(net$graph), weights = net$edges$w)
  nd$owner <- apply(D, 2, function(z) if (all(!is.finite(z))) NA_integer_ else which.min(z))
  nd$dist_km <- apply(D, 2, min) / 1000
  miss <- is.na(nd$owner)
  if (any(miss)) {
    tx <- nd$x[places$node]; ty <- nd$y[places$node]
    nd$owner[miss] <- vapply(which(miss), function(i) which.min((tx - nd$x[i])^2 + (ty - nd$y[i])^2), integer(1))
    nd$dist_km[miss] <- NA
  }
  e <- net$edges
  len <- tapply(e$w, factor(nd$owner[e$a], levels = seq_len(nrow(places))), sum)
  places$line_km <- ifelse(is.na(len), 0, as.numeric(len)) / 1000
  ## line pieces: runs of nodes with the same owner along each line
  segs <- do.call(rbind, lapply(split(nd, nd$line), function(z) {
    z <- z[order(z$k), ]
    r <- rle(z$owner); en <- cumsum(r$lengths); st <- en - r$lengths + 1
    do.call(rbind, lapply(seq_along(r$values), function(j) {
      idx <- st[j]:min(en[j] + 1, nrow(z))
      if (length(idx) < 2) idx <- c(idx, idx)
      sf::st_sf(owner = r$values[j], geometry = sf::st_sfc(sf::st_linestring(as.matrix(z[idx, c("x", "y")])), crs = net$crs))
    }))
  }))
  segs$name <- sf::st_drop_geometry(places)[[name]][segs$owner]
  net$nodes <- nd
  list(network = net, places_kept = places, segments = segs)
}

#' Share records among the tiles of a line
#'
#' Records seldom fall exactly on a line, and each has its own uncertainty.
#' A record is shared among tiles in proportion to the line nodes within its
#' uncertainty circle; one whose circle holds no node goes wholly to the
#' tile of the nearest node. Records at one place (within about 100 m) are
#' first reduced to one site, so a heavily collected spot counts once.
#'
#' @param records An `sf` object of points.
#' @param tiles The result of [tiles_along_line()].
#' @param radius Name of a column of `records` with each record's uncertainty
#'   in meters, or a single number for all.
#' @param min_radius,max_radius Radii are raised to `min_radius`; records
#'   with a radius above `max_radius` are dropped.
#' @param max_offshore Records farther than this (meters) from the line are dropped.
#' @param site_digits Coordinates are rounded to this many decimal degrees to
#'   group records into sites (3 is about 100 m).
#' @return A numeric vector: the (fractional) number of sites in each tile,
#'   in the order of `tiles$places_kept`; the number of sites used is in
#'   `attr(, "sites")`.
#' @export
share_in_tiles <- function(records, tiles, radius = 1000, min_radius = 200, max_radius = 10000,
                           max_offshore = 3000, site_digits = 3) {
  nd <- tiles$network$nodes
  crs <- tiles$network$crs
  ll <- sf::st_coordinates(sf::st_transform(records, 4326))
  r <- if (is.character(radius)) sf::st_drop_geometry(records)[[radius]] else rep(radius, nrow(records))
  r[is.na(r)] <- if (is.character(radius)) 1000 else radius
  r <- pmax(r, min_radius)
  p <- sf::st_transform(records, crs)
  xy <- sf::st_coordinates(p)
  ndp <- sf::st_as_sf(nd, coords = c("x", "y"), crs = crs)
  nn <- sf::st_nearest_feature(p, ndp)
  off <- sqrt((xy[, 1] - nd$x[nn])^2 + (xy[, 2] - nd$y[nn])^2)
  d <- data.frame(key = paste(round(ll[, 1], site_digits), round(ll[, 2], site_digits)),
                  X = xy[, 1], Y = xy[, 2], r = r, node = nn, off = off)
  d <- d[d$off <= max_offshore & d$r <= max_radius, ]
  d <- d[order(d$key, d$r), ]
  d <- d[!duplicated(d$key), ]
  n_t <- nrow(tiles$places_kept)
  tot <- numeric(n_t)
  for (i in seq_len(nrow(d))) {
    w <- which((nd$x - d$X[i])^2 + (nd$y - d$Y[i])^2 <= d$r[i]^2)
    if (!length(w)) w <- d$node[i]
    tot <- tot + tabulate(nd$owner[w], nbins = n_t) / length(w)
  }
  attr(tot, "sites") <- nrow(d)
  tot
}

#' Compare counts with what their size would lead us to expect
#'
#' Tiles differ in size (area, length of shore, population), so raw counts
#' cannot be compared. This spreads the total count over the tiles in
#' proportion to `size` and asks, tile by tile, whether the count is more or
#' fewer than expected by more than chance (a two-sided Poisson test, with
#' p-values adjusted for the many tiles tested).
#'
#' @param observed Counts per tile (may be fractional; they are rounded for the test).
#' @param size Size of each tile (the denominator).
#' @param alpha Significance level after adjustment.
#' @param adjust Adjustment method, passed to [stats::p.adjust()].
#' @return A data frame: `observed`, `expected`, `ratio` and `verdict`
#'   (`"more"`, `"fewer"` or `"as expected"`); the share of the total that
#'   would have to move to match the expectation is in `attr(, "dissimilarity")`.
#' @examples
#' compare_to_expected(c(30, 5, 5), c(1, 1, 1))
#' @export
compare_to_expected <- function(observed, size, alpha = 0.05, adjust = "holm") {
  e <- size / sum(size) * sum(observed)
  o <- round(observed)
  p <- pmin(1, 2 * pmin(stats::ppois(o - 1, e, lower.tail = FALSE), stats::ppois(o, e)))
  pa <- stats::p.adjust(p, adjust)
  out <- data.frame(observed = observed, expected = e, ratio = ifelse(e > 0, observed / e, NA),
                    verdict = ifelse(pa < alpha, ifelse(o > e, "more", "fewer"), "as expected"))
  attr(out, "dissimilarity") <- sum(abs(observed - e)) / (2 * sum(observed))
  out
}

#' Distance along a line network from an origin
#'
#' Unrolls a line (a coast, a river) so that it can be drawn straight: the
#' distance of every node from the node nearest `origin`, measured along the
#' network. Nodes in other pieces of the network get `NA`.
#'
#' @param network A network from [line_network()] (or `tiles$network`).
#' @param origin Longitude and latitude of the starting point.
#' @return The node table with a column `pos_km`.
#' @export
unroll_line <- function(network, origin) {
  nd <- network$nodes
  ll <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(nd, coords = c("x", "y"), crs = network$crs), 4326))
  o <- which.min((ll[, 1] - origin[1])^2 + (ll[, 2] - origin[2])^2)
  piece <- nd$id[nd$comp == nd$comp[o]]
  nd$pos_km <- NA_real_
  nd$pos_km[piece] <- as.numeric(igraph::distances(network$graph, v = as.character(nd$id[o]), to = as.character(piece),
                                                   weights = network$edges$w)) / 1000
  nd
}
