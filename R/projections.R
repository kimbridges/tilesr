## ---- World projections (chapter 8) ------------------------------------------------------

#' Circles of equal size on the globe
#'
#' Geodesic circles (buffers on the sphere) of one radius, centered on a grid
#' of points or on given points. Drawn on a world map they show how a
#' projection distorts area and shape: on the globe they are all the same.
#'
#' @param lon,lat Centers in degrees.
#' @param radius_km Radius in km.
#' @param max_cells Detail of the circle outlines (passed to `sf::st_buffer`).
#' @return An `sf` object of polygons in EPSG:4326.
#' @examples
#' g <- expand.grid(lon = seq(-150, 150, 30), lat = c(-60, -30, 0, 30, 60))
#' \donttest{circ <- geodesic_circles(g$lon, g$lat)}
#' @export
geodesic_circles <- function(lon, lat, radius_km = 1000, max_cells = 2000) {
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)))
  suppressMessages(sf::sf_use_s2(TRUE))
  sf::st_buffer(sf::st_as_sf(data.frame(lon = lon, lat = lat), coords = c("lon", "lat"), crs = 4326),
                dist = radius_km * 1000, max_cells = max_cells)
}

#' Trim world layers to a latitude band
#'
#' Clips layers in EPSG:4326 to latitudes `south` to `north` (planar
#' geometry), as needed before Mercator, which cannot show the poles.
#'
#' @param x An `sf` object in EPSG:4326.
#' @param south,north Latitude limits.
#' @return The clipped `sf` object.
#' @export
trim_latitudes <- function(x, south = -80, north = 84) {
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)))
  suppressMessages(sf::sf_use_s2(FALSE))
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = -180, ymin = south, xmax = 180, ymax = north), crs = 4326))
  suppressWarnings(suppressMessages(sf::st_intersection(sf::st_make_valid(x), box)))
}

#' Figure: a world map in any projection
#'
#' A world map with optional highlighted countries and equal-size circles,
#' in the projection `crs`. With `lon0`, the map is centered on that
#' meridian: the countries are split along the opposite meridian
#' (`sf::st_break_antimeridian`), and the map's outline is drawn as a sea
#' background. Use it to compare projections, or to see what lies at the
#' edges of a map and what lies in its middle.
#'
#' @param world An `sf` object of countries in EPSG:4326 (e.g. from
#'   `rnaturalearth::ne_countries()`), already trimmed if the projection
#'   needs it ([trim_latitudes()]).
#' @param crs Projection, as a PROJ string or EPSG code. With `lon0`, a PROJ
#'   name such as `"eqearth"`, completed as `+proj=<name> +lon_0=<lon0>`.
#' @param highlight Optional logical vector, or a named character vector
#'   giving each country's highlight group (NA for none).
#' @param fill Named colors for the highlight groups (or `TRUE`).
#' @param circles Optional `sf` circles from [geodesic_circles()].
#' @param points Optional `sf` points to mark (e.g. a city).
#' @param graticule Draw a graticule (meridians every 30, parallels every 20 degrees)?
#' @param lon0 Optional central meridian.
#' @param title,subtitle,tag Labels.
#' @param legend Show the highlight legend?
#' @param dots Mark each highlighted polygon with a dot as well, so that
#'   small islands can be seen (logical `highlight` only).
#' @return A ggplot object.
#' @export
fig_world <- function(world, crs = "EPSG:8857", highlight = NULL, fill = c("#fdae61", "#2b83ba"), circles = NULL, points = NULL,
                      graticule = TRUE, lon0 = NULL, title = NULL, subtitle = NULL, tag = NULL, legend = TRUE, dots = FALSE) {
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)))
  suppressMessages(sf::sf_use_s2(FALSE))
  W <- world
  if (!is.null(highlight)) W$hl <- highlight
  bg <- NULL
  if (!is.null(lon0)) {
    W <- suppressWarnings(sf::st_break_antimeridian(sf::st_make_valid(W), lon_0 = lon0))
    crs <- sprintf("+proj=%s +lon_0=%g", crs, lon0)
    bg <- sf::st_sfc(sf::st_polygon(list(cbind(c(rep(lon0 - 179.999, 181), rep(lon0 + 179.999, 181), lon0 - 179.999),
                                               c(seq(-90, 90, 1), seq(90, -90, -1), -90)))), crs = 4326)
  }
  g <- ggplot()
  if (!is.null(bg)) g <- g + geom_sf(data = bg, fill = "#f4f8fb", colour = "grey70", linewidth = 0.3)
  if (graticule && is.null(lon0)) {
    bb <- sf::st_bbox(world)
    g <- g + geom_sf(data = sf::st_graticule(sf::st_as_sfc(bb), lat = seq(-60, 80, 20), lon = seq(-180, 180, 30)), colour = "grey88", linewidth = 0.2)
  }
  if (is.null(highlight)) {
    g <- g + geom_sf(data = W, fill = "grey85", colour = "white", linewidth = 0.05)
  } else if (is.logical(highlight)) {
    g <- g + geom_sf(data = W, aes(fill = .data$hl), colour = "white", linewidth = 0.05) +
      scale_fill_manual(values = c(`FALSE` = "grey85", `TRUE` = unname(fill[1])), guide = "none")
    if (dots) g <- g + geom_sf(data = suppressWarnings(sf::st_point_on_surface(sf::st_cast(W[W$hl, ], "POLYGON"))), colour = unname(fill[1]), size = 0.7)
  } else {
    g <- g + geom_sf(data = W, fill = "grey85", colour = "white", linewidth = 0.05) +
      geom_sf(data = W[!is.na(W$hl), ], aes(fill = .data$hl), colour = NA) +
      scale_fill_manual(values = fill, name = NULL, guide = if (legend) "legend" else "none")
  }
  if (!is.null(circles)) g <- g + geom_sf(data = circles, fill = NA, colour = "#b2182b", linewidth = 0.35)
  if (!is.null(points)) g <- g + geom_sf(data = points, size = 1.4, colour = "#b2182b")
  # limits from the projected layers themselves, so nothing near the poles is cut off
  lay <- c(list(sf::st_geometry(W)), if (!is.null(circles)) list(sf::st_geometry(circles)), if (!is.null(bg)) list(bg))
  bb <- do.call(rbind, lapply(lay, function(l) as.numeric(sf::st_bbox(sf::st_transform(l, crs)))))
  g + coord_sf(crs = crs, datum = NA, expand = FALSE, xlim = c(min(bb[, 1]), max(bb[, 3])), ylim = c(min(bb[, 2]), max(bb[, 4]))) +
    labs(tag = tag, title = title, subtitle = subtitle) + theme_void(base_size = 8) +
    theme(legend.position = "bottom", legend.text = element_text(size = 7), plot.title = element_text(size = 8.5, face = "bold"),
          plot.subtitle = element_text(size = 7, colour = "grey30"), plot.tag = element_text(face = "bold", size = 9))
}

#' Animation: one projection morphing into another
#'
#' Every vertex of the layers is projected both ways; the frames interpolate
#' between the two maps (both scaled to the same width), hold, and morph
#' back. Writes a GIF (gifski) and, if the av package is installed, an MP4.
#'
#' @param layers A named list of `sf` layers in EPSG:4326, drawn in order.
#'   Names give the style: `"land"`, `"circle"`, or any other name, colored
#'   from `colors`. Polygons are densified to 1-degree steps.
#' @param from,to The two projections.
#' @param file Output file without extension.
#' @param colors Named fill colors for the layers (circles are outlined).
#' @param labels Three frame titles: at `from`, between, at `to`.
#' @param note A line of text at the foot of every frame.
#' @param n,hold Frames in each morph and frames held at each end.
#' @param width,height Frame size in pixels.
#' @param frames_dir Folder for the frames (emptied first).
#' @return The paths of the files written, invisibly.
#' @export
morph_projections <- function(layers, from = "+proj=merc", to = "EPSG:8857", file,
                              colors = c(land = "grey80"), labels = c("From", "Morphing", "To"), note = NULL,
                              n = 40, hold = 18, width = 1100, height = 1000, frames_dir = file.path(tempdir(), "morph_frames")) {
  if (!requireNamespace("gifski", quietly = TRUE)) stop("morph_projections() needs the gifski package.", call. = FALSE)
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)))
  suppressMessages(sf::sf_use_s2(FALSE))
  dir.create(frames_dir, showWarnings = FALSE, recursive = TRUE); unlink(list.files(frames_dir, full.names = TRUE))
  rings <- function(g, tag) {
    g <- sf::st_set_crs(sf::st_segmentize(sf::st_set_crs(sf::st_geometry(g), NA), dfMaxLength = 1), 4326)
    g <- sf::st_cast(g, "MULTIPOLYGON")
    cc <- sf::st_coordinates(g)
    k <- if ("L3" %in% colnames(cc)) paste(cc[, "L3"], cc[, "L2"], cc[, "L1"]) else paste(cc[, "L2"], cc[, "L1"])
    data.frame(lon = cc[, 1], lat = cc[, 2], id = paste(tag, k), kind = tag)
  }
  A <- do.call(rbind, lapply(names(layers), function(nm) rings(layers[[nm]], nm)))
  GL <- rbind(do.call(rbind, lapply(seq(-180, 180, 30), function(l) data.frame(lon = l, lat = seq(-80, 84, 1), id = paste("mer", l), kind = "grat"))),
              do.call(rbind, lapply(seq(-60, 80, 20), function(p) data.frame(lon = seq(-180, 180, 1), lat = p, id = paste("par", p), kind = "grat"))))
  A <- rbind(GL, A); ll <- cbind(A$lon, A$lat)
  nrm <- function(P) P * 2 / diff(range(P[, 1]))
  M <- nrm(sf::sf_project("EPSG:4326", from, ll)); E <- nrm(sf::sf_project("EPSG:4326", to, ll))
  yl <- range(rbind(M, E)[, 2]) + c(-0.02, 0.06)
  ease <- function(t) t * t * (3 - 2 * t)
  ss <- c(rep(0, hold), ease(seq(0, 1, length.out = n)), rep(1, hold), ease(seq(1, 0, length.out = n)))
  ttl <- ifelse(ss < 0.02, labels[1], ifelse(ss > 0.98, labels[3], labels[2]))
  ids <- split(seq_len(nrow(A)), factor(A$id, levels = unique(A$id)))
  kinds <- vapply(ids, function(i) A$kind[i[1]], "")
  files <- sprintf("%s/f%03d.png", frames_dir, seq_along(ss))
  for (f in seq_along(ss)) {
    P <- (1 - ss[f]) * M + ss[f] * E
    grDevices::png(files[f], width = width, height = height, res = 110, bg = "white"); graphics::par(mar = c(0.5, 0.5, 3, 0.5))
    graphics::plot.new(); graphics::plot.window(xlim = c(-1.02, 1.02), ylim = yl, asp = 1)
    for (k in seq_along(ids)) {
      i <- ids[[k]]
      if (kinds[k] == "grat") graphics::lines(P[i, 1], P[i, 2], col = "grey88", lwd = 0.8)
      else if (kinds[k] == "circle") graphics::polygon(P[i, 1], P[i, 2], border = "#b2182b", lwd = 1.2)
      else graphics::polygon(P[i, 1], P[i, 2], col = colors[[kinds[k]]], border = NA)
    }
    graphics::title(main = ttl[f], cex.main = 1.25, font.main = 2)
    if (!is.null(note)) graphics::mtext(note, side = 1, line = -0.5, cex = 0.75, col = "grey30")
    grDevices::dev.off()
  }
  out <- paste0(file, ".gif")
  gifski::gifski(files, out, width = width, height = height, delay = 0.06, loop = TRUE, progress = FALSE)
  if (requireNamespace("av", quietly = TRUE)) { av::av_encode_video(files, paste0(file, ".mp4"), framerate = 16, verbose = FALSE); out <- c(out, paste0(file, ".mp4")) }
  invisible(out)
}

#' A great circle, all the way around the Earth
#'
#' @param a,b Two points on the circle, `c(lon, lat)`; the circle starts at `a`.
#' @param n Number of points.
#' @param tick_km Spacing of tick points along the circle (km), or NULL.
#' @return A list: `line` (matrix of lon/lat) and `ticks` (matrix, or NULL).
#' @export
great_circle <- function(a, b, n = 4001, tick_km = 2000) {
  if (!requireNamespace("geosphere", quietly = TRUE)) stop("great_circle() needs the geosphere package.", call. = FALSE)
  circ <- 2 * base::pi * 6378137; b0 <- geosphere::bearing(a, b)
  list(line = geosphere::destPoint(a, b0, seq(0, circ, length.out = n)),
       ticks = if (is.null(tick_km)) NULL else geosphere::destPoint(a, b0, seq(0, circ - 1, by = tick_km * 1000)))
}

#' Figure: a route on a world map
#'
#' A line (e.g. from [great_circle()]) with tick marks at equal distances,
#' drawn on a world map in projection `crs`. Unequal gaps between the ticks
#' show how the projection stretches the route.
#'
#' @param land An `sf` or `sfc` land layer in EPSG:4326.
#' @param route A list with `line` and `ticks` (lon/lat matrices).
#' @param points Optional data frame of `lon`, `lat` to mark.
#' @param crs Projection.
#' @param latlim Map limited to these latitudes north and south.
#' @param subtitle Panel subtitle.
#' @param colour Color of the route.
#' @return A ggplot object, with `attr(, "stretch")`: the longest gap between
#'   ticks divided by the shortest (gaps across the map's edge left out).
#' @export
fig_world_route <- function(land, route, points = NULL, crs = "EPSG:8857", latlim = 90, subtitle = NULL, colour = "#b2182b") {
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old))); suppressMessages(sf::sf_use_s2(FALSE))
  box <- sf::st_as_sfc(sf::st_bbox(c(xmin = -180, ymin = -latlim, xmax = 180, ymax = latlim), crs = 4326))
  sq <- seq(-latlim, latlim, length.out = 181); lo <- seq(-180, 180, by = 1)
  frame <- sf::st_sfc(sf::st_polygon(list(rbind(cbind(lo, -latlim), cbind(180, sq), cbind(rev(lo), latlim), cbind(-180, rev(sq)), c(-180, -latlim)))), crs = 4326)
  m <- route$line; ln <- data.frame(lon = m[, 1], lat = m[, 2], grp = cumsum(c(FALSE, abs(diff(m[, 1])) > 180)))
  ln <- ln[abs(ln$lat) <= latlim, ]
  lsf <- sf::st_sfc(lapply(split(ln, ln$grp), function(z) sf::st_linestring(as.matrix(z[, 1:2]))), crs = 4326)
  tk <- sf::st_as_sf(as.data.frame(route$ticks), coords = c("lon", "lat"), crs = 4326)
  g <- ggplot() + geom_sf(data = sf::st_transform(frame, crs), fill = "#e8f1f7", colour = "grey60", linewidth = 0.2) +
    geom_sf(data = sf::st_transform(suppressWarnings(suppressMessages(sf::st_intersection(land, box))), crs), fill = "#7a9a6b", colour = NA) +
    geom_sf(data = sf::st_transform(lsf, crs), colour = colour, linewidth = 0.6) +
    geom_sf(data = sf::st_transform(tk, crs), shape = 21, fill = "white", colour = colour, size = 1.1, stroke = 0.5)
  if (!is.null(points)) g <- g + geom_sf(data = sf::st_transform(sf::st_as_sf(points, coords = c("lon", "lat"), crs = 4326), crs), colour = colour, size = 1.5)
  g <- g + coord_sf(crs = crs, datum = NA, expand = FALSE) + labs(subtitle = subtitle) + theme_void(base_size = 8) +
    theme(plot.subtitle = element_text(size = 7.5, face = "bold", lineheight = 1.05))
  xy <- sf::st_coordinates(sf::st_transform(tk, crs)); d <- sqrt(rowSums(diff(xy)^2)); d <- d[d < 1e7]
  attr(g, "stretch") <- max(d) / min(d)
  g
}
