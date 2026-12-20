#' A perspective drawing of terrain in hachures
#'
#' Draws an elevation grid as a line drawing in perspective, in the manner
#' of the hand-drawn relief views made before computed hill shading. The
#' surface is smoothed and cut into levels at a fixed interval; each level
#' becomes a raised, white terrace, and short strokes run from the edge of
#' each level straight down the steepest slope to the level below
#' (hachures). Terraces are drawn from the coast up, so nearer slopes hide
#' what lies behind them. Broad flat areas, which have no slope to follow,
#' are left white.
#'
#' Every choice the hand drawing made once and for all is a parameter:
#' where the viewer stands, how high, how much the relief is exaggerated,
#' how far apart the levels and the strokes are, and how much the surface
#' is simplified first.
#'
#' @param dem A projected `terra::SpatRaster` of elevation (meters), such as
#'   [prepare_dem()] gives with `sea = NULL`. Cells that are `NA` or at or
#'   below 0 are the sea.
#' @param interval Height between levels (meters).
#' @param cell Size of the grid cells the surface is resampled to (meters).
#' @param smooth Width of the moving-average window that simplifies the
#'   surface (cells; odd).
#' @param spacing Distance between strokes along each level (meters).
#' @param azimuth Direction the viewer looks, degrees clockwise from north
#'   (67.5 looks east-northeast, so the viewer stands to the
#'   west-southwest).
#' @param angle Height of the view above the horizon (degrees).
#' @param exaggeration Vertical exaggeration.
#' @param max_length Strokes that travel farther than this before reaching
#'   the level below (meters) are dropped.
#' @param every Keep one point in this many along each stroke's path.
#' @param min_area Smallest terrace drawn (square meters).
#' @param linewidth Width of the strokes.
#' @param coast Width of the coastline.
#' @param contour_colour,contour_width Outline of each terrace above the
#'   coast; `contour_colour = NA` leaves them out.
#' @param places Optional data frame of `name`, `lon`, `lat` (decimal
#'   degrees) to label; each label stands `label_height` meters above the
#'   smoothed surface.
#' @param label_height Height of the labels above the surface (meters).
#' @return A ggplot object. Its attribute `"counts"` gives the number of
#'   levels and strokes.
#' @examples
#' \dontrun{
#' island <- sf::st_as_sfc(sf::st_bbox(c(xmin = -156.1, ymin = 18.9,
#'                                       xmax = -154.8, ymax = 20.3), crs = 4326))
#' dem <- get_dem(sf::st_transform(island, "EPSG:32605"), zoom = 11)
#' dem <- prepare_dem(dem, "EPSG:32605", trim = 0, sea = NULL)
#' g <- hachure_view(dem)
#' ggplot2::ggsave("hachures.png", g, width = 9, height = 6, dpi = 220)
#' }
#' @export
hachure_view <- function(dem, interval = 300, cell = 300, smooth = 9, spacing = 700,
                         azimuth = 67.5, angle = 27, exaggeration = 4,
                         max_length = 25000, every = 6, min_area = 1e6,
                         linewidth = 0.16, coast = 0.35, contour_colour = "grey60", contour_width = 0.1,
                         places = NULL, label_height = 700) {
  D <- dem
  f <- max(1, round(cell / terra::res(D)[1]))
  if (f > 1) D <- terra::aggregate(D, f, mean, na.rm = TRUE)
  D[is.na(D)] <- -50
  S <- terra::focal(D, w = smooth, fun = mean, na.policy = "omit")
  S[D <= 0] <- -50                                   # keep the coastline where the sea is
  r <- terra::res(S)[1]
  top <- max(terra::values(S), na.rm = TRUE)
  if (!is.finite(top) || top < interval) stop("hachure_view(): the surface is lower than one interval.", call. = FALSE)
  levels <- seq(0, top, by = interval)

  ## the area above each level, as simplified polygons
  above <- lapply(levels, function(L) {
    b <- S >= L; b[!b] <- NA
    p <- sf::st_as_sf(terra::as.polygons(b)); if (!nrow(p)) return(NULL)
    g <- sf::st_union(sf::st_make_valid(p))
    g <- sf::st_buffer(sf::st_buffer(g, 4 * r / 3), -4 * r / 3)
    g <- sf::st_make_valid(sf::st_simplify(g, dTolerance = r / 2))
    g <- g[!sf::st_is_empty(g)]; if (!length(g)) return(NULL)
    pp <- sf::st_cast(sf::st_sf(geometry = g), "POLYGON")
    pp <- pp[as.numeric(sf::st_area(pp)) > min_area, ]
    if (nrow(pp)) pp else NULL
  })
  keep <- !vapply(above, is.null, logical(1)); above <- above[keep]; levels <- levels[keep]

  ## orthographic view: the viewer looks toward `azimuth`, `angle` degrees down
  a <- azimuth * base::pi / 180; ph <- angle * base::pi / 180
  proj_xy <- function(xy, z) cbind(X = xy[, 1] * cos(a) - xy[, 2] * sin(a),
                                   Y = (xy[, 1] * sin(a) + xy[, 2] * cos(a)) * sin(ph) + z * exaggeration * cos(ph))
  proj_geom <- function(g, z) {
    cc <- sf::st_coordinates(g); L <- grep("^L", colnames(cc))
    data.frame(proj_xy(cc[, 1:2], z), grp = do.call(paste, c(as.data.frame(cc[, L, drop = FALSE]), sep = ".")))
  }

  ## hachures: from points spaced along each level's edge, follow the steepest
  ## descent of the smoothed surface down to the level below
  asp <- terra::terrain(S, v = "aspect", unit = "radians")
  U <- sin(asp); V <- cos(asp)                          # downhill direction (east, north)
  stepm <- r / 2
  strokes <- vector("list", length(levels))
  for (k in seq_along(levels)[-1]) {
    up <- sf::st_boundary(sf::st_geometry(above[[k]]))
    ul <- sf::st_cast(sf::st_cast(sf::st_union(up), "MULTILINESTRING"), "LINESTRING")
    pts <- sf::st_cast(sf::st_line_sample(ul, density = 1 / spacing), "POINT")
    if (!length(pts)) next
    P0 <- sf::st_coordinates(pts)[, 1:2, drop = FALSE]; P <- P0; on <- rep(TRUE, nrow(P))
    trail <- list(cbind(id = seq_len(nrow(P)), P))
    for (it in 1:400) {
      if (!any(on)) break
      idx <- which(on)
      u <- terra::extract(U, P[idx, , drop = FALSE], method = "bilinear")[, 1]
      v <- terra::extract(V, P[idx, , drop = FALSE], method = "bilinear")[, 1]
      n <- sqrt(u^2 + v^2); bad <- is.na(n) | n < 1e-6
      P[idx[!bad], 1] <- P[idx[!bad], 1] + stepm * u[!bad] / n[!bad]
      P[idx[!bad], 2] <- P[idx[!bad], 2] + stepm * v[!bad] / n[!bad]
      on[idx[bad]] <- FALSE
      z <- terra::extract(S, P[on, , drop = FALSE], method = "bilinear")[, 1]
      on[which(on)[is.na(z) | z <= levels[k - 1]]] <- FALSE
      if (it %% every == 0 || !any(on)) trail[[length(trail) + 1]] <- cbind(id = seq_len(nrow(P)), P)
    }
    trail[[length(trail) + 1]] <- cbind(id = seq_len(nrow(P)), P)
    Tr <- as.data.frame(do.call(rbind, trail)); names(Tr) <- c("id", "x", "y")
    Tr <- Tr[!duplicated(Tr), ]
    d <- sqrt(rowSums((P - P0)^2)); keep_id <- which(d > 0 & d < max_length)
    Tr <- Tr[Tr$id %in% keep_id, ]
    if (!nrow(Tr)) next
    z <- terra::extract(S, as.matrix(Tr[, c("x", "y")]), method = "bilinear")[, 1]
    z <- pmin(pmax(ifelse(is.na(z), levels[k - 1], z), levels[k - 1]), levels[k])
    strokes[[k]] <- data.frame(proj_xy(as.matrix(Tr[, c("x", "y")]), z), grp = Tr$id)
  }

  ## draw: each terrace (white, outlined), then the strokes from the level above down to it
  g <- ggplot() + coord_equal() + theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA))
  for (k in seq_along(levels)) {
    P <- proj_geom(sf::st_geometry(above[[k]]), levels[k])
    g <- g + geom_polygon(data = P, aes(.data$X, .data$Y, group = .data$grp), fill = "white",
                          colour = if (k == 1) "grey10" else contour_colour, linewidth = if (k == 1) coast else contour_width)
    if (k < length(levels) && !is.null(strokes[[k + 1]]))
      g <- g + geom_path(data = strokes[[k + 1]], aes(.data$X, .data$Y, group = .data$grp), linewidth = linewidth, colour = "grey10")
  }
  if (!is.null(places)) {
    v <- terra::project(terra::vect(places, geom = c("lon", "lat"), crs = "EPSG:4326"), terra::crs(S))
    xy <- terra::crds(v)
    z <- pmax(terra::extract(S, xy, method = "bilinear")[, 1], 0, na.rm = TRUE)
    L <- data.frame(proj_xy(xy, z), name = places$name)
    L$Yl <- proj_xy(xy, z + label_height)[, 2]
    g <- g + geom_segment(data = L, aes(.data$X, .data$Y, xend = .data$X, yend = .data$Yl), linewidth = 0.25, colour = "#b2182b") +
      geom_point(data = L, aes(.data$X, .data$Y), size = 0.8, colour = "#b2182b") +
      geom_label(data = L, aes(.data$X, .data$Yl, label = .data$name), size = 2.4, vjust = 0, label.size = 0,
                 fill = grDevices::adjustcolor("white", 0.8), lineheight = 0.9)
  }
  attr(g, "counts") <- c(levels = length(levels),
                         strokes = sum(vapply(strokes, function(s) if (is.null(s)) 0L else length(unique(s$grp)), 1L)))
  g
}
