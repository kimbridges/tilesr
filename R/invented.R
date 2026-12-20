#' An invented terrain
#'
#' A smooth, random elevation surface over the area of a set of features,
#' for a map that needs relief but must not reveal where it is. It's made
#' by adding random fields at three scales, each interpolated smoothly; the
#' middle field is folded (its absolute value subtracted), which cuts
#' winding valleys into the hills. The sum is stretched to the range asked
#' for. The same seed gives the same terrain.
#'
#' @param x An `sf` object (points or areas) in projected or local
#'   coordinates (meters).
#' @param buffer Margin around the features (meters).
#' @param cell Cell size of the surface (meters).
#' @param low,high Lowest and highest elevation (meters).
#' @param scales Sizes of the three random fields (meters), coarse to fine.
#' @param weights How much each field contributes (the middle one as valleys).
#' @param seed Random seed.
#' @return A `terra::SpatRaster` of elevation, in the coordinates of `x`.
#' @examples
#' v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
#' dem <- invented_terrain(v)
#' terra::plot(hillshade(dem))
#' @export
invented_terrain <- function(x, buffer = 4500, cell = 30, low = 150, high = 300,
                             scales = c(9000, 3000, 900), weights = c(1, 0.6, 0.04), seed = 1) {
  b <- sf::st_bbox(x)
  e <- terra::ext(b[["xmin"]] - buffer, b[["xmax"]] + buffer, b[["ymin"]] - buffer, b[["ymax"]] + buffer)
  crs <- sf::st_crs(x); crs <- if (is.na(crs)) "" else crs$wkt
  r <- terra::rast(e, resolution = cell, crs = crs)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  z <- terra::init(r, 0)
  for (i in seq_along(scales)) {
    coarse <- terra::rast(terra::ext(e$xmin - 2 * scales[i], e$xmax + 2 * scales[i], e$ymin - 2 * scales[i], e$ymax + 2 * scales[i]),
                          resolution = scales[i], crs = crs)
    terra::values(coarse) <- stats::rnorm(terra::ncell(coarse))
    f <- terra::resample(coarse, r, method = "cubicspline")
    z <- if (i == 2) z - weights[i] * abs(f) else z + weights[i] * f
  }
  z <- terra::focal(z, w = 5, fun = mean, na.policy = "omit")
  rg <- terra::global(z, range, na.rm = TRUE)
  z <- low + (z - rg[1, 1]) / (rg[1, 2] - rg[1, 1]) * (high - low)
  names(z) <- "elevation"
  z
}

#' Invented areas that keep each point in its group
#'
#' Draws irregular areas, like administrative districts, around groups of
#' points: each point ends up inside the area of its own group, but the
#' borders are invented. Use it to keep a choropleth's grouping when the
#' real borders would reveal the place. Borders follow the nearest point,
#' measured in a randomly warped space, so they wander the way drawn
#' borders do instead of running straight between points.
#'
#' @param x An `sf` object of points in projected or local coordinates
#'   (meters).
#' @param group Name of the column of `x` that gives each point's area.
#' @param buffer How far the areas reach beyond the points (meters).
#' @param warp How far borders wander (meters).
#' @param cell Grid cell used to draw the areas (meters).
#' @param seed Random seed.
#' @return An `sf` object of polygons with a column `area_name`, one row
#'   per group.
#' @examples
#' v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
#' d <- invented_areas(v, "district")
#' plot(sf::st_geometry(d)); plot(sf::st_geometry(v), add = TRUE)
#' @export
invented_areas <- function(x, group, buffer = 2500, warp = 1200, cell = 100, seed = 1) {
  g <- as.character(x[[group]])
  xy <- sf::st_coordinates(x)[, 1:2, drop = FALSE]
  b <- sf::st_bbox(x); pad <- buffer + 2 * warp
  e <- terra::ext(b[["xmin"]] - pad, b[["xmax"]] + pad, b[["ymin"]] - pad, b[["ymax"]] + pad)
  crs <- sf::st_crs(x); crs_t <- if (is.na(crs)) "" else crs$wkt
  r <- terra::rast(e, resolution = cell, crs = crs_t)
  P <- terra::crds(r)
  field <- function(s) {
    coarse <- terra::rast(terra::ext(e$xmin - 2 * s, e$xmax + 2 * s, e$ymin - 2 * s, e$ymax + 2 * s), resolution = s, crs = crs_t)
    terra::values(coarse) <- stats::rnorm(terra::ncell(coarse))
    f <- terra::resample(coarse, r, method = "cubicspline")
    v <- terra::values(f)[, 1]; v / stats::sd(v)
  }
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  du <- field(4000) + 0.35 * field(1200); dv <- field(4000) + 0.35 * field(1200)
  hull <- sf::st_convex_hull(sf::st_union(sf::st_geometry(x)))
  for (w in warp * c(1, 0.8, 0.6, 0.4, 0.2, 0)) {
    Q <- cbind(P[, 1] + w * du / 1.4, P[, 2] + w * dv / 1.4)
    nn <- vapply(seq_len(nrow(Q)), function(i) which.min((xy[, 1] - Q[i, 1])^2 + (xy[, 2] - Q[i, 2])^2), 1L)
    ## the outline: within `buffer` of the hull, measured in the warped space
    dh <- as.numeric(sf::st_distance(sf::st_as_sf(data.frame(X = Q[, 1], Y = Q[, 2]), coords = c("X", "Y"), crs = crs), hull))
    a <- match(g[nn], unique(g)); a[dh > buffer] <- NA
    A <- r; terra::values(A) <- a
    A <- terra::focal(A, w = 5, fun = "modal", na.policy = "omit", na.rm = TRUE)
    M <- r; terra::values(M) <- ifelse(is.na(a), NA, 1)
    A <- terra::mask(A, M)
    got <- terra::extract(A, xy)[, 1]
    if (all(!is.na(got) & unique(g)[got] == g)) break
  }
  p <- sf::st_as_sf(terra::as.polygons(A))
  names(p)[1] <- "id"
  p$area_name <- unique(g)[p$id]
  p <- sf::st_buffer(sf::st_buffer(sf::st_make_valid(p), cell), -cell)
  p <- sf::st_make_valid(sf::st_simplify(p, dTolerance = cell))
  p <- sf::st_make_valid(sf::st_difference(p))     # no overlaps after smoothing
  p <- p[order(p$area_name), c("area_name")]
  sf::st_crs(p) <- crs
  p
}

#' A coordinate reference for data on a local grid
#'
#' Some data are kept on a local grid, in meters east and north of an
#' arbitrary origin, so that they don't reveal where they are (see
#' [villages]). Functions that need a projected coordinate reference can use
#' this one: a transverse Mercator whose origin is the grid's origin. Within
#' a few hundred kilometers of the origin, distances and areas in it are
#' true to well under 0.1%.
#'
#' @return An `sf` `crs` object.
#' @examples
#' v <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
#' @export
local_crs <- function() {
  sf::st_crs("+proj=tmerc +lat_0=0 +lon_0=0 +k=1 +x_0=0 +y_0=0 +ellps=WGS84 +units=m +no_defs")
}
