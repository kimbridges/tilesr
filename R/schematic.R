## ---- A schematic place: invented points and districts ---------------------------------

#' Invented points for schematic maps
#'
#' A square of side `size` meters with points scattered about a regular
#' grid, each with a category and a value. Used in the document to draw the
#' four kinds of map side by side (chapter 1) and in the decision tree
#' (chapter 9). Handy for trying any function in this package without data.
#'
#' The value rises from west to east with a wave from south to north; the
#' category follows the same pattern (A in the west, B in the north-east,
#' C in the south-east), so tiles, choropleths and surfaces can be compared.
#'
#' @param n_side Points per side of the grid (`n_side^2` points in all).
#' @param jitter How far each point may move from its grid position, as a
#'   fraction of `size`.
#' @param size Side of the square, in meters.
#' @param seed Random seed, so the same points come back each time.
#' @return An `sf` object of points with columns `category` (factor) and
#'   `value`, in an arbitrary projected coordinate reference (meters).
#' @seealso [schematic_districts()], [schematic_frame()]
#' @examples
#' pts <- schematic_points()
#' plot(pts["value"], pch = 19)
#' @export
schematic_points <- function(n_side = 4, jitter = 0.08, size = 1000, seed = 11) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  g <- expand.grid(i = seq_len(n_side) - 1, j = seq_len(n_side) - 1)
  n <- nrow(g)
  x <- (g$i + 0.5) / n_side + stats::runif(n, -jitter, jitter)
  y <- (g$j + 0.5) / n_side + stats::runif(n, -jitter, jitter)
  d <- data.frame(x = x * size, y = y * size,
                  category = factor(ifelse(x < 0.42, "A", ifelse(y > 0.5, "B", "C"))),
                  value = 10 + 8 * x + 4 * sin(3 * y))
  sf::st_as_sf(d, coords = c("x", "y"), crs = 32605)
}

#' The square frame of the schematic place
#'
#' @inheritParams schematic_points
#' @return An `sfc` polygon.
#' @export
schematic_frame <- function(size = 1000) {
  sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)) * size)), crs = 32605)
}

#' Invented districts for schematic maps
#'
#' Four irregular districts covering the schematic square, drawn without
#' regard to the points, as administrative areas usually are.
#'
#' @inheritParams schematic_points
#' @return An `sf` object of four polygons with a column `district`.
#' @examples
#' plot(sf::st_geometry(schematic_districts()))
#' plot(sf::st_geometry(schematic_points()), add = TRUE, pch = 19)
#' @export
schematic_districts <- function(size = 1000) {
  poly <- function(...) sf::st_polygon(list(rbind(...) * size))
  sf::st_sf(district = c("SW", "SE", "NW", "NE"), geometry = sf::st_sfc(
    poly(c(0, 0), c(0.45, 0), c(0.52, 0.30), c(0.40, 0.55), c(0, 0.48), c(0, 0)),
    poly(c(0.45, 0), c(1, 0), c(1, 0.42), c(0.62, 0.50), c(0.52, 0.30), c(0.45, 0)),
    poly(c(0, 0.48), c(0.40, 0.55), c(0.48, 1), c(0, 1), c(0, 0.48)),
    poly(c(0.40, 0.55), c(0.52, 0.30), c(0.62, 0.50), c(1, 0.42), c(1, 1), c(0.48, 1), c(0.40, 0.55)),
    crs = 32605))
}
