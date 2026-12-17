## ---- Areas (choropleths) ----------------------------------------------------------

#' Summarize points within fixed areas
#'
#' A choropleth's step: pour the points into areas drawn before the data
#' (counties, subdistricts, a grid) and summarize each area. With `value =
#' NULL` the summary is a count. A count needs a denominator before areas of
#' different size can be compared; give one as `denominator`, either
#' `"area_km2"` or the name of a column of `areas` (population, shoreline
#' length...).
#'
#' Each point goes to the area that contains it; points in no area are
#' dropped, and areas with no points get `n = 0`.
#'
#' @param points An `sf` object of points.
#' @param areas An `sf` object of polygons, in the same coordinate reference
#'   as `points` (or one it can be transformed to).
#' @param value Name of a numeric column of `points` to summarize, or `NULL` to count.
#' @param fun Summary function for `value` (default `mean`).
#' @param denominator `NULL`, `"area_km2"`, or the name of a numeric column of
#'   `areas`. `"area_km2"` uses a column of that name if `areas` has one (an area
#'   measured from better data), otherwise the area of the polygons.
#' @param per Multiplier for the rate (e.g. 1000 for "per 1,000 people").
#' @param by Optional name of a column of `areas` whose rows are parts of one
#'   area (an island, a climate zone in many pieces). Each part then carries
#'   the whole area's `n`, `stat`, `denom` and `rate`, so the parts can be
#'   mapped without first merging them (which can fail on large, simplified
#'   polygons). A denominator column must hold the whole area's value in every part.
#' @param point_key Optional name of a column of `points` that already names
#'   each point's area (a county written on a record, or an area assigned
#'   from finer boundaries than the ones drawn). Points are then matched to
#'   areas by this value against the column `by`, not by location.
#' @return `areas` with added columns `n` (points inside), `stat` (the count
#'   or summary), and, with a denominator, `denom` and `rate` (`stat / denom * per`).
#' @examples
#' v <- sf::st_as_sf(phutai_villages, coords = c("lon", "lat"), crs = 4326)
#' v <- sf::st_transform(v, utm_crs(v))
#' grid <- sf::st_sf(geometry = sf::st_make_grid(study_hull(v, 2500), cellsize = 4000))
#' summarise_in_areas(v, grid, "plants")
#' summarise_in_areas(v, grid, denominator = "area_km2")
#' @export
summarise_in_areas <- function(points, areas, value = NULL, fun = mean, denominator = NULL, per = 1, by = NULL, point_key = NULL) {
  grp <- if (is.null(by)) seq_len(nrow(areas)) else match(areas[[by]], unique(areas[[by]]))
  ng <- max(grp)
  if (!is.null(point_key)) {
    if (is.null(by)) stop("`point_key` needs `by`, the column of `areas` it matches.", call. = FALSE)
    gi <- match(sf::st_drop_geometry(points)[[point_key]], unique(areas[[by]]))
  } else {
    points <- sf::st_transform(points, sf::st_crs(areas))
    hit <- sf::st_intersects(points, areas)
    idx <- vapply(hit, function(i) if (length(i)) i[1] else NA_integer_, integer(1))
    gi <- grp[idx]
  }
  keep <- !is.na(gi)
  n <- tabulate(gi[keep], nbins = ng)
  if (is.null(value)) {
    st <- n
  } else {
    if (!value %in% names(points)) stop("No column '", value, "' in `points`.", call. = FALSE)
    v <- sf::st_drop_geometry(points)[[value]][keep]
    st <- as.numeric(tapply(v, factor(gi[keep], levels = seq_len(ng)), function(z) fun(z[!is.na(z)])))
  }
  areas$n <- n[grp]; areas$stat <- st[grp]
  if (!is.null(denominator)) {
    if (identical(denominator, "area_km2") && !"area_km2" %in% names(areas)) {
      a <- tapply(as.numeric(sf::st_area(areas)) / 1e6, grp, sum)
      areas$denom <- as.numeric(a)[grp]
    } else {
      if (!denominator %in% names(areas)) stop("No column '", denominator, "' in `areas`.", call. = FALSE)
      areas$denom <- areas[[denominator]]
    }
    areas$rate <- areas$stat / areas$denom * per
  }
  areas
}

#' Split off part of an area and rename it
#'
#' Borrowed boundary sets are not always right for a place. A common fault is
#' a unit drawn in two pieces where a local map shows two units, or a unit
#' that has since been split. This finds the piece of area `name` that holds
#' the point(s) `at`, and makes it an area of its own called `new_name`.
#'
#' @param areas An `sf` object of polygons.
#' @param name_col Name of the column holding area names.
#' @param name The area to split.
#' @param at An `sf` or `sfc` object with one or more points inside the piece to split off.
#' @param new_name Name for the new area.
#' @return `areas` with the piece as a new row (other columns of the new row
#'   copied from the original area; check them).
#' @examples
#' \dontrun{
#' tambons <- get_admin_areas("THA", level = 3, within = "Waritchaphum")
#' v <- sf::st_as_sf(phutai_villages, coords = c("lon", "lat"), crs = 4326)
#' ## GADM draws Pla Lo in two pieces; a district map shows the western one as Kho Khieo
#' tambons <- split_area_part(tambons, "area_name", "Pla Lo",
#'                            at = v[v$name == "Khok Kho Khieo", ], new_name = "Kho Khieo")
#' }
#' @export
split_area_part <- function(areas, name_col, name, at, new_name) {
  i <- which(areas[[name_col]] == name)
  if (length(i) != 1) stop("Expected one area named '", name, "'; found ", length(i), ".", call. = FALSE)
  at <- sf::st_transform(sf::st_geometry(at), sf::st_crs(areas))
  parts <- sf::st_cast(sf::st_geometry(sf::st_cast(areas[i, ], "MULTIPOLYGON")), "POLYGON")
  if (length(parts) < 2) stop("'", name, "' is a single piece; nothing to split.", call. = FALSE)
  hit <- lengths(sf::st_intersects(parts, at)) > 0
  if (!any(hit)) stop("None of the pieces of '", name, "' contains `at`.", call. = FALSE)
  if (all(hit)) stop("`at` falls in every piece of '", name, "'.", call. = FALSE)
  new <- areas[i, ]
  old <- areas[i, ]
  sf::st_geometry(new) <- sf::st_cast(sf::st_union(parts[hit]), "MULTIPOLYGON")
  sf::st_geometry(old) <- sf::st_cast(sf::st_union(parts[!hit]), "MULTIPOLYGON")
  new[[name_col]] <- new_name
  out <- rbind(areas[-i, ], old, new)
  rownames(out) <- NULL
  out
}

#' Value classes for a map legend
#'
#' Cuts a numeric vector into classes and makes labels such as "< 100",
#' "100-150" and "> 300", so that every panel of a figure can share one
#' legend.
#'
#' @param x Numeric values.
#' @param breaks Inner class limits, increasing. Default: `pretty()` values
#'   inside the range of `x`.
#' @return A factor with one level per class (all levels kept, even if empty);
#'   the limits are kept in `attr(, "breaks")`.
#' @examples
#' value_classes(phutai_villages$plants, c(100, 150, 200, 300))
#' @export
value_classes <- function(x, breaks = NULL) {
  if (is.null(breaks)) {
    b <- pretty(x, n = 5)
    breaks <- b[b > min(x, na.rm = TRUE) & b < max(x, na.rm = TRUE)]
  }
  fmt <- function(z) format(z, big.mark = ",", trim = TRUE, scientific = FALSE)
  labs <- c(paste("<", fmt(breaks[1])),
            if (length(breaks) > 1) paste0(fmt(utils::head(breaks, -1)), "\u2013", fmt(breaks[-1])),
            paste(">", fmt(breaks[length(breaks)])))
  out <- cut(x, c(-Inf, breaks, Inf), labels = labs, right = FALSE)
  attr(out, "breaks") <- breaks
  out
}
