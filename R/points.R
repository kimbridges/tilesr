## ---- Point maps (chapter 2) ------------------------------------------------------------

## a matching key: letters and digits only, upper case
place_key <- function(name, region) {
  toupper(gsub("[^A-Za-z0-9]", "", paste0(trimws(name), "|", trimws(region))))
}

#' Place records by name, from gazetteers in order of trust
#'
#' A point cannot be drawn until it has coordinates, and many records hold
#' only a place name. This looks each record up in one or more gazetteers
#' (tables of names with coordinates), taking the first one that has the
#' name, so a hand-checked list can come before a large general one. Names
#' are matched on letters and digits only, with the region (state, province,
#' island) as part of the key, since many place names repeat.
#'
#' No geocoding service is called: results are the same every time. Records
#' that no gazetteer holds keep `NA` coordinates; report them before drawing
#' the map, since on a point map a missing dot looks like absence.
#'
#' @param records A data frame of records.
#' @param name,region Names of the columns of `records` holding the place
#'   name and its region.
#' @param gazetteers A list of data frames, most trusted first, each with
#'   columns `name`, `region`, `lon` and `lat`. Names of the list are used as
#'   the source of each match.
#' @return `records` with columns `lon`, `lat` and `source` added; the share
#'   placed is in `attr(, "placed")`.
#' @examples
#' recs <- data.frame(city = c("Hilo", "Kona", "Nowhere"), st = "HI")
#' gz <- list(mine = data.frame(name = "Kona", region = "HI", lon = -155.99, lat = 19.64),
#'            big  = data.frame(name = "Hilo", region = "HI", lon = -155.09, lat = 19.72))
#' match_places(recs, "city", "st", gz)
#' @export
match_places <- function(records, name, region, gazetteers) {
  if (is.data.frame(gazetteers)) gazetteers <- list(gazetteer = gazetteers)
  if (is.null(names(gazetteers))) names(gazetteers) <- paste0("gazetteer", seq_along(gazetteers))
  k <- place_key(records[[name]], records[[region]])
  records$lon <- NA_real_
  records$lat <- NA_real_
  records$source <- NA_character_
  for (g in names(gazetteers)) {
    gz <- gazetteers[[g]]
    if (!all(c("name", "region", "lon", "lat") %in% names(gz))) {
      stop("Gazetteer '", g, "' needs columns name, region, lon and lat.", call. = FALSE)
    }
    gk <- place_key(gz$name, gz$region)
    i <- match(k, gk)
    todo <- is.na(records$lon) & !is.na(i)
    records$lon[todo] <- gz$lon[i[todo]]
    records$lat[todo] <- gz$lat[i[todo]]
    records$source[todo] <- g
  }
  attr(records, "placed") <- mean(!is.na(records$lon))
  records
}

#' Check that placed points fall in the area their records name
#'
#' After records are placed (by a gazetteer or a geocoding service), each
#' point should lie inside the area its record names: the state on a fuel
#' receipt, the island on a specimen label. This sorts every point into
#' `"inside"`; `"near"` (outside, but within `tolerance` meters of it, as
#' happens on a coast, on a border river or with a simplified boundary); or
#' `"wrong"`. The area each point actually falls in, or is nearest to, is
#' given too, so the near and wrong ones can be looked at.
#'
#' @param points An `sf` object of points.
#' @param claimed Name of the column of `points` naming the area its record claims.
#' @param areas An `sf` object of polygons.
#' @param area_key Name of the column of `areas` with the same codes as `claimed`.
#' @param tolerance Distance in meters within which a point outside its area counts as `"near"`.
#' @return `points` with columns `check` (`"inside"`, `"near"`, `"wrong"` or
#'   `NA` when the claimed area is not in `areas`), `dist_m` (distance to
#'   the claimed area) and `nearest` (the area the point is in or nearest
#'   to); a summary table is in `attr(, "summary")`.
#' @examples
#' d <- schematic_districts()
#' p <- schematic_points()
#' p$claimed <- d$district[sf::st_nearest_feature(p, d)]
#' p$claimed[1] <- "NE"
#' attr(check_points_in_areas(p, "claimed", d, "district"), "summary")
#' @export
check_points_in_areas <- function(points, claimed, areas, area_key, tolerance = 2000) {
  crs <- if (isTRUE(sf::st_is_longlat(points))) utm_crs(points) else sf::st_crs(points)
  p <- sf::st_transform(points, crs)
  a <- sf::st_transform(areas, crs)
  idx <- match(sf::st_drop_geometry(p)[[claimed]], a[[area_key]])
  near_area <- a[[area_key]][sf::st_nearest_feature(p, a)]
  d <- rep(NA_real_, nrow(p))
  ok <- !is.na(idx)
  d[ok] <- as.numeric(sf::st_distance(p[ok, ], a[idx[ok], ], by_element = TRUE))
  chk <- ifelse(!ok, NA_character_, ifelse(d == 0, "inside", ifelse(d <= tolerance, "near", "wrong")))
  points$check <- chk
  points$dist_m <- d
  points$nearest <- near_area
  attr(points, "summary") <- table(factor(chk, levels = c("inside", "near", "wrong")), useNA = "ifany")
  points
}

#' How many records share each unit
#'
#' A dot on a point map is a record, not necessarily the unit the reader
#' assumes (a day, a visit, a person). This counts records per unit and
#' reports how often a unit has more than one.
#'
#' @param x A vector of units, one per record (dates, visit numbers...).
#' @return A list: `units` (number of distinct units), `records`,
#'   `per_unit` (a table of how many units had 1, 2, 3... records),
#'   `share_multi` (share of units with more than one record).
#' @examples
#' records_per(c("2026-01-01", "2026-01-01", "2026-01-02"))
#' @export
records_per <- function(x) {
  n <- table(table(as.character(x)))
  multi <- sum(n[as.integer(names(n)) > 1])
  list(units = length(unique(x)), records = length(x), per_unit = n,
       share_multi = multi / length(unique(x)))
}

#' An equal-area coordinate reference centered on the data
#'
#' A Lambert azimuthal equal-area projection centered on `x`, for maps of
#' a region too large for one UTM zone (a continent, an ocean basin).
#' Areas stay true, and shapes are least distorted near the center.
#'
#' @param x An `sf` or `sfc` object, or a `bbox`.
#' @return An `sf::crs` object.
#' @export
equal_area_crs <- function(x) {
  if (inherits(x, "bbox")) x <- sf::st_as_sfc(x)
  b <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(x)), 4326))
  sf::st_crs(sprintf("+proj=laea +lat_0=%.3f +lon_0=%.3f +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs",
                     (b[["ymin"]] + b[["ymax"]]) / 2, (b[["xmin"]] + b[["xmax"]]) / 2))
}

#' Figure: a point map
#'
#' Each record a dot, on a quiet background of context areas, with nothing
#' drawn between the dots: no route lines, no smoothing. Only the dots carry
#' color, so the spacing between them is the finding.
#'
#' @param points An `sf` object of points.
#' @param context Optional `sf` polygons drawn beneath (states, islands, a coastline).
#' @param crs Coordinate reference for the map. Default: [equal_area_crs()] of the points.
#' @param color,size,alpha The dots.
#' @param land,border Fill and outline of the context areas.
#' @param title,subtitle,caption Text for the figure.
#' @return A ggplot object.
#' @examples
#' fig_point_map(schematic_points(), schematic_districts(), crs = sf::st_crs(32605))
#' @export
fig_point_map <- function(points, context = NULL, crs = NULL, color = "#B5342B", size = 1.5, alpha = 0.9,
                          land = "#EEEDE8", border = "white", title = NULL, subtitle = NULL, caption = NULL) {
  if (is.null(crs)) crs <- equal_area_crs(points)
  p <- sf::st_transform(points, crs)
  g <- ggplot()
  if (!is.null(context)) {
    g <- g + geom_sf(data = sf::st_transform(context, crs), fill = land, colour = border, linewidth = 0.3)
  }
  b <- sf::st_bbox(if (!is.null(context)) sf::st_transform(context, crs) else p)
  g + geom_sf(data = p, colour = color, size = size, alpha = alpha, stroke = 0) +
    coord_sf(crs = crs, xlim = b[c(1, 3)], ylim = b[c(2, 4)], expand = FALSE, datum = NA) +
    labs(title = title, subtitle = subtitle, caption = caption) +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold"), plot.caption = element_text(size = 7, colour = "grey40", hjust = 0),
          plot.margin = margin(4, 4, 4, 4))
}
