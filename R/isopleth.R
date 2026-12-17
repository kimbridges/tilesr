## ---- Isopleths from a model: travel time over a speed surface (chapter 6) ----------------

#' Ocean depth (bathymetry) for an area
#'
#' Downloads NOAA ETOPO elevations through the package 'marmap' and keeps a
#' copy on disk. Longitudes may run past 180 (e.g. 120 to 292) for maps
#' centered on the Pacific.
#'
#' @param lon,lat Longitude and latitude limits, `c(min, max)`.
#' @param resolution Cell size in arc-minutes.
#' @param cache_dir Folder for downloaded grids.
#' @return A `terra::SpatRaster` of elevation in meters (negative below sea level).
#' @examples
#' \dontrun{
#' pac <- get_bathymetry(c(120, 292), c(-62, 62), resolution = 6)
#' }
#' @export
get_bathymetry <- function(lon, lat, resolution = 6, cache_dir = tools::R_user_dir("tilesr", "cache")) {
  if (!requireNamespace("marmap", quietly = TRUE)) stop("get_bathymetry() needs the package 'marmap'.", call. = FALSE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(cache_dir, sprintf("bathy_%g_%g_%g_%g_%g.rds", lon[1], lon[2], lat[1], lat[2], resolution))
  if (!file.exists(f)) {
    anti <- lon[2] > 180
    b <- marmap::getNOAA.bathy(lon1 = if (anti) lon[1] else lon[1], lon2 = if (anti) lon[2] - 360 else lon[2],
                               lat1 = lat[1], lat2 = lat[2], resolution = resolution, antimeridian = anti, keep = FALSE)
    saveRDS(b, f)
  }
  b <- readRDS(f)
  terra::rast(marmap::as.raster(b))
}

#' Travel time over a speed surface
#'
#' The time for something that moves at a speed set by where it is (a wave
#' whose speed depends on the depth, a walker whose pace depends on the
#' slope) to reach every cell from a source, by the fastest route over a grid
#' of eight neighbors. By default the speed is that of a tsunami, a long
#' wave: the square root of g times the depth. Cells with no speed (land, for
#' a wave) block the way.
#'
#' Travel time is symmetric: the time from a source to every cell is also the
#' time from every cell to that place. So with a coastal town as the source,
#' the map shows the hours of warning the town has for a wave from anywhere.
#'
#' @param depth A `terra::SpatRaster` of depth or elevation in longitude and latitude.
#' @param source Longitude and latitude of the source (a vector of two), or a
#'   two-column matrix of several. A source on land is moved to the nearest cell with a speed.
#' @param speed A function from the raster's values to speed in m/s; `NA` blocks.
#'   Default: the long-wave speed below sea level, with depths under `min_depth` set to it.
#' @param min_depth Shallowest depth used by the default speed, in meters.
#' @return A `terra::SpatRaster` of travel time in hours; the source cell(s)
#'   actually used are in `attr(, "source")`.
#' @examples
#' \dontrun{
#' pac <- get_bathymetry(c(120, 292), c(-62, 62))
#' tt  <- travel_time(pac, c(360 - 163.0, 53.3))   # the 1946 Aleutian earthquake
#' }
#' @export
travel_time <- function(depth, source, speed = NULL, min_depth = 20) {
  for (p in c("raster", "gdistance")) if (!requireNamespace(p, quietly = TRUE)) stop("travel_time() needs the package '", p, "'.", call. = FALSE)
  r <- raster::raster(depth)
  if (is.null(speed)) {
    h <- -r
    h[h <= 0] <- NA
    h <- max(h, min_depth)
    spd <- sqrt(9.81 * h)
  } else {
    spd <- raster::calc(r, speed)
  }
  tr <- gdistance::transition(spd, function(x) 2 / sum(1 / x), directions = 8)
  tr <- gdistance::geoCorrection(tr, type = "c")
  src <- matrix(source, ncol = 2)
  ok <- which(!is.na(raster::values(spd)))
  okxy <- raster::xyFromCell(spd, ok)
  src <- t(apply(src, 1, function(q) {
    if (!is.na(raster::extract(spd, matrix(q, ncol = 2)))) return(q)
    okxy[which.min((okxy[, 1] - q[1])^2 + (okxy[, 2] - q[2])^2), ]
  }))
  out <- terra::rast(gdistance::accCost(tr, src) / 3600)
  names(out) <- "hours"
  attr(out, "source") <- src
  out
}

#' Figure: isopleths of travel time
#'
#' A travel-time surface shaded by hours, with isopleths (lines of equal
#' time), land in grey and marked points.
#'
#' @param hours A `terra::SpatRaster` of hours, e.g. from [travel_time()].
#' @param depth The depth or elevation raster, for drawing land.
#' @param points Optional data frame of `lon`, `lat` and `what` (e.g. "Source", "Hilo").
#' @param every Hours between isopleths.
#' @param limits Range of the color scale, in hours.
#' @param title,subtitle Panel text.
#' @param aggregate_by Factor for thinning the rasters before drawing.
#' @return A ggplot object.
#' @export
fig_isochrones <- function(hours, depth, points = NULL, every = 1, limits = c(0, 24), title = NULL, subtitle = NULL,
                           aggregate_by = 2) {
  td <- function(r) { r <- terra::aggregate(r, aggregate_by); d <- as.data.frame(r, xy = TRUE); names(d)[3] <- "h"; d[is.finite(d$h), ] }
  d <- td(hours)
  ld <- terra::aggregate(depth, aggregate_by)
  L <- as.data.frame(ld, xy = TRUE); names(L)[3] <- "z"; L <- L[!is.na(L$z) & L$z >= 0, ]
  e <- terra::ext(hours)
  g <- ggplot() + geom_raster(data = d, aes(.data$x, .data$y, fill = .data$h)) +
    geom_contour(data = d, aes(.data$x, .data$y, z = .data$h), breaks = seq(every, 48, every), colour = "white", linewidth = 0.25) +
    geom_raster(data = L, aes(.data$x, .data$y), fill = "grey55")
  if (!is.null(points)) {
    wh <- unique(points$what)
    g <- g + geom_point(data = points, aes(.data$lon, .data$lat, shape = .data$what), size = 2.2, fill = "yellow") +
      scale_shape_manual(values = stats::setNames(ifelse(wh == "Source", 24, 21), wh), name = NULL)
  }
  g + scale_fill_viridis_c(option = "magma", direction = -1, limits = limits, name = "Hours", breaks = seq(0, 48, 4), oob = scales::squish) +
    coord_quickmap(xlim = c(e[1], e[2]), ylim = c(e[3], e[4]), expand = FALSE) +
    scale_x_continuous(breaks = seq(-180, 360, 40), labels = function(x) ifelse(x > 180, paste0(360 - x, "\u00b0W"), ifelse(x < 0, paste0(-x, "\u00b0W"), paste0(x, "\u00b0E")))) +
    scale_y_continuous(breaks = seq(-90, 90, 30), labels = function(y) paste0(abs(y), ifelse(y < 0, "\u00b0S", ifelse(y > 0, "\u00b0N", "\u00b0")))) +
    labs(x = NULL, y = NULL, title = title, subtitle = subtitle) + theme_minimal(base_size = 8) +
    theme(panel.grid = element_blank(), legend.key.height = grid::unit(6, "mm"), legend.key.width = grid::unit(2.5, "mm"),
          plot.title = element_text(size = 8.5, face = "bold"), plot.subtitle = element_text(size = 7, colour = "grey30"),
          plot.tag = element_text(face = "bold", size = 9), axis.text = element_text(size = 6))
}
