## ---- Relief: shaded maps and perspective views (chapter 7) ------------------------------

#' Project an elevation grid and trim its edges
#'
#' Reprojecting a grid leaves ragged, empty edges; this projects, trims a
#' small margin on every side, optionally averages cells together, and sets
#' cells at or below sea level to `NA` (the sea is left blank).
#'
#' @param dem A `terra::SpatRaster` of elevation.
#' @param crs Target coordinate reference (e.g. `"EPSG:32605"`).
#' @param trim Fraction of the width and height cut from each side.
#' @param aggregate Factor by which cells are averaged together (1 for none).
#' @param sea Value at or below which cells become `NA`; `NULL` to keep all.
#' @return A `terra::SpatRaster`.
#' @export
prepare_dem <- function(dem, crs, trim = 0.015, aggregate = 1, sea = 0) {
  d <- terra::project(dem, crs, method = "bilinear")
  if (aggregate > 1) d <- terra::aggregate(d, aggregate, mean, na.rm = TRUE)
  e <- terra::ext(d)
  dx <- trim * (e$xmax - e$xmin); dy <- trim * (e$ymax - e$ymin)
  d <- terra::crop(d, terra::ext(e$xmin + dx, e$xmax - dx, e$ymin + dy, e$ymax - dy))
  if (!is.null(sea)) d[d <= sea] <- NA
  d
}

#' Figure: a shaded-relief map
#'
#' A hill-shaded grid (from [hillshade()]) in greys, with optional labeled
#' places and a scale bar.
#'
#' @param shade A `terra::SpatRaster` from [hillshade()].
#' @param places Optional data frame of `name`, `lon`, `lat` (decimal degrees).
#' @param scale_km Length of the scale bar in km (`NULL` for none).
#' @param label_nudge How far above its point a label sits, in meters.
#' @param title,subtitle Panel text.
#' @param sea Color for empty cells (the sea).
#' @return A ggplot object.
#' @export
fig_relief <- function(shade, places = NULL, scale_km = NULL, label_nudge = 900, title = NULL, subtitle = NULL, sea = "#dfe8ee") {
  crs <- terra::crs(shade)
  g <- ggplot() + tidyterra::geom_spatraster(data = shade, maxcell = 6e6) +
    scale_fill_gradient(low = "grey12", high = "white", na.value = sea, guide = "none")
  if (!is.null(places)) {
    v <- terra::project(terra::vect(places, geom = c("lon", "lat"), crs = "EPSG:4326"), crs)
    L <- cbind(places, terra::crds(v))
    g <- g + geom_point(data = L, aes(.data$x, .data$y), size = 1, colour = "#b2182b") +
      geom_label(data = L, aes(.data$x, .data$y, label = .data$name), size = 2.2, nudge_y = label_nudge, label.size = 0,
                 fill = grDevices::adjustcolor("white", 0.75), lineheight = 0.9)
  }
  if (!is.null(scale_km)) {
    e <- terra::ext(shade)
    s <- data.frame(x = e$xmin + 0.05 * (e$xmax - e$xmin), y = e$ymin + 0.06 * (e$ymax - e$ymin))
    s$xend <- s$x + scale_km * 1000
    g <- g + geom_segment(data = s, aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$y), linewidth = 1) +
      annotate("text", x = (s$x + s$xend) / 2, y = s$y, label = paste(scale_km, "km"), vjust = -0.6, size = 2.3)
  }
  g + coord_sf(crs = crs, datum = NA, expand = FALSE) + labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    theme_void(base_size = 8) +
    theme(plot.title = element_text(size = 8.5, face = "bold"), plot.subtitle = element_text(size = 7, colour = "grey30"),
          plot.tag = element_text(face = "bold", size = 9))
}

#' A perspective view of terrain
#'
#' Renders an elevation grid as a 3-D view (through the package
#' 'rayshader'), shaded with light from a chosen direction, and saves it to
#' a PNG file. Every choice a hand-drawn view made once and for all (where
#' the viewer stands, how high, how much the relief is exaggerated, where
#' the light comes from) is a parameter here.
#'
#' @param dem A projected `terra::SpatRaster` of elevation (meters); cells at or below 0 are drawn blank.
#' @param file Path of the PNG to write.
#' @param theta Direction of view, degrees (rayshader's convention: 0 looks north from the south).
#' @param phi Angle of the view above the horizon, degrees.
#' @param exaggeration Vertical exaggeration.
#' @param sun Direction the light comes from, degrees.
#' @param places Optional data frame of `name`, `lon`, `lat` and `z` (label height, m).
#' @param zoom,width,height Framing and size of the image.
#' @return The path of the file, invisibly.
#' @export
perspective_view <- function(dem, file, theta = -60, phi = 27, exaggeration = 5, sun = 315, places = NULL,
                             zoom = 0.62, width = 2400, height = 1530) {
  for (p in c("rayshader", "raster", "rgl")) if (!requireNamespace(p, quietly = TRUE)) stop("perspective_view() needs the package '", p, "'.", call. = FALSE)
  old <- options(rgl.useNULL = TRUE); on.exit(options(old))
  d <- dem; d[is.na(d) | d < 0] <- 0
  cs <- terra::res(d)[1]
  m <- rayshader::raster_to_matrix(raster::raster(d))
  mz <- m; mz[mz <= 0] <- NA
  zs <- cs / exaggeration
  hs <- rayshader::sphere_shade(m, texture = "bw", sunangle = sun)
  hs <- rayshader::add_shadow(hs, rayshader::ray_shade(m, sunangle = sun, sunaltitude = 30, zscale = zs), 0.45)
  hs <- rayshader::add_shadow(hs, rayshader::ambient_shade(m, zscale = zs), 0.2)
  rayshader::plot_3d(hs, mz, zscale = zs, theta = theta, phi = phi, zoom = zoom, fov = 0, windowsize = c(1800, 1150),
                     solid = FALSE, background = "white", shadow = FALSE)
  if (!is.null(places)) {
    e <- terra::ext(d)
    xy <- terra::crds(terra::project(terra::vect(places, geom = c("lon", "lat"), crs = "EPSG:4326"), terra::crs(d)))
    for (i in seq_len(nrow(places))) {
      rayshader::render_label(m, x = (xy[i, 1] - e$xmin) / cs, y = (e$ymax - xy[i, 2]) / cs, z = places$z[i], zscale = zs,
                              text = places$name[i], textsize = 2.2, linewidth = 1.5, textcolor = "grey15", linecolor = "grey30")
    }
  }
  rayshader::render_snapshot(file, software_render = TRUE, width = width, height = height)
  rgl::close3d()
  invisible(file)
}
