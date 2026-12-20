## ---- Getting data -----------------------------------------------------------------

#' Elevation for any area
#'
#' Downloads an elevation grid (AWS Terrain Tiles, through the package
#' 'elevatr') covering an area, projects it, and keeps a copy on disk so that
#' the next call is instant.
#'
#' Zoom sets the cell size: about 36 m at zoom 11, 18 m at 12 and 4.5 m at 14
#' near the equator. Higher zooms download much more.
#'
#' @param area The area: an `sf` or `sfc` object or a `bbox`, in any coordinate system.
#' @param zoom Tile zoom level, 1 to 14.
#' @param crs Coordinate reference for the result. Default: the area's own if it
#'   is projected, else [utm_crs()] of the area.
#' @param cache_dir Folder for downloaded grids.
#' @param refresh Download again even if a cached copy exists.
#' @return A `terra::SpatRaster` of elevation in meters.
#' @examples
#' \dontrun{
#' kilauea <- sf::st_as_sfc(sf::st_bbox(c(xmin = -155.35, ymin = 19.35,
#'                                        xmax = -155.2, ymax = 19.45), crs = 4326))
#' dem <- get_dem(sf::st_transform(kilauea, utm_crs(kilauea)), zoom = 12)
#' }
#' @export
get_dem <- function(area, zoom = 12, crs = NULL, cache_dir = tools::R_user_dir("tilesr", "cache"),
                    refresh = FALSE) {
  if (!requireNamespace("elevatr", quietly = TRUE)) stop("get_dem() needs the package 'elevatr'.", call. = FALSE)
  if (inherits(area, "bbox")) area <- sf::st_as_sfc(area)
  if (is.null(crs)) {
    crs <- if (!is.na(sf::st_crs(area)) && !sf::st_is_longlat(area)) sf::st_crs(area) else utm_crs(area)
  }
  ll <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(area)), 4326))
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(cache_dir, sprintf("dem_z%d_%s.tif", zoom, paste(sprintf("%.4f", ll), collapse = "_")))
  if (refresh || !file.exists(f)) {
    loc <- sf::st_sf(geometry = sf::st_as_sfc(ll))
    r <- elevatr::get_elev_raster(loc, z = zoom, clip = "bbox", src = "aws", verbose = FALSE)
    terra::writeRaster(terra::rast(r), f, overwrite = TRUE)
  }
  dem <- terra::project(terra::rast(f), crs$wkt, method = "bilinear")
  box <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(area)), crs))
  dem <- terra::crop(dem, terra::ext(box[c(1, 3, 2, 4)]))
  names(dem) <- "elevation"
  dem
}

#' Administrative areas from GADM
#'
#' Downloads administrative boundaries (provinces, districts, subdistricts...)
#' from GADM through the package 'geodata', and optionally keeps only those
#' inside a named larger unit.
#'
#' GADM boundaries are free for academic and other non-commercial use but may
#' not be redistributed, which is why they are fetched here rather than
#' shipped with the package. They are also a borrowed boundary set: check
#' them against a local map, and repair them with [split_area_part()] if
#' needed.
#'
#' @param country Three-letter ISO country code, e.g. `"USA"`.
#' @param level Administrative level: 1 for the largest units, higher for smaller.
#' @param within Optional name of a larger unit; only areas inside it are kept
#'   (matched against every `NAME_*` column above `level`).
#' @param path Folder for the downloaded file.
#' @return An `sf` object of polygons with a column `area_name` (the level's own name).
#' @examples
#' \dontrun{
#' counties <- get_admin_areas("USA", level = 2, within = "Hawaii")
#' }
#' @export
get_admin_areas <- function(country, level, within = NULL, path = tools::R_user_dir("tilesr", "cache")) {
  if (!requireNamespace("geodata", quietly = TRUE)) stop("get_admin_areas() needs the package 'geodata'.", call. = FALSE)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  g <- sf::st_as_sf(geodata::gadm(country, level = level, path = path))
  if (!is.null(within)) {
    up <- intersect(paste0("NAME_", seq_len(level) - 1), names(g))
    keep <- Reduce(`|`, lapply(up, function(v) g[[v]] %in% within))
    if (!any(keep)) stop("No unit named '", within, "' above level ", level, ".", call. = FALSE)
    g <- g[keep, ]
  }
  g$area_name <- g[[paste0("NAME_", level)]]
  sf::st_make_valid(g)
}

#' Occurrence records from GBIF
#'
#' Downloads georeferenced occurrence records of a taxon within a box of
#' longitude and latitude from the Global Biodiversity Information Facility,
#' through the package 'rgbif'. Fossil records are dropped.
#'
#' For a figure that others must be able to repeat, prefer a GBIF download
#' with a DOI, and cite it; this function is for exploring.
#'
#' @param name Scientific name (a genus or species).
#' @param bbox Longitude and latitude limits: `c(xmin, ymin, xmax, ymax)`.
#' @param limit Maximum number of records.
#' @return An `sf` object of points (WGS 84) with the GBIF columns `key`,
#'   `scientificName`, `genus`, `year`, `basisOfRecord` and
#'   `coordinateUncertaintyInMeters`, where present.
#' @examples
#' \dontrun{
#' z <- get_gbif_points("Zostera", c(-125.5, 32.3, -116.5, 49.1))
#' }
#' @export
get_gbif_points <- function(name, bbox, limit = 20000) {
  if (!requireNamespace("rgbif", quietly = TRUE)) stop("get_gbif_points() needs the package 'rgbif'.", call. = FALSE)
  r <- rgbif::occ_data(scientificName = name, hasCoordinate = TRUE, limit = limit,
                       decimalLongitude = sprintf("%f,%f", bbox[1], bbox[3]),
                       decimalLatitude = sprintf("%f,%f", bbox[2], bbox[4]))$data
  if (is.null(r) || !nrow(r)) stop("GBIF returned no records.", call. = FALSE)
  r <- as.data.frame(r)
  if ("basisOfRecord" %in% names(r)) r <- r[r$basisOfRecord != "FOSSIL_SPECIMEN", ]
  keep <- intersect(c("key", "scientificName", "genus", "year", "basisOfRecord", "coordinateUncertaintyInMeters",
                      "decimalLongitude", "decimalLatitude"), names(r))
  sf::st_as_sf(r[, keep], coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
}
