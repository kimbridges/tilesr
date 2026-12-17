## ---- Fuller-style maps: the globe on an icosahedron (chapter 8) -----------------------------
## An icosahedron's 20 faces are tiles of the globe. Each face is a gnomonic projection centered
## on the face (great circles are straight within a face); the faces are unfolded into a flat net
## along a spanning tree of their shared edges. Which edges are kept decides where the map breaks.

.xyz <- function(lon, lat) { r <- base::pi / 180; cbind(cos(lat * r) * cos(lon * r), cos(lat * r) * sin(lon * r), sin(lat * r)) }
.lonlat <- function(p) cbind(atan2(p[, 2], p[, 1]), asin(pmax(pmin(p[, 3], 1), -1))) * 180 / base::pi
.unit <- function(v) v / sqrt(sum(v^2))
.cross <- function(a, b) c(a[2] * b[3] - a[3] * b[2], a[3] * b[1] - a[1] * b[3], a[1] * b[2] - a[2] * b[1])
.edge_key <- function(a, b) paste(pmin(a, b), pmax(a, b))

#' An icosahedron on the globe
#'
#' Builds the 20 faces and 30 edges of an icosahedron from its 12 vertices.
#' With no vertices given, uses Fuller's orientation for the Dymaxion
#' (Airocean) map, with the vertex positions published by R. W. Gray. See
#' [ico_fit_circle()] for an icosahedron turned to fit a route.
#'
#' @param vertices A 12 x 2 matrix of vertex longitudes and latitudes.
#' @return An object of class `tilesr_ico`: a list with `V` (vertices, lon/lat),
#'   `P3` (vertices on the unit sphere), `F` (20 x 3 vertex numbers),
#'   `E` (30 edges: faces `a`, `b`, vertices `v1`, `v2`, `key`),
#'   `cen` (face centers on the unit sphere) and `cll` (face centers, lon/lat).
#' @examples
#' ico <- icosahedron()
#' nrow(ico$F); nrow(ico$E)
#' @export
icosahedron <- function(vertices = NULL) {
  if (is.null(vertices))
    vertices <- matrix(c(10.536199, 64.7, -5.24539, 2.300882, 58.157706, 10.447378, 122.3, 39.1, -143.47849, 50.103201, -67.13233, 23.717925,
                         36.52151, -50.1032, 112.867673, -23.71793, 174.75461, -2.300882, -121.8422, -10.44738, -57.7, -39.1, -169.4638, -64.7),
                       ncol = 2, byrow = TRUE)
  P3 <- .xyz(vertices[, 1], vertices[, 2])
  ang <- acos(pmax(pmin(P3 %*% t(P3), 1), -1)) * 180 / base::pi
  F <- t(utils::combn(12, 3))
  F <- F[apply(F, 1, function(f) all(abs(ang[f[1], f[2]] - 63.435) < 1, abs(ang[f[1], f[3]] - 63.435) < 1, abs(ang[f[2], f[3]] - 63.435) < 1)), ]
  if (nrow(F) != 20) stop("The vertices do not form an icosahedron.", call. = FALSE)
  E <- do.call(rbind, lapply(1:19, function(a) do.call(rbind, lapply((a + 1):20, function(b) {
    s <- intersect(F[a, ], F[b, ]); if (length(s) == 2) data.frame(a = a, b = b, v1 = s[1], v2 = s[2]) }))))
  E$key <- .edge_key(E$a, E$b)
  cen <- t(apply(F, 1, function(f) .unit(colMeans(P3[f, ]))))
  structure(list(V = vertices, P3 = P3, F = F, E = E, cen = cen, cll = .lonlat(cen)), class = "tilesr_ico")
}

#' An icosahedron turned to fit a great circle
#'
#' Places a vertex at each pole of the great circle through `a` and `b`, so
#' the circle runs along the middle band of ten faces, through the midpoints
#' of its slanted edges. Unfolded, the band is a straight strip and the
#' circle is its center line. `spin` turns the icosahedron about the circle's
#' axis (degrees; it repeats every 72).
#'
#' @param a,b Two points on the circle, `c(lon, lat)`.
#' @param spin Rotation about the circle's axis, degrees.
#' @return A `tilesr_ico` object, with edge types in `E$type`
#'   (`"belt"`, `"cap"`, `"join"`), and the band's faces in `belt`.
#' @export
ico_fit_circle <- function(a, b, spin = 0) {
  e1 <- as.numeric(.xyz(a[1], a[2])); ax <- .unit(.cross(e1, as.numeric(.xyz(b[1], b[2])))); e2 <- .unit(.cross(ax, e1))
  fp <- function(beta, phi) cos(beta) * cos(phi) %o% e1 + cos(beta) * sin(phi) %o% e2 + sin(beta) %o% ax
  b0 <- atan(1 / 2); k <- 0:4; r <- base::pi / 180
  P3 <- rbind(ax, fp(rep(b0, 5), (spin + 72 * k) * r), fp(rep(-b0, 5), (spin + 36 + 72 * k) * r), -ax)
  ico <- icosahedron(.lonlat(P3))
  F <- ico$F; E <- ico$E
  cap_n <- which(apply(F, 1, function(f) 1 %in% f)); cap_s <- which(apply(F, 1, function(f) 12 %in% f)); belt <- setdiff(1:20, c(cap_n, cap_s))
  E$type <- ifelse(E$a %in% belt & E$b %in% belt, "belt", ifelse((E$a %in% cap_n & E$b %in% cap_n) | (E$a %in% cap_s & E$b %in% cap_s), "cap", "join"))
  ico$E <- E; ico$belt <- belt; ico$axis <- ax
  ico
}

#' Which face holds each point
#'
#' @param ico A `tilesr_ico` object.
#' @param lon,lat Points in degrees.
#' @return Face numbers.
#' @export
ico_face_of <- function(ico, lon, lat) max.col(.xyz(lon, lat) %*% t(ico$cen))

#' Length of land along each edge of the icosahedron
#'
#' Each edge is followed as a great circle (300 steps) and tested against land.
#'
#' @param ico A `tilesr_ico` object.
#' @param land An `sf` polygon layer of land in EPSG:4326, or a
#'   `terra::SpatRaster` with 1 on land (faster, for searches).
#' @param edge_km Length of an edge on the Earth (7,054 km for a sphere of
#'   the Earth's mean radius).
#' @return The edge table `E` with columns `landkm` and `oceankm` added.
#' @export
ico_edge_land <- function(ico, land, edge_km = 7054) {
  if (!requireNamespace("geosphere", quietly = TRUE)) stop("ico_edge_land() needs the geosphere package.", call. = FALSE)
  E <- ico$E; V <- ico$V
  share <- vapply(seq_len(nrow(E)), function(k) {
    g <- geosphere::gcIntermediate(V[E$v1[k], ], V[E$v2[k], ], n = 300)
    if (inherits(land, "SpatRaster")) mean(terra::extract(land, g)[, 1] == 1, na.rm = TRUE)
    else {
      old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)))
      suppressMessages(sf::sf_use_s2(FALSE))
      pts <- sf::st_as_sf(data.frame(x = g[, 1], y = g[, 2]), coords = c("x", "y"), crs = 4326)
      suppressMessages(mean(lengths(sf::st_intersects(pts, land)) > 0))
    }
  }, numeric(1))
  E$landkm <- share * edge_km; E$oceankm <- edge_km - E$landkm
  E
}

#' Land on each face, in the face's gnomonic projection
#'
#' @param ico A `tilesr_ico` object.
#' @param countries An `sfc` or `sf` layer of countries (or land) in EPSG:4326.
#' @return A list of 20: `land` (polygons clipped to the face triangle, in the
#'   face's gnomonic coordinates) and `tri` (the triangle's corners, 3 x 2).
#' @export
ico_face_land <- function(ico, countries) {
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)))
  CT <- sf::st_geometry(countries)
  lapply(1:20, function(i) {
    gn <- sprintf("+proj=gnom +lat_0=%.6f +lon_0=%.6f", ico$cll[i, 2], ico$cll[i, 1])
    suppressMessages(sf::sf_use_s2(TRUE))
    cap <- sf::st_buffer(sf::st_sfc(sf::st_point(ico$cll[i, ]), crs = 4326), 5.2e6)
    L <- suppressMessages(sf::st_intersection(CT, cap)); L <- L[!sf::st_is_empty(L)]
    Lg <- sf::st_union(sf::st_make_valid(sf::st_transform(L, gn)))
    tri <- sf::sf_project("EPSG:4326", gn, ico$V[ico$F[i, ], ])
    T <- sf::st_sfc(sf::st_polygon(list(rbind(tri, tri[1, ]))), crs = gn)
    suppressMessages(sf::sf_use_s2(FALSE))
    list(land = suppressWarnings(suppressMessages(sf::st_intersection(sf::st_make_valid(Lg), T))), tri = tri)
  })
}

#' Choose which edges to keep: a maximum spanning tree
#'
#' A net keeps 19 of the 30 edges and cuts 11. The tree that keeps the
#' edges with the largest weights is found with `igraph::mst`. Weight by land
#' to keep the continents whole (cuts in the oceans), by ocean to keep the
#' seas whole, or add a large weight to the edges a route crosses.
#'
#' @param ico A `tilesr_ico` object.
#' @param weight One weight per edge, in the order of `ico$E`.
#' @return A data frame of the 19 kept edges (`a`, `b`).
#' @export
ico_tree <- function(ico, weight) {
  g <- igraph::graph_from_data_frame(data.frame(a = ico$E$a, b = ico$E$b), directed = FALSE, vertices = data.frame(name = 1:20))
  igraph::E(g)$weight <- -weight
  el <- igraph::as_edgelist(igraph::mst(g))
  data.frame(a = as.integer(el[, 1]), b = as.integer(el[, 2]))
}

#' Unfold the faces into a flat net
#'
#' Lays the faces out as equilateral triangles of side 1, starting from
#' `root` and reflecting each face across the edge it shares with its parent
#' in the tree.
#'
#' @param ico A `tilesr_ico` object.
#' @param keep The kept edges, from [ico_tree()].
#' @param root The face laid down first.
#' @return An object of class `tilesr_net`: `pos` (20 matrices, 3 x 2, the
#'   corners in the order of `ico$F`), `keep`, `kept` (edge keys),
#'   `overlap` (area where faces overlap; 0 for a clean net) and `R`, a 2 x 2
#'   rotation applied to everything placed on the net (identity at first;
#'   see [ico_turn()]).
#' @export
ico_unfold <- function(ico, keep, root = 1) {
  F <- ico$F
  g <- igraph::graph_from_data_frame(keep, directed = FALSE, vertices = data.frame(name = 1:20))
  b <- igraph::bfs(g, root, parent = TRUE, unreachable = FALSE); ordv <- as.integer(b$order); par <- as.integer(b$parent)
  P <- vector("list", 20); P[[root]] <- rbind(c(0, 0), c(1, 0), c(0.5, sqrt(3) / 2))
  for (f in ordv[-1]) {
    a <- par[f]; sh <- intersect(F[f, ], F[a, ]); oa <- setdiff(F[a, ], sh); ob <- setdiff(F[f, ], sh)
    p1 <- P[[a]][F[a, ] == sh[1], ]; p2 <- P[[a]][F[a, ] == sh[2], ]; q <- P[[a]][F[a, ] == oa, ]
    d <- p2 - p1; foot <- p1 + sum((q - p1) * d) / sum(d^2) * d
    M <- matrix(NA, 3, 2); M[F[f, ] == sh[1], ] <- p1; M[F[f, ] == sh[2], ] <- p2; M[F[f, ] == ob, ] <- 2 * foot - q; P[[f]] <- M
  }
  tri <- sf::st_sfc(lapply(P, function(m) sf::st_polygon(list(rbind(m, m[1, ])))))
  overlap <- sum(sf::st_area(tri)) - sf::st_area(sf::st_union(sf::st_buffer(tri, -1e-6)))
  structure(list(pos = P, keep = keep, kept = .edge_key(keep$a, keep$b), overlap = overlap,
                 R = diag(2), center = c(0, 0)), class = "tilesr_net")
}

#' Place points on a net
#'
#' Each point goes to its face, then by the gnomonic ray onto the face's
#' plane and by barycentric coordinates into the face's triangle on the net.
#' Great circles stay straight within each face.
#'
#' @param ico A `tilesr_ico` object.
#' @param net A `tilesr_net` object.
#' @param lon,lat Points in degrees.
#' @return A data frame: `x`, `y` (net coordinates) and `face`.
#' @export
ico_project <- function(ico, net, lon, lat) {
  q <- .xyz(lon, lat); fid <- max.col(q %*% t(ico$cen))
  xy <- t(vapply(seq_along(lon), function(j) {
    i <- fid[j]; A <- ico$P3[ico$F[i, ], ]; g <- q[j, ] * sum(A[1, ] * ico$cen[i, ]) / sum(q[j, ] * ico$cen[i, ])
    colSums(solve(t(A), g) * net$pos[[i]])
  }, numeric(2)))
  xy <- sweep(xy, 2, net$center) %*% net$R
  data.frame(x = xy[, 1], y = xy[, 2], face = fid)
}

#' Place a line on a net, broken where it crosses a cut
#'
#' @param ico,net The icosahedron and its net.
#' @param lonlat A two-column matrix of points along the line.
#' @param closed Is the line a closed circle? Then it is started just after a
#'   cut, so its pieces are counted honestly.
#' @return A data frame: `x`, `y`, `face` and `grp` (piece number).
#' @export
ico_path <- function(ico, net, lonlat, closed = FALSE) {
  d <- ico_project(ico, net, lonlat[, 1], lonlat[, 2])
  cut_at <- function(f) c(FALSE, diff(f) != 0 & !(.edge_key(f[-length(f)], f[-1]) %in% net$kept))
  if (closed) { k0 <- which(cut_at(d$face))[1] - 1; if (!is.na(k0)) d <- d[c((k0 + 1):nrow(d), 1:k0), ] }
  d$grp <- cumsum(cut_at(d$face))
  rownames(d) <- NULL
  d
}

#' The net's triangles and land, as sf geometry
#'
#' @param ico,net The icosahedron and its net.
#' @param face_land Land on each face, from [ico_face_land()].
#' @return A list: `tri` (`sf` with `face`) and `land` (`sfc`, one per face).
#' @export
ico_net_layers <- function(ico, net, face_land = NULL) {
  tf <- function(m) sweep(m, 2, net$center) %*% net$R
  tri <- sf::st_sf(face = 1:20, geometry = sf::st_sfc(lapply(net$pos, function(m) { m2 <- tf(m); sf::st_polygon(list(rbind(m2, m2[1, ]))) })))
  land <- NULL
  if (!is.null(face_land)) {
    old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old))); suppressMessages(sf::sf_use_s2(FALSE))
    land <- sf::st_sfc(lapply(1:20, function(i) {
      L <- face_land[[i]]$land
      if (length(L) == 0) return(sf::st_multipolygon())
      K <- solve(cbind(face_land[[i]]$tri, 1), net$pos[[i]])                    # 3 x 2: [x y 1] %*% K
      g <- sf::st_set_crs(sf::st_geometry(L), NA)
      g <- (g * K[1:2, ] + K[3, ] - net$center) * net$R
      g2 <- sf::st_union(sf::st_collection_extract(sf::st_sfc(g), "POLYGON"))
      if (!length(g2) || sf::st_is_empty(g2)) sf::st_multipolygon() else sf::st_cast(g2, "MULTIPOLYGON")[[1]]
    }))
  }
  list(tri = tri, land = land)
}

#' Turn a net on the page
#'
#' Rotates the net so that the long axis of `along` (all the net's corners,
#' or a route from [ico_path()]) runs across the page. Everything placed on
#' the net afterwards is turned too.
#'
#' @param net A `tilesr_net` object.
#' @param along Optional two-column matrix or data frame (`x`, `y`) in the
#'   net's current coordinates; default: the net's corners.
#' @param flip Turn the result upside down (half a turn)?
#' @return The net, with `R` and `center` set.
#' @export
ico_turn <- function(net, along = NULL, flip = FALSE) {
  if (is.null(along)) {
    along <- do.call(rbind, net$pos)
  } else {
    along <- as.matrix(along[, 1:2])
    along <- sweep(along %*% t(net$R), 2, net$center, "+")    # back to unturned coordinates
  }
  pc <- stats::prcomp(along); R <- pc$rotation
  if (R[1, 1] < 0) R[, 1] <- -R[, 1]
  if (det(R) < 0) R[, 2] <- -R[, 2]
  if (flip) R <- -R
  net$R <- R; net$center <- pc$center
  net
}

#' Figure: a Fuller-style map
#'
#' The net's faces, its land, and any lines and points placed on it.
#'
#' @param layers From [ico_net_layers()].
#' @param paths Optional named list of paths from [ico_path()]; names are colors.
#' @param points Optional data frame with `x`, `y`, and optionally `label`,
#'   `colour` and `hjust` (labels go above the points, or beside them with `hjust`: 1 to the left, 0 to the right).
#' @param widths Line widths, one per path.
#' @param title,subtitle,caption Labels.
#' @return A ggplot object.
#' @export
fig_ico_map <- function(layers, paths = NULL, points = NULL, widths = 0.6, title = NULL, subtitle = NULL, caption = NULL) {
  g <- ggplot() + geom_sf(data = layers$tri, fill = "#e8f1f7", colour = "grey60", linewidth = 0.2)
  if (!is.null(layers$land)) g <- g + geom_sf(data = layers$land, fill = "#7a9a6b", colour = NA)
  widths <- rep_len(widths, length(paths))
  for (k in seq_along(paths))
    g <- g + geom_path(data = paths[[k]], aes(.data$x, .data$y, group = .data$grp), colour = names(paths)[k], linewidth = widths[k])
  if (!is.null(points)) {
    col <- if ("colour" %in% names(points)) points$colour else "#b2182b"
    g <- g + geom_point(data = points, aes(.data$x, .data$y), colour = col, size = 1.4)
    if ("label" %in% names(points)) {
      lp <- points[!is.na(points$label), ]
      g <- g + if ("hjust" %in% names(lp))
        geom_text(data = lp, aes(.data$x + 0.05 * (1 - 2 * .data$hjust), .data$y, label = .data$label, hjust = .data$hjust), size = 2.4)
      else geom_text(data = lp, aes(.data$x, .data$y, label = .data$label), size = 2.4, vjust = -0.9)
    }
  }
  g + coord_sf(datum = NA) + labs(title = title, subtitle = subtitle, caption = caption) +
    theme_void(base_size = 8) +
    theme(plot.margin = margin(6, 10, 6, 10), plot.title.position = "plot", plot.caption.position = "plot",
          plot.title = element_text(size = 9.5, face = "bold"), plot.subtitle = element_text(size = 7, colour = "grey30", lineheight = 1.05),
          plot.caption = element_text(size = 5.8, hjust = 0, colour = "grey35"))
}
