## ---- Choropleths and the denominator (chapter 5) ---------------------------------------

#' Equal-sized classes (quantiles)
#'
#' Sorts values into `n` classes holding about the same number of areas
#' each, with labels such as "0.4-1.2". Quantile classes make every class
#' visible on the map, at the cost of unequal class widths.
#'
#' @param x Numeric values.
#' @param n Number of classes.
#' @param digits Decimal places in the labels.
#' @return A factor; the class limits are in `attr(, "breaks")`.
#' @examples
#' quantile_classes(c(1, 5, 2, 8, 3, 9, 4, 7, 6, 10), 5)
#' @export
quantile_classes <- function(x, n = 5, digits = 0) {
  q <- unique(stats::quantile(x, seq(0, 1, length.out = n + 1), na.rm = TRUE))
  fmt <- function(v) formatC(v, format = "f", digits = digits, big.mark = ",")
  labs <- paste0(fmt(utils::head(q, -1)), "\u2013", fmt(q[-1]))
  out <- cut(x, q, include.lowest = TRUE, labels = labs)
  attr(out, "breaks") <- q
  out
}

#' Figure: a choropleth of classes
#'
#' Areas filled by a class (from [quantile_classes()] or [value_classes()]),
#' with an optional subtitle naming the areas with the highest values.
#'
#' @param areas An `sf` object of polygons.
#' @param classes A factor of classes, one per area.
#' @param palette A ColorBrewer palette name, or a vector of colors.
#' @param title,subtitle Text for the panel.
#' @param points Optional `sf` points drawn on top (the things counted).
#' @param borders Optional `sf` outlines drawn on top (states, islands).
#' @param legend_title Legend title.
#' @return A ggplot object.
#' @export
fig_choropleth <- function(areas, classes, palette = "Greens", title = NULL, subtitle = NULL,
                           points = NULL, borders = NULL, legend_title = NULL) {
  areas$.cls <- classes
  g <- ggplot() + geom_sf(data = areas, aes(fill = .data$.cls), colour = if (is.null(borders)) "white" else NA, linewidth = 0.2)
  if (!is.null(borders)) g <- g + geom_sf(data = sf::st_transform(borders, sf::st_crs(areas)), fill = NA, colour = "white", linewidth = 0.15)
  if (!is.null(points)) g <- g + geom_sf(data = sf::st_transform(points, sf::st_crs(areas)), size = 0.25, alpha = 0.5)
  sc <- if (length(palette) == 1) scale_fill_brewer(palette = palette, name = legend_title, drop = FALSE)
        else scale_fill_manual(values = palette, name = legend_title, drop = FALSE)
  g + sc + coord_sf(datum = NA) + labs(title = title, subtitle = subtitle) + theme_void(base_size = 8) +
    theme(legend.position = "right", legend.key.size = grid::unit(3, "mm"), legend.text = element_text(size = 6.5),
          plot.title = element_text(size = 8.5, face = "bold"), plot.subtitle = element_text(size = 7, colour = "grey30"),
          plot.tag = element_text(face = "bold", size = 9))
}

#' Figure: one count, three maps
#'
#' The same count drawn three ways: as a raw number, per person and per
#' unit of land. Each map sorts the areas into equal-sized classes, so the
#' three maps can disagree only because the denominators do. The rank
#' agreement between the maps is given in the subtitle.
#'
#' @param areas An `sf` object of polygons.
#' @param count,population,land Names of the columns of `areas`: the count,
#'   the population and the land area (km^2).
#' @param name Column used to name the areas with the highest values.
#' @param per_people,per_land Multipliers: e.g. per million people, per 10,000 km^2.
#' @param what Word for the things counted, for titles.
#' @param title,caption Figure text.
#' @return A patchwork object; the three rates are in `attr(, "rates")`.
#' @export
fig_count_three_ways <- function(areas, count, population, land, name, per_people = 1e6, per_land = 1e4,
                                 what = "count", title = NULL, caption = NULL) {
  d <- sf::st_drop_geometry(areas)
  v <- list(d[[count]], d[[count]] / d[[population]] * per_people, d[[count]] / d[[land]] * per_land)
  top3 <- function(x) paste(d[[name]][order(-x)][1:3], collapse = ", ")
  num <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  ttl <- c(sprintf("Number of %s", what), sprintf("%s per %s residents", tools::toTitleCase(what), num(per_people)),
           sprintf("%s per %s km\u00b2 of land", tools::toTitleCase(what), num(per_land)))
  pals <- c("Greens", "Purples", "Oranges")
  pp <- lapply(1:3, function(i) fig_choropleth(areas, quantile_classes(v[[i]], 5, if (i == 1) 0 else 1), pals[i], ttl[i],
                                               sprintf("Highest: %s", top3(v[[i]]))) + labs(tag = letters[i]))
  rho <- function(a, b) stats::cor(a, b, method = "spearman", use = "complete.obs")
  out <- patchwork::wrap_plots(pp, ncol = 1) +
    patchwork::plot_annotation(title = title,
      subtitle = sprintf("Each map sorts the areas into five equal-sized classes. Rank agreement: count vs per resident %.2f; count vs per area %.2f.",
                         rho(v[[1]], v[[2]]), rho(v[[1]], v[[3]])),
      caption = caption,
      theme = theme(plot.title = element_text(size = 9, face = "bold"), plot.subtitle = element_text(size = 7.5),
                    plot.caption = element_text(size = 6, hjust = 0, colour = "grey35")))
  attr(out, "rates") <- data.frame(name = d[[name]], count = v[[1]], per_people = v[[2]], per_land = v[[3]])
  out
}

#' Sum point values into several sets of boundaries
#'
#' The same people (or records), summed into different sets of areas:
#' counties, islands, climate zones, census tracts. Each point carries a
#' count and, optionally, its own land area (as census blocks do); a set of
#' areas may instead carry its own land area. The result gives the density
#' in every area of every set, so the sets can be drawn with the same classes.
#'
#' @param points An `sf` object of points.
#' @param sets A named list of `sf` polygon sets.
#' @param value Column of `points` to sum (e.g. population).
#' @param land Column of `points` with each point's land area (km^2). A set
#'   whose areas carry their own `area_km2` column uses that instead (e.g.
#'   climate zones measured from grid cells); with neither, the geometric area.
#' @param assign `"nearest"` (each point to the nearest area, so coastal
#'   points falling just outside still count) or `"within"`.
#' @param threshold A density; the share of the total living in areas above it is reported.
#' @return A named list of `sf` objects, each with `total`, `km2` and
#'   `density`; the share above `threshold` per set is in `attr(, "share_above")`.
#' @export
sum_into_areas <- function(points, sets, value, land = NULL, assign = c("nearest", "within"), threshold = 500) {
  assign <- match.arg(assign)
  out <- lapply(sets, function(a) {
    p <- sf::st_transform(points, sf::st_crs(a))
    idx <- if (assign == "nearest") sf::st_nearest_feature(p, a) else
      vapply(sf::st_intersects(p, a), function(i) if (length(i)) i[1] else NA_integer_, integer(1))
    v <- sf::st_drop_geometry(p)[[value]]
    a$total <- as.numeric(tapply(v, factor(idx, levels = seq_len(nrow(a))), sum))
    a$total[is.na(a$total)] <- 0
    a$km2 <- if ("area_km2" %in% names(a)) a$area_km2 else if (!is.null(land)) {
      k <- as.numeric(tapply(sf::st_drop_geometry(p)[[land]], factor(idx, levels = seq_len(nrow(a))), sum)); k[is.na(k)] <- 0; k
    } else as.numeric(sf::st_area(a)) / 1e6
    a$density <- ifelse(a$km2 > 0, a$total / a$km2, NA)
    a
  })
  attr(out, "share_above") <- vapply(out, function(a) sum(a$total[!is.na(a$density) & a$density > threshold]) / sum(a$total), numeric(1))
  out
}

#' Figure: one count, several sets of boundaries
#'
#' Small multiples of the same total drawn in different sets of areas, with
#' the same density classes in every panel and one shared legend. Shows how
#' much of a choropleth comes from the boundaries rather than the data.
#'
#' @param sets The result of [sum_into_areas()].
#' @param breaks,labels Density classes (limits and labels).
#' @param palette Colors, one per class.
#' @param titles Panel titles (default: the set names).
#' @param label_cols Optional named list: for a set, a column of its areas to
#'   label with the density.
#' @param xlim,ylim Optional common map limits.
#' @param legend_title,title,subtitle,caption Figure text.
#' @return A patchwork object.
#' @export
fig_boundary_sets <- function(sets, breaks, labels, palette, titles = names(sets), label_cols = list(),
                              xlim = NULL, ylim = NULL, legend_title = "Density",
                              title = NULL, subtitle = NULL, caption = NULL) {
  cls <- function(d) factor(labels[findInterval(d, breaks, rightmost.closed = TRUE)], levels = labels)
  pal <- stats::setNames(palette, labels)
  fmt <- function(d) ifelse(d == 0, "0", ifelse(d < 10, formatC(d, format = "f", digits = 1), formatC(round(d), format = "d", big.mark = ",")))
  pp <- lapply(seq_along(sets), function(i) {
    a <- sets[[i]]; a$.cls <- cls(a$density)
    g <- ggplot() + geom_sf(data = a, aes(fill = .data$.cls), colour = "grey35", linewidth = if (nrow(a) > 50) 0.05 else 0.15) +
      scale_fill_manual(values = pal, drop = FALSE, guide = "none")
    lc <- label_cols[[names(sets)[i]]]
    if (!is.null(lc)) {
      pt <- suppressWarnings(sf::st_point_on_surface(a[!is.na(a$density), ]))
      xy <- sf::st_coordinates(pt)
      g <- g + annotate("text", x = xy[, 1], y = xy[, 2], label = paste0(pt[[lc]], "\n", fmt(pt$density)), size = 2.2, lineheight = 0.9)
    }
    g + coord_sf(xlim = xlim, ylim = ylim, expand = FALSE, datum = NA) + labs(subtitle = titles[i]) + theme_void(base_size = 8) +
      theme(plot.subtitle = element_text(size = 8, face = "bold"), panel.background = element_rect(fill = "#f4f8fb", colour = NA))
  })
  leg_df <- data.frame(cls = factor(labels, levels = labels), x = seq_along(labels))
  leg <- ggplot(leg_df, aes(.data$x, 1, fill = .data$cls)) + geom_tile(width = 0.96, height = 0.5, colour = "grey50", linewidth = 0.15) +
    geom_text(aes(y = 0.45, label = .data$cls), size = 2.3, vjust = 1) +
    annotate("text", x = 0.52, y = 1.5, label = legend_title, hjust = 0, size = 2.6, fontface = "bold") +
    scale_fill_manual(values = pal, guide = "none") + scale_y_continuous(limits = c(0.1, 1.65)) + coord_cartesian(clip = "off") + theme_void()
  patchwork::wrap_plots(patchwork::wrap_plots(pp, ncol = 2), leg, ncol = 1, heights = c(1, 0.12)) +
    patchwork::plot_annotation(title = title, subtitle = subtitle, caption = caption,
      theme = theme(plot.title = element_text(size = 10, face = "bold"), plot.subtitle = element_text(size = 7.5, colour = "grey25"),
                    plot.caption = element_text(size = 6, hjust = 0, colour = "grey35")))
}

#' Figure: share of things counted against share of land, by category
#'
#' Side-by-side bars comparing, for each category (a hardiness zone, a
#' biome), its share of the things counted with its share of the land. A
#' category whose first bar is the taller one holds more than its area
#' would predict.
#'
#' @param category Category labels, in the order to draw.
#' @param share_count,share_land Percentages.
#' @param what Word for the things counted.
#' @param x_label,title Axis label and title.
#' @return A ggplot object.
#' @export
fig_share_bars <- function(category, share_count, share_land, what = "count", x_label = NULL, title = NULL) {
  a <- sprintf("Share of %s", what)
  L <- rbind(data.frame(cat = category, pct = share_count, what = a), data.frame(cat = category, pct = share_land, what = "Share of land"))
  L$cat <- factor(L$cat, levels = unique(category))
  L$what <- factor(L$what, levels = c(a, "Share of land"))
  ggplot(L, aes(.data$cat, .data$pct, fill = .data$what)) + geom_col(position = position_dodge(0.8), width = 0.75) +
    scale_fill_manual(values = stats::setNames(c("#238b45", "grey70"), c(a, "Share of land")), name = NULL) +
    labs(x = x_label, y = "%", title = title) + theme_minimal(base_size = 8) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), legend.position = c(0.88, 0.85),
          plot.title = element_text(size = 8), plot.tag = element_text(face = "bold", size = 9))
}
