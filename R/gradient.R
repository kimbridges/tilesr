## ---- The inverse: species along a gradient, zones drawn on top (chapter 11) ----------------

#' How much of each species lies outside its main zone?
#'
#' Zone maps assume that species stay inside their zones. Given each
#' species' abundance along a gradient and the zones drawn across it, this
#' finds the zone where each species is most abundant and the share of its
#' abundance outside that zone. Low shares mean communities with edges;
#' high shares mean a continuum with lines drawn on top.
#'
#' @param profiles A data frame with columns `species`, `pos` (position along
#'   the gradient: distance, elevation) and `abundance`.
#' @param zones A data frame with columns `zone`, `from` and `to` (positions).
#' @param min_share A zone counts as occupied if it holds at least this share
#'   of the species' abundance.
#' @return A data frame, one row per species: `total`, `main_zone`,
#'   `zones` (number occupied) and `outside` (share outside the main zone),
#'   sorted by `outside`.
#' @examples
#' pr <- data.frame(species = rep(c("a", "b"), each = 4), pos = rep(1:4, 2),
#'                  abundance = c(1, 1, 0, 0, 0, 1, 1, 1))
#' zone_spill(pr, data.frame(zone = c("I", "II"), from = c(0, 2.5), to = c(2.5, 5)))
#' @export
zone_spill <- function(profiles, zones, min_share = 0.02) {
  zones <- zones[order(zones$from), ]
  z <- zones$zone[findInterval(profiles$pos, zones$from, rightmost.closed = TRUE)]
  a <- stats::aggregate(profiles$abundance, list(species = profiles$species, zone = z), sum)
  out <- do.call(rbind, lapply(split(a, a$species), function(s) {
    tot <- sum(s$x)
    data.frame(species = s$species[1], total = tot, main_zone = s$zone[which.max(s$x)],
               zones = sum(s$x > min_share * tot), outside = 1 - max(s$x) / tot)
  }))
  out <- out[out$total > 0, ]
  out[order(out$outside), ]
}

#' Figure: species profiles along a gradient, with zones
#'
#' Each species drawn as a profile of abundance along the gradient, one row
#' per species, with the zones as shaded bands and the sampling sites marked
#' on the axis.
#'
#' @param profiles A data frame: `species`, `pos`, `abundance` (relative, 0 to 1).
#' @param zones A data frame: `zone`, `from`, `to`.
#' @param sites Optional data frame: `pos` and `label` (e.g. site number and elevation).
#' @param order Species from bottom to top (default: as they first appear).
#' @param labels Optional named vector of display names for the species.
#' @param reverse Draw the gradient from right to left (e.g. so uphill runs left to right
#'   when positions are distances down from the top).
#' @param x_label,subtitle Axis label and panel subtitle.
#' @param sec_label Label of the top axis (distance), drawn when `sites` label the bottom one.
#' @return A ggplot object.
#' @export
fig_gradient_profiles <- function(profiles, zones, sites = NULL, order = unique(profiles$species), labels = NULL,
                                  reverse = FALSE, x_label = "Position along the gradient", subtitle = NULL,
                                  sec_label = "Distance along the gradient") {
  L <- max(zones$to)
  tr <- if (reverse) function(p) L - p else identity
  pr <- profiles
  pr$row <- match(pr$species, order); pr$x <- tr(pr$pos)
  pr <- pr[order(pr$row, pr$x), ]
  zn <- zones; zn$x0 <- pmin(tr(zn$from), tr(zn$to)); zn$x1 <- pmax(tr(zn$from), tr(zn$to)); zn$shade <- seq_len(nrow(zn)) %% 2 == 0
  lab <- if (is.null(labels)) order else ifelse(order %in% names(labels), labels[order], order)
  n <- length(order)
  g <- ggplot() +
    geom_rect(data = zn, aes(xmin = .data$x0, xmax = .data$x1, ymin = 0.4, ymax = n + 1.3, fill = .data$shade), colour = NA) +
    scale_fill_manual(values = c(`TRUE` = "#EEF2F6", `FALSE` = "white"), guide = "none") +
    geom_vline(xintercept = unique(c(zn$x0, zn$x1)), colour = "grey45", linewidth = 0.3) +
    geom_text(data = zn, aes(x = (.data$x0 + .data$x1) / 2, y = n + 1.05, label = .data$zone), size = 2.8, fontface = "bold", colour = "grey25") +
    geom_ribbon(data = pr, aes(x = .data$x, ymin = .data$row, ymax = .data$row + 0.9 * .data$abundance, group = .data$species),
                fill = "#4E8F49", colour = "#1E5631", linewidth = 0.25) +
    geom_segment(data = data.frame(r = seq_len(n)), aes(x = 0, xend = L, y = .data$r, yend = .data$r), colour = "grey70", linewidth = 0.2) +
    scale_y_continuous(breaks = seq_len(n), labels = lab, expand = c(0, 0))
  g <- g + if (!is.null(sites)) scale_x_continuous(expand = c(0, 0), breaks = tr(sites$pos), labels = sites$label,
                                                     sec.axis = dup_axis(breaks = pretty(c(0, L)), labels = pretty(c(0, L)), name = sec_label))
           else scale_x_continuous(expand = c(0, 0))
  g + coord_cartesian(xlim = c(0, L)) + labs(x = x_label, y = NULL, subtitle = subtitle) +
    theme_classic(base_size = 8) +
    theme(plot.subtitle = element_text(size = 7.5, face = "bold"), axis.text.y = element_text(size = 6.6),
          axis.text.x = element_text(size = 6.2, lineheight = 0.9), axis.line = element_line(linewidth = 0.3))
}

#' Agreement between two measures of the same profiles
#'
#' For each group (a species), the rank correlation between two measures
#' taken at the same places (e.g. abundance read from a printed figure and
#' cover from the source table). A check that digitized data are faithful.
#'
#' @param data A data frame.
#' @param a,b Names of the two numeric columns.
#' @param group Name of the grouping column.
#' @return A data frame: the group and `rho` (Spearman).
#' @export
profile_agreement <- function(data, a, b, group) {
  s <- split(data, data[[group]])
  data.frame(group = names(s), rho = vapply(s, function(d) stats::cor(d[[a]], d[[b]], method = "spearman"), numeric(1)),
             row.names = NULL)
}

#' Figure: how much of each species lies outside its main zone
#'
#' @param spill The result of [zone_spill()].
#' @param labels Optional named vector of display names for the species.
#' @param x_label,subtitle Labels; in `subtitle`, `{n_multi}`, `{n}` and
#'   `{median}` are replaced by the number of species in more than one zone,
#'   the number of species and the median share (%). Default: `"{n_multi} of {n} species cross zone edges; ..."`.
#' @return A ggplot object.
#' @export
fig_zone_spill <- function(spill, labels = NULL, x_label = "% of the species' abundance outside its main zone",
                           subtitle = NULL) {
  if (is.null(subtitle)) subtitle <- "{n_multi} of {n} species cross zone edges;\nmedian {median}% of a species lies outside its main zone"
  lab <- if (is.null(labels)) spill$species else ifelse(spill$species %in% names(labels), labels[spill$species], spill$species)
  d <- data.frame(lab = factor(lab, levels = lab), out = 100 * spill$outside)
  md <- stats::median(spill$outside)
  sub <- gsub("{n_multi}", sum(spill$zones > 1), subtitle, fixed = TRUE)
  sub <- gsub("{n}", nrow(spill), sub, fixed = TRUE)
  sub <- gsub("{median}", sprintf("%.0f", 100 * md), sub, fixed = TRUE)
  ggplot(d, aes(.data$out, .data$lab)) + geom_col(fill = "#D8743F", width = 0.7) +
    geom_vline(xintercept = 100 * md, linetype = "22", linewidth = 0.3) +
    labs(x = x_label, y = NULL, subtitle = sub) +
    theme_classic(base_size = 8) +
    theme(plot.subtitle = element_text(size = 7.5, face = "bold"), axis.text.y = element_text(size = 6.2), axis.line = element_line(linewidth = 0.3))
}

#' Figure: how records and designed sites cover a gradient
#'
#' A histogram of where opportunistic records (GBIF, herbarium) fall along a
#' gradient, with the designed sampling sites marked beneath it: the
#' contrast between sampling for the question and sampling where it is easy.
#'
#' @param values Positions of the records (e.g. elevations).
#' @param sites Positions of the designed sites.
#' @param binwidth,boundary Histogram bins.
#' @param limits,breaks Axis range and breaks.
#' @param x_label,y_label,subtitle Labels.
#' @return A ggplot object.
#' @export
fig_gradient_coverage <- function(values, sites, binwidth = 50, boundary = 0, limits = NULL, breaks = ggplot2::waiver(),
                                  x_label = "Elevation (m)", y_label = "Records per bin", subtitle = NULL) {
  values <- values[!is.na(values)]
  ggplot() + geom_histogram(aes(values), binwidth = binwidth, boundary = boundary, fill = "grey60", colour = "white", linewidth = 0.2) +
    geom_point(data = data.frame(s = sites), aes(.data$s, -60), shape = 25, fill = "#1E5631", colour = "#1E5631", size = 1.8) +
    scale_x_continuous(limits = limits, breaks = breaks) +
    labs(x = x_label, y = y_label, subtitle = subtitle) +
    theme_classic(base_size = 8) + theme(plot.subtitle = element_text(size = 7.5, face = "bold"), axis.line = element_line(linewidth = 0.3))
}

#' Figure: two measures of the same profiles, side by side
#'
#' For each group (a species), one measure drawn as bars and the other as a
#' line, both scaled to their own maximum, with the rank correlation
#' ([profile_agreement()]) in each panel's title. A check that data
#' digitized from a printed figure agree with the source table.
#'
#' @param data A data frame.
#' @param pos Name of the column of positions (sites), drawn in order.
#' @param bars,line Names of the two numeric columns.
#' @param group Name of the grouping column.
#' @param labels Optional named vector of display names for the groups.
#' @param pos_labels Optional labels for the positions, in order.
#' @param ncol Panel columns.
#' @param x_label,y_label,title,subtitle,caption Labels.
#' @return A ggplot object; the correlations are in `attr(, "rho")`.
#' @export
fig_profile_crosscheck <- function(data, pos, bars, line, group, labels = NULL, pos_labels = NULL, ncol = 2,
                                   x_label = "Position", y_label = "Share of the group's maximum", title = NULL, subtitle = NULL, caption = NULL) {
  rho <- profile_agreement(data, line, bars, group)
  d <- data
  d$g <- d[[group]]
  d$bar_s <- stats::ave(d[[bars]], d$g, FUN = function(z) z / max(z))
  d$line_s <- stats::ave(d[[line]], d$g, FUN = function(z) z / max(z))
  nm <- if (is.null(labels)) d$g else ifelse(d$g %in% names(labels), labels[d$g], d$g)
  d$panel <- sprintf("%s\nrank correlation %.2f", nm, rho$rho[match(d$g, rho$group)])
  lv <- sort(unique(d[[pos]]))
  d$pos <- factor(d[[pos]], levels = lv)
  xl <- if (is.null(pos_labels)) ggplot2::waiver() else function(s) paste0(s, "\n", pos_labels[match(s, lv)])
  g <- ggplot(d, aes(.data$pos)) + geom_col(aes(y = .data$bar_s), fill = "#D8C690", width = 0.75) +
    geom_line(aes(y = .data$line_s, group = 1), colour = "#1E5631", linewidth = 0.6) +
    geom_point(aes(y = .data$line_s), colour = "#1E5631", size = 1.1) +
    facet_wrap(~panel, ncol = ncol) + scale_x_discrete(labels = xl) + scale_y_continuous(breaks = c(0, 0.5, 1)) +
    labs(x = x_label, y = y_label, title = title, subtitle = subtitle, caption = caption) +
    theme_classic(base_size = 8) +
    theme(strip.background = element_blank(), strip.text = element_text(face = "bold", size = 7.5, hjust = 0),
          axis.text.x = element_text(size = 5.6, lineheight = 0.9), plot.title = element_text(size = 10, face = "bold"),
          plot.subtitle = element_text(size = 7, colour = "grey25"), plot.caption = element_text(size = 5.8, hjust = 0, colour = "grey35"),
          axis.line = element_line(linewidth = 0.3))
  attr(g, "rho") <- rho
  g
}
