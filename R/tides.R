## ---- Tides and daylight: when is the lowest water? (chapter 3) ---------------------------

#' Hourly sea level from a tide gauge (UHSLC)
#'
#' Downloads (once, then reads from a cache) the research-quality hourly
#' sea-level record of a tide gauge from the University of Hawaii Sea Level
#' Center, and returns one calendar year in local time.
#'
#' Station files are named by basin and code, e.g. Yap is `"pacific"`,
#' `"h008b"`; Honolulu is `"pacific"`, `"h057a"`. See the station list at
#' <https://uhslc.soest.hawaii.edu/datainfo/>.
#'
#' @param code File code of the station, e.g. `"h008b"`.
#' @param year The (local) year wanted.
#' @param utc_offset Hours to add to GMT for local time (Yap: 9, Hawaii: -10).
#' @param basin Basin folder of the station: `"pacific"`, `"atlantic"` or `"indian"`.
#' @param cache_dir Folder for downloaded files.
#' @return A data frame with `time` (local), `date`, `hour`, `doy` (day of
#'   year) and `sl` (sea level, mm on the station datum; missing hours are `NA`).
#' @examples
#' \dontrun{
#' yap <- get_tide_hourly("h008b", 1981, utc_offset = 9)
#' }
#' @export
get_tide_hourly <- function(code, year, utc_offset, basin = "pacific", cache_dir = tools::R_user_dir("tilesr", "cache")) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(cache_dir, paste0("uhslc_", code, ".csv"))
  if (!file.exists(f)) {
    utils::download.file(sprintf("https://uhslc.soest.hawaii.edu/data/csv/rqds/%s/hourly/%s.csv", basin, code),
                         f, quiet = TRUE, mode = "wb")
  }
  h <- utils::read.csv(f, header = FALSE, col.names = c("yr", "mo", "dy", "hr", "sl"))
  h <- h[h$yr %in% (year - 1):(year + 1), ]
  h$sl[h$sl == -32767] <- NA
  t <- as.POSIXct(sprintf("%d-%02d-%02d %02d:00", h$yr, h$mo, h$dy, h$hr), tz = "UTC") + utc_offset * 3600
  d <- data.frame(time = t, date = as.Date(format(t, "%Y-%m-%d", tz = "UTC")),
                  hour = as.integer(format(t, "%H", tz = "UTC")), sl = h$sl)
  d <- d[format(d$date, "%Y") == as.character(year), ]
  d$doy <- as.integer(format(d$date, "%j"))
  attr(d, "station") <- code
  d
}

#' Sunrise and sunset
#'
#' Local clock times of sunrise and sunset for days of the year, by the
#' NOAA approximation (good to a minute or two away from the poles).
#'
#' @param doy Days of the year (1 to 366).
#' @param lat,lon Latitude and longitude, decimal degrees.
#' @param utc_offset Hours to add to GMT for local time.
#' @return A data frame: `doy`, `rise` and `set` (hours, local time).
#' @examples
#' sun_times(c(1, 172), lat = 21.3, lon = -157.9, utc_offset = -10)
#' @export
sun_times <- function(doy, lat, lon, utc_offset) {
  g <- 2 * base::pi / 365 * (doy - 1)
  eqt <- 229.18 * (0.000075 + 0.001868 * cos(g) - 0.032077 * sin(g) - 0.014615 * cos(2 * g) - 0.040849 * sin(2 * g))
  dec <- 0.006918 - 0.399912 * cos(g) + 0.070257 * sin(g) - 0.006758 * cos(2 * g) + 0.000907 * sin(2 * g) -
    0.002697 * cos(3 * g) + 0.00148 * sin(3 * g)
  la <- lat * base::pi / 180
  ha <- acos(cos(90.833 * base::pi / 180) / (cos(la) * cos(dec)) - tan(la) * tan(dec)) * 180 / base::pi
  data.frame(doy = doy, rise = (720 - 4 * (lon + ha) - eqt) / 60 + utc_offset,
             set = (720 - 4 * (lon - ha) - eqt) / 60 + utc_offset)
}

#' The lowest water: which hours, and are they in daylight?
#'
#' Marks the hours when the water is below a threshold, and whether each is
#' in daylight. The threshold can be given directly (mm on the station
#' datum) or as the number of hours a year that should fall below it, which
#' is how a published figure is often easiest to match.
#'
#' Levels are also given relative to the mean of the daily lowest levels, a
#' stand-in for mean lower low water (MLLW) when the record carries only its
#' own station datum.
#'
#' @param tides The result of [get_tide_hourly()].
#' @param lat,lon,utc_offset The gauge's position and time zone, for daylight.
#' @param threshold Level in mm (station datum); or `NULL` to use `hours`.
#' @param hours Number of hours that should fall below the threshold.
#' @return `tides` with columns `lev` (m above the stand-in MLLW), `low`,
#'   `daylight`, `rise` and `set`; the threshold (mm and m above MLLW) is in
#'   `attr(, "threshold")`.
#' @export
low_water_hours <- function(tides, lat, lon, utc_offset, threshold = NULL, hours = 309) {
  y <- tides[!is.na(tides$sl), ]
  mllw <- mean(tapply(y$sl, y$date, min))
  if (is.null(threshold)) {
    threshold <- stats::uniroot(function(z) sum(y$sl < z) - hours, range(y$sl) + c(-1, 1))$root
  }
  y$lev <- (y$sl - mllw) / 1000
  y$low <- y$sl < threshold
  sn <- sun_times(y$doy, lat, lon, utc_offset)
  y$rise <- sn$rise
  y$set <- sn$set
  y$daylight <- (y$hour + 0.5) > y$rise & (y$hour + 0.5) < y$set
  attr(y, "threshold") <- c(mm = threshold, m_above_mllw = (threshold - mllw) / 1000)
  y
}

#' Figure: every hour of a year at a tide gauge, with the lowest water marked
#'
#' Panel A shows every hour of the year (hour of day across, day of year
#' down), shaded by water level, with the lowest water in dark red and
#' sunrise and sunset as dashed lines; an optional box marks a field week.
#' Panel B counts the hours of lowest water in each month, in daylight and at
#' night. Together they show when the lowest tides fall at midday.
#'
#' @param low The result of [low_water_hours()].
#' @param lat,lon,utc_offset For the sunrise and sunset lines.
#' @param field Optional first and last dates of a field period to box.
#' @param title,subtitle,caption Text for the figure.
#' @return A patchwork object.
#' @export
fig_tide_hours <- function(low, lat, lon, utc_offset, field = NULL, title = NULL, subtitle = NULL, caption = NULL) {
  yr <- format(low$date[1], "%Y")
  nd <- if (as.integer(yr) %% 4 == 0) 366 else 365
  sn <- sun_times(seq_len(nd), lat, lon, utc_offset)
  mb <- as.integer(format(as.Date(paste0(yr, "-", 1:12, "-15")), "%j"))
  pA <- ggplot(low) +
    geom_tile(aes(.data$hour + 0.5, .data$doy, fill = .data$lev), width = 1, height = 1) +
    scale_fill_gradient(low = "#F2F6FA", high = "#7FA3C2", name = "Water level\n(m above MLLW)",
                        guide = guide_colorbar(barheight = grid::unit(30, "mm"))) +
    geom_tile(data = low[low$low, ], aes(.data$hour + 0.5, .data$doy), fill = "#8B1A1A", width = 1, height = 1.2) +
    geom_path(data = sn, aes(.data$rise, .data$doy), colour = "#C77A0A", linewidth = 0.6, linetype = "22") +
    geom_path(data = sn, aes(.data$set, .data$doy), colour = "#C77A0A", linewidth = 0.6, linetype = "22")
  if (!is.null(field)) {
    fd <- as.integer(format(as.Date(field), "%j"))
    pA <- pA + annotate("rect", xmin = 0, xmax = 24, ymin = fd[1] - 0.5, ymax = fd[2] + 0.5, fill = NA, colour = "grey10", linewidth = 0.35) +
      annotate("segment", x = 24.4, xend = 24.4, y = fd[1], yend = fd[2], colour = "grey10", linewidth = 1.1) +
      annotate("text", x = 24.7, y = mean(fd), label = "field\nweek", hjust = 0, size = 2.4, lineheight = 0.9)
  }
  pA <- pA + scale_x_continuous(breaks = seq(0, 24, 6), limits = c(0, 26.5), expand = c(0, 0), name = "Hour of day (local time)") +
    scale_y_continuous(breaks = mb, labels = month.abb, expand = c(0, 0), name = NULL) +
    theme_minimal(base_size = 8) +
    theme(panel.grid = element_blank(), legend.title = element_text(size = 7), plot.subtitle = element_text(face = "bold", size = 8.5)) +
    labs(subtitle = sprintf("A. All %s hours of %s. Dark red: the lowest water (%d hours). Dashed: sunrise and sunset.%s",
                            format(nrow(low), big.mark = ","), yr, sum(low$low), if (!is.null(field)) " Box: the field week." else ""))
  mo <- as.integer(format(low$date, "%m"))
  cnt <- data.frame(mo = factor(rep(month.abb, 2), levels = month.abb), when = rep(c("daylight", "night"), each = 12),
                    hours = c(tabulate(mo[low$low & low$daylight], 12), tabulate(mo[low$low & !low$daylight], 12)))
  pB <- ggplot(cnt, aes(.data$mo, .data$hours, fill = .data$when)) + geom_col(width = 0.7) +
    scale_fill_manual(values = c(daylight = "#E39B22", night = "#1F4E79"), name = NULL) +
    scale_y_continuous(expand = c(0, 0, 0.05, 0), name = "Hours of lowest water") + xlab(NULL) +
    theme_minimal(base_size = 8) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(), legend.position = c(0.85, 0.85),
          plot.subtitle = element_text(face = "bold", size = 8.5)) +
    labs(subtitle = "B. The lowest water by month, in daylight and at night")
  patchwork::wrap_plots(pA, pB, ncol = 1, heights = c(2.3, 1)) +
    patchwork::plot_annotation(title = title, subtitle = subtitle, caption = caption,
      theme = theme(plot.title = element_text(size = 10, face = "bold"), plot.subtitle = element_text(size = 7.5, colour = "grey25"),
                    plot.caption = element_text(size = 5.8, hjust = 0, colour = "grey35")))
}
