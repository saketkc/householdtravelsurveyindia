.need_ggplot2 <- function(fn) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package `ggplot2` is required for ", fn, "().", call. = FALSE)
  }
}

.nhts_font <- function(preferred, requested = NULL) {
  if (!is.null(requested)) {
    return(requested)
  }
  dev <- names(grDevices::dev.cur())
  if (dev %in% c("pdf", "postscript")) {
    return("")
  }
  if (requireNamespace("systemfonts", quietly = TRUE)) {
    fams <- systemfonts::system_fonts()$family
    if (preferred %in% fams) {
      return(preferred)
    }
  }
  ""
}

#' Publication colour palettes for NHTS charts
#'
#' Returns the colour palettes used across package charts and maps:
#' `"series"` (8 categorical hues in fixed order), `"blues"` (7-step single-hue
#' magnitude ramp) and `"neutral"` (Apple HIG semantic light-mode greys: `ink`,
#' `ink2`, `ink3`, `hairline`, `baseline`, `ref_line`, `empty`).
#'
#' @param name One of `"series"`, `"blues"` or `"neutral"`.
#' @return A character vector of hex colours (named for `"neutral"`).
#' @export
#' @examples
#' nhts_palette("series")
#' nhts_palette("blues")
#' nhts_palette("neutral")
nhts_palette <- function(name = c("series", "blues", "neutral")) {
  switch(match.arg(name),
    series = c(
      "#257de0", "#f47230", "#00b894", "#f2a600",
      "#ee7fac", "#008a17", "#6a4ce2", "#ec4647"
    ),
    blues = c(
      "#cce3fd", "#9dc8f7", "#6aabf1", "#338ced",
      "#2370cd", "#1757ac", "#0e3d7e"
    ),
    neutral = c(
      ink = "#1D1D1F",
      ink2 = "#515154",
      ink3 = "#6E6E73",
      hairline = "#E5E5EA",
      baseline = "#D1D1D6",
      ref_line = "#AEAEB2",
      empty = "#F2F2F7"
    )
  )
}

#' Axis label formatters for NHTS plots
#'
#' Label formatters for `ggplot2` scales. `fmt_abs_pct()` shows negative
#' breaks as positive percentages (for population pyramids). `fmt_hour()`
#' shows clock hours with two digits. `fmt_key_label()` removes a sort key
#' (all text up to and including `"___"`) from discrete labels.
#'
#' @param x Numeric vector of axis breaks, or (`fmt_key_label()`) character
#'   labels.
#' @return A character vector of formatted labels.
#' @export
#' @examples
#' fmt_pct(c(0, 25, 50))
#' fmt_abs_pct(c(-1, 0, 1))
#' fmt_min(c(10, 20, 30))
#' fmt_rs(c(500, 1500))
#' fmt_kmh(c(5, 10, 15))
#' fmt_hour(c(5, 12))
#' fmt_key_label("Pune___Bus")
fmt_pct <- function(x) paste0(x, "%")

#' @rdname fmt_pct
#' @export
fmt_abs_pct <- function(x) paste0(abs(x), "%")

#' @rdname fmt_pct
#' @export
fmt_hour <- function(x) sprintf("%02d", x)

#' @rdname fmt_pct
#' @export
fmt_key_label <- function(x) sub(".*___", "", x)

#' @rdname fmt_pct
#' @export
fmt_min <- function(x) paste(x, "min")

#' @rdname fmt_pct
#' @export
fmt_rs <- function(x) paste("Rs", format(x, big.mark = ",", trim = TRUE))

#' @rdname fmt_pct
#' @export
fmt_kmh <- function(x) paste(x, "km/h")

#' Apple HIG publication themes for NHTS charts and maps
#'
#' `theme_nhts()` is a light-mode theme aligned on a
#' single flush-left title, legend and caption rail (`legend.location = "plot"`).
#' `theme_nhts_map()` adapts it for choropleths by removing axes and showing
#' a flush-left colourbar title.
#'
#' @param grid Direction of major gridlines: `"x"`, `"y"` or `"none"`.
#' @param base_size Base font size in points.
#' @param text_family Font family for body text, ticks and captions. Defaults
#'   to `"SF Pro Text"` when installed on a non-PostScript device, otherwise
#'   the device default sans-serif font (`""`).
#' @param title_family Font family for plot titles and facet strip headers.
#'   Defaults to `"SF Pro Display"` when available, otherwise `""`.
#' @return A `ggplot2` theme object.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
#'     ggplot2::geom_point() +
#'     theme_nhts("y")
#' }
theme_nhts <- function(grid = c("x", "y", "none"), base_size = 11,
                       text_family = NULL,
                       title_family = NULL) {
  .need_ggplot2("theme_nhts")
  grid <- match.arg(grid)
  text_family <- .nhts_font("SF Pro Text", text_family)
  title_family <- .nhts_font("SF Pro Display", title_family)
  n <- nhts_palette("neutral")
  t <- ggplot2::theme_minimal(base_family = text_family, base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        family = title_family, face = "bold", size = 14.5, colour = n[["ink"]],
        lineheight = 1.15, margin = ggplot2::margin(b = 4)
      ),
      plot.subtitle = ggplot2::element_text(
        size = 10.2, colour = n[["ink2"]], margin = ggplot2::margin(b = 12),
        lineheight = 1.25
      ),
      plot.caption = ggplot2::element_text(
        size = 8.2, colour = n[["ink3"]], hjust = 0, lineheight = 1.25,
        margin = ggplot2::margin(t = 12)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.text = ggplot2::element_text(colour = n[["ink2"]], size = 8.8),
      axis.title = ggplot2::element_text(colour = n[["ink2"]], size = 9.2),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 8)),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = n[["hairline"]], linewidth = 0.35),
      legend.position = "top",
      legend.location = "plot",
      legend.justification = "left",
      legend.box.just = "left",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(colour = n[["ink2"]], size = 8.8),
      legend.key.size = ggplot2::unit(10, "pt"),
      legend.margin = ggplot2::margin(0, 0, 8, 0),
      legend.box.spacing = ggplot2::unit(4, "pt"),
      strip.text = ggplot2::element_text(
        family = title_family, face = "bold", colour = n[["ink"]], size = 9.8,
        hjust = 0, margin = ggplot2::margin(b = 6)
      ),
      panel.spacing = ggplot2::unit(16, "pt"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(16, 18, 14, 16)
    )
  if (grid == "x") t <- t + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  if (grid == "y") t <- t + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  if (grid == "none") t <- t + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
  t
}

#' @rdname theme_nhts
#' @export
theme_nhts_map <- function(base_size = 11, text_family = NULL,
                           title_family = NULL) {
  .need_ggplot2("theme_nhts_map")
  n <- nhts_palette("neutral")
  theme_nhts("none",
    base_size = base_size, text_family = text_family,
    title_family = title_family
  ) +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(
        colour = n[["ink2"]], size = 8.6, hjust = 0, margin = ggplot2::margin(b = 4)
      ),
      legend.key.width = ggplot2::unit(36, "pt"),
      legend.key.height = ggplot2::unit(7, "pt")
    )
}

#' Single-hue blue stepped fill scale for NHTS maps and heatmaps
#'
#' @param name Legend title displayed above the colourbar.
#' @param breaks Numeric vector of scale break points, or `ggplot2::waiver()`.
#' @param limits Optional numeric vector of length 2 giving scale limits.
#' @param labels Function or vector formatting legend break labels. Defaults to
#'   comma-formatted numbers.
#' @param n.breaks Optional integer target number of breaks when `breaks` is
#'   `waiver()`.
#' @param na.value Fill colour for missing values.
#' @return A `ggplot2` stepped fill scale.
#' @export
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   scale_fill_nhts_blues("Minutes", breaks = c(15, 25, 35))
#' }
scale_fill_nhts_blues <- function(name = NULL, breaks = ggplot2::waiver(), limits = NULL,
                                  labels = function(x) format(x, big.mark = ",", trim = TRUE),
                                  n.breaks = NULL,
                                  na.value = nhts_palette("neutral")[["empty"]]) {
  .need_ggplot2("scale_fill_nhts_blues")
  ggplot2::scale_fill_stepsn(
    colours = nhts_palette("blues"),
    breaks = breaks,
    n.breaks = n.breaks,
    limits = limits,
    na.value = na.value,
    name = name,
    labels = labels,
    guide = ggplot2::guide_coloursteps(title.position = "top", even.steps = TRUE)
  )
}

#' State and district choropleth maps for NHTS estimates
#'
#' `layer_states_outline()` returns a `ggplot2::geom_sf()` overlay of Indian
#' state boundaries for district maps. `nhts_state_map()` and
#' `nhts_district_map()` attach bharatviz LGD boundaries via
#' [attach_geometry()] and render Apple HIG choropleths.
#'
#' @param data Data frame of estimates (`state` column for state maps;
#'   `state_code` and `district` columns for district maps).
#' @param fill Name of the numeric column to map to polygon fill colour.
#' @param title Chart headline.
#' @param subtitle Optional subtitle text.
#' @param legend_title Title placed above the stepped colourbar.
#' @param breaks Optional break points for [scale_fill_nhts_blues()].
#' @param limits Optional numeric vector of length 2 for scale limits.
#' @param labels Label formatter for the colourbar ticks.
#' @param n.breaks Target number of breaks when `breaks` is `waiver()`.
#' @param min_n Minimum sample size `n` required for a district to be shaded
#'   (when `data` has an `n` column). Smaller samples are set to `NA`.
#' @param scale Optional custom `ggplot2` fill scale overriding
#'   [scale_fill_nhts_blues()].
#' @param note Explanatory note prepended to the caption on district maps.
#' @param border Polygon border colour on district maps.
#' @param colour Line colour for state boundary outlines.
#' @param linewidth Line width for state boundary outlines.
#' @param caption Source caption displayed at the bottom-left.
#' @param cache_dir Cache folder forwarded to [attach_geometry()].
#' @return A `ggplot` object (or a `geom_sf` layer for `layer_states_outline()`).
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   est <- commute_time("worker", by = "state", path = nhts_example())
#'   nhts_state_map(est, "mean_minutes", "Worker commute time", legend_title = "Minutes")
#' }
#' }
layer_states_outline <- function(colour = "white", linewidth = 0.35, cache_dir = tempdir()) {
  .need_ggplot2("layer_states_outline")
  geo <- attach_geometry(data.frame(state = character(0)), "state", cache_dir = cache_dir)
  if (is.null(geo)) {
    return(NULL)
  }
  ggplot2::geom_sf(
    data = geo, fill = NA, colour = colour, linewidth = linewidth,
    inherit.aes = FALSE
  )
}

#' @rdname layer_states_outline
#' @export
nhts_state_map <- function(data, fill, title, subtitle = NULL, legend_title = fill,
                           scale = NULL,
                           breaks = ggplot2::waiver(), limits = NULL,
                           labels = function(x) format(x, big.mark = ",", trim = TRUE),
                           n.breaks = if (inherits(breaks, "waiver")) 6L else NULL,
                           caption = "Source: NHTS 2025\u201326, NSO.",
                           cache_dir = tempdir()) {
  .need_ggplot2("nhts_state_map")
  .data <- ggplot2::.data
  geo <- attach_geometry(data, "state", cache_dir = cache_dir)
  if (is.null(geo)) {
    return(NULL)
  }
  if (is.null(scale)) {
    scale <- scale_fill_nhts_blues(
      name = legend_title, breaks = breaks, limits = limits,
      labels = labels, n.breaks = n.breaks
    )
  }
  ggplot2::ggplot(geo) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data[[fill]]), colour = "white", linewidth = 0.25) +
    ggplot2::coord_sf(expand = FALSE) +
    scale +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption) +
    theme_nhts_map()
}

#' @rdname layer_states_outline
#' @export
nhts_district_map <- function(data, fill, title, subtitle = NULL, legend_title = fill,
                              min_n = 50L, scale = NULL,
                              breaks = ggplot2::waiver(), limits = NULL,
                              labels = function(x) format(x, big.mark = ",", trim = TRUE),
                              n.breaks = if (inherits(breaks, "waiver")) 6L else NULL,
                              note = paste("Grey: fewer than", min_n, "sample commuters, or no boundary."),
                              border = "white",
                              caption = NULL,
                              cache_dir = tempdir()) {
  .need_ggplot2("nhts_district_map")
  .data <- ggplot2::.data
  if (!is.null(min_n) && "n" %in% names(data)) {
    data[[fill]][data$n < min_n] <- NA
  }
  geo <- attach_geometry(data, "district", cache_dir = cache_dir)
  if (is.null(geo)) {
    return(NULL)
  }
  if (is.null(scale)) {
    scale <- scale_fill_nhts_blues(
      name = legend_title, breaks = breaks, limits = limits,
      labels = labels, n.breaks = n.breaks
    )
  }
  if (is.null(caption)) {
    caption <- if (nzchar(note)) paste(note, "Source: NHTS 2025\u201326, NSO.") else "Source: NHTS 2025\u201326, NSO."
  }
  ggplot2::ggplot(geo) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data[[fill]]), colour = border, linewidth = 0.04) +
    layer_states_outline(if (border == "white") "white" else "#8E8E93", cache_dir = cache_dir) +
    ggplot2::coord_sf(expand = FALSE) +
    scale +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption) +
    theme_nhts_map()
}
