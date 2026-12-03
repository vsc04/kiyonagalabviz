#' Raincloud plots with half densities, boxes and individual observations
#'
#' Each column combines a density on the right, a narrow boxplot at its centre,
#' and individual observations on the left. Boxes use the same median, IQR and
#' 1.5 IQR whiskers as [plot_boxplots()]. No tests are performed.
#'
#' @inheritParams plot_boxplots
#' @param point_preset Individual-dot style from [kiyonaga_point_presets];
#'   defaults to `"colour_filled"`, matching group/subgroup colours.
#' @param point_style Named list overriding the individual-dot preset, e.g.
#'   `point_style = list(size = 1.5)`.
#' @param adjust Density bandwidth multiplier, as in [plot_density()].
#' @param bw Density bandwidth or bandwidth rule passed to
#'   [ggplot2::stat_ydensity()].
#' @param trim Trim each density to its observed range? Defaults to `TRUE`.
#' @param density_scale Density width scaling: `"width"` (equal maximum widths),
#'   `"area"` (equal areas before trimming), or `"count"` (areas proportional
#'   to observation counts). This controls visual widths, not observation weights.
#' @param fill_alpha Density fill opacity; defaults to 0.2.
#' @param box_width Box width as a fraction of its column slot (default 0.12,
#'   maximum 0.18).
#' @param jitter_width Full horizontal jitter span as a fraction of a column
#'   slot (default 0.25, between 0 and 0.3). Outcomes are never jittered.
#' @param preset Panel ratio preset; defaults to `"raincloud"`, with height /
#'   width `3.10 / (1.5 * n_bars)`. At a fixed panel height, each column receives
#'   1.5 times the width of the `"bars"` preset. Other ratio presets remain available.
#' @param n_bars Optional manual column count, retaining the naming used by
#'   [plot_bars()]. Counts observed x/group/subgroup combinations with finite
#'   outcomes by default; [nice_save()] refreshes the count after faceting using
#'   the largest number of columns in a panel.
#' @details Colours, subgroup shades, individual-dot presets, fonts and legends
#'   follow the other package helpers. A column with fewer than two observations
#'   retains its box and dots but has no density estimate. Coordinate zooms leave
#'   estimates unchanged; filtering and scale limits can change them. Facets are
#'   added with ordinary ggplot2 facet functions. The preset only sets a ratio;
#'   whole-figure export width determines actual column width.
#' @return A composable ggplot. Use [plot_legend()] for legend-only export and
#'   [plot_layout()] for shared layouts.
#' @export
#' @examples
#' plot_raincloud(iris, "Species", "Sepal.Length", group = "Species")
#' d <- expand.grid(subject = 1:12, task = c("A", "B"),
#'                  session = c("first", "second"))
#' d$value <- with(d, sin(subject) + (task == "B") + .3 * (session == "second"))
#' plot_raincloud(d, "task", "value", group = "task", subgroup = "session",
#'                palette = "blue_yellow_2", point_style = list(size = 1.5))
plot_raincloud <- function(data, x, y, group = NULL, show_points = TRUE,
                           palette = "accent", adjust = 1, bw = "nrd0", trim = TRUE,
                           density_scale = c("width", "area", "count"), fill_alpha = .2,
                           box_width = .12, linewidth = .5, dodge_width = .8,
                           jitter_width = .25, seed = 1, point_style = list(), ...,
                           subgroup = NULL, condition_groups = NULL, preset = "raincloud",
                           legend = c("inside", "separate", "none"),
                           point_preset = "colour_filled", n_bars = NULL) {
  legend <- match.arg(legend)
  density_scale <- match.arg(density_scale)
  check_columns(data, c(x, y, group, subgroup), numeric = y)
  check_positive(adjust, "adjust")
  check_positive(linewidth, "linewidth")
  check_positive(dodge_width, "dodge_width")
  check_positive(box_width, "box_width")
  if (box_width > .18) stop("`box_width` must be at most 0.18 of a column slot.", call. = FALSE)
  check_opacity(fill_alpha, "fill_alpha")
  if (!is.numeric(jitter_width) || length(jitter_width) != 1L ||
      !is.finite(jitter_width) || jitter_width < 0 || jitter_width > .3) {
    stop("`jitter_width` must be between 0 and 0.3 of a column slot.", call. = FALSE)
  }
  for (flag in list(show_points, trim)) if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
    stop("`show_points` and `trim` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed < 0 || seed != floor(seed)) {
    stop("`seed` must be a non-negative whole number.", call. = FALSE)
  }
  grouping <- prepare_plot_groups(data, group, subgroup, palette, condition_groups)
  data <- as_factors(grouping$data, x)
  column <- ".kiyonaga_rain_group"
  while (column %in% names(data)) column <- paste0(column, "_")
  data[[column]] <- if (is.null(grouping$group)) data[[x]] else
    interaction(data[[x]], data[[grouping$group]], drop = TRUE, lex.order = TRUE)
  mapping <- plot_mapping(x, y, grouping$group)
  mapping$group <- ggplot2::aes(group = .data[[column]])$group
  position <- ggplot2::position_dodge(width = dodge_width, preserve = "single")
  p <- ggplot2::ggplot(data, mapping) + ggplot2::layer(
    geom = GeomKiyonagaRaincloud, stat = StatKiyonagaRaincloud, position = position,
    params = c(list(adjust = adjust, bw = bw, trim = trim, scale = density_scale,
      width = dodge_width, linewidth = linewidth, alpha = fill_alpha, na.rm = TRUE,
      orientation = "x", drop = FALSE, quantiles = NULL), plot_colour(grouping, fill = TRUE))) +
    ggplot2::geom_boxplot(width = box_width * dodge_width, linewidth = linewidth,
      position = position, colour = kiyonaga_colors$GREY_DARK,
      outlier.shape = if (show_points) NA else 19, outlier.size = 1,
      na.rm = TRUE, show.legend = FALSE)
  if (is.null(grouping$group)) p$layers[[2]]$aes_params$fill <- kiyonaga_colors$GREY_LIGHT
  if (show_points) {
    style <- resolve_point_style(point_preset, point_style)
    if (is.null(grouping$group) && is.null(style$colour)) style$colour <- kiyonaga_colors$GREY_DARK
    args <- c(list(position = ggplot2::ggproto(NULL, PositionKiyonagaRain,
      width = dodge_width, preserve = "single", jitter_width = jitter_width, seed = seed),
      show.legend = FALSE, na.rm = TRUE), style)
    args <- args[!vapply(args, is.null, logical(1))]
    p <- p + do.call(ggplot2::geom_point, args)
  }
  automatic <- is.null(n_bars)
  if (automatic) n_bars <- nrow(unique(data[is.finite(data[[y]]), c(x, grouping$group), drop = FALSE]))
  p <- p + plot_scales(grouping, palette) + theme_kiyonaga(..., preset = preset, n_bars = n_bars)
  if (automatic && !is.null(preset) && !is.null(get_plot_preset(preset)$reference_bars) &&
      !"aspect_ratio" %in% names(list(...))) {
    attr(p, "kiyonaga_bar_preset") <- preset
    attr(p, "kiyonaga_bar_aspect") <- p$theme$aspect.ratio
  }
  finish_plot(p, legend)
}

# Keep the ordinary violin stat; only change its outline at draw time.
GeomKiyonagaRaincloud <- ggplot2::ggproto("GeomKiyonagaRaincloud", ggplot2::GeomViolin,
  draw_group = function(self, data, ..., quantile_gp = list(linetype = 0), flipped_aes = FALSE) {
    if (nrow(data) < 2 || all(!is.finite(data$violinwidth))) return(grid::nullGrob())
    slot <- data$xmax - data$xmin
    data$xmax <- data$x + .45 * slot
    data$x <- data$x + .10 * slot
    data$xmin <- data$x
    ggplot2::GeomViolin$draw_group(data, ..., quantile_gp = quantile_gp, flipped_aes = flipped_aes)
  }
)

PositionKiyonagaRain <- ggplot2::ggproto("PositionKiyonagaRain", ggplot2::PositionDodge,
  jitter_width = .25, seed = 1,
  compute_panel = function(self, data, params, scales) {
    data <- ggplot2::PositionDodge$compute_panel(data, params, scales)
    slot <- params$width / params$n
    # Keep the inner edge of the dot band beside the box; the small buffer
    # allows for dot radius when matching the density-side gap.
    offset <- .12 + self$jitter_width / 2
    shift <- with_seed(self$seed, stats::runif(nrow(data), -.5, .5)) * self$jitter_width * slot - offset * slot
    data$x <- data$x + shift
    data
  }
)

# Retain singleton slots without attempting a KDE or dropping their neighbours.
StatKiyonagaRaincloud <- ggplot2::ggproto("StatKiyonagaRaincloud", ggplot2::StatYdensity,
  compute_group = function(data, scales, width = NULL, ...) {
    if (nrow(data) < 2) return(data.frame(x = data$x[1], y = data$y[1],
      density = 0, scaled = 0, count = 0, n = 1,
      width = if (is.null(width)) .8 else width))
    ggplot2::StatYdensity$compute_group(data, scales, width = width, ...)
  },
  compute_panel = function(self, data, scales, width = NULL, bw = "nrd0", adjust = 1,
                           trim = TRUE, scale = "width", na.rm = TRUE, drop = FALSE,
                           flipped_aes = FALSE, quantiles = NULL) {
    out <- ggplot2::ggproto_parent(ggplot2::Stat, self)$compute_panel(data, scales,
      width = width, bw = bw, adjust = adjust, trim = trim, na.rm = na.rm,
      drop = FALSE, quantiles = NULL)
    if (!nrow(out)) return(out)
    peak <- max(c(0, out$density), na.rm = TRUE)
    if (peak == 0) peak <- 1
    out$violinwidth <- switch(scale, width = out$scaled, area = out$density / peak,
      count = out$density / peak * out$n / max(out$n))
    out$flipped_aes <- FALSE
    out
  }
)
