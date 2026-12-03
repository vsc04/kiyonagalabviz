#' Histograms and density distributions
#'
#' Histograms use common equal-width bins across groups. An optional density
#' curve uses the density scale, so its height is comparable to the histogram.
#' Density plots use Gaussian kernel density estimation. Groups are overlaid;
#' fill opacity controls overlap, independently of the opaque condition shades.
#'
#' @inheritParams plot_bars
#' @param group Optional primary-condition column. Factor levels select the
#'   primary colours; `subgroup` selects shades within each colour.
#' @param palette Palette name from [kiyonaga_palettes]; defaults to `"accent"`.
#' @param x Name of the numeric variable.
#' @param bins Number of histogram bins. Ignored when `binwidth` is supplied.
#' @param binwidth Optional histogram bin width in x units.
#' @param density Logical; overlay a kernel density curve on the histogram?
#' @param adjust Density bandwidth multiplier.
#' @param fill_alpha Fill opacity between 0 and 1.
#' @param linewidth Histogram outline or density line width.
#' @param preset Panel ratio preset; defaults to `"distribution"`.
#' @return A ggplot object. Use [plot_legend()] for a separate legend.
#' @export
#' @examples
#' plot_histogram(mtcars, "mpg", bins = 10, density = TRUE)
#' plot_density(mtcars, "mpg", group = "am")
plot_histogram <- function(data, x, group = NULL, bins = 30, binwidth = NULL,
                           density = FALSE, palette = "accent", fill_alpha = 0.4,
                           linewidth = 0.5, adjust = 1, ..., subgroup = NULL,
                           condition_groups = NULL, preset = "distribution",
                           legend = c("inside", "separate", "none")) {
  legend <- match.arg(legend)
  check_columns(data, c(x, group, subgroup), numeric = x)
  if (is.null(binwidth)) check_positive(bins, "bins", integer = TRUE)
  else check_positive(binwidth, "binwidth")
  check_positive(adjust, "adjust")
  check_opacity(fill_alpha, "fill_alpha")
  grouping <- prepare_plot_groups(data, group, subgroup, palette, condition_groups)
  mapping <- plot_mapping(x, group = grouping$group)
  if (density) mapping$y <- ggplot2::aes(y = ggplot2::after_stat(.data$density))$y
  p <- ggplot2::ggplot(grouping$data, mapping) +
    do.call(ggplot2::geom_histogram,
            c(list(bins = bins, binwidth = binwidth, position = "identity",
                   alpha = fill_alpha, linewidth = linewidth, na.rm = TRUE),
              plot_colour(grouping, fill = TRUE)))
  if (density) {
    p <- p + do.call(ggplot2::geom_density,
                      c(list(adjust = adjust, linewidth = 0.6, fill = NA, na.rm = TRUE),
                        plot_colour(grouping)))
  }
  p <- p + plot_scales(grouping, palette) + theme_kiyonaga(..., preset = preset)
  finish_plot(p, legend)
}

#' Grouped densities with supplied vertical reference lines
#'
#' Gaussian kernel densities, optionally weighted, or caller-supplied density
#' curves. Reference positions are explicit inputs; no means, modes or tests
#' are computed for the reference lines.
#'
#' @inheritParams plot_histogram
#' @param weight Optional observation-weight column. Weights must be finite and
#'   non-negative, with positive total weight for each estimated group/facet.
#'   KDE weights are normalised within each group/facet. Automatic bandwidth
#'   selection ignores weights, following ggplot2; `adjust` multiplies that
#'   bandwidth. Use precomputed curves for other estimation methods.
#' @param density_y Optional numeric density column in `data`. `NULL` estimates
#'   a KDE from observations; supplying a column draws its values unchanged,
#'   without estimation or renormalisation. Do not combine with `weight`.
#' @param linetypes Optional named vector of curve line types, keyed by group
#'   levels (combined `"group / subgroup"` levels when using subgroups). Without
#'   groups, a single line type is allowed. Group colours and curve line types
#'   appear together in the distribution legend, independently of references.
#' @param references Optional data frame with numeric `xintercept` and character
#'   or factor `label`. Optional `group` values identify distribution groups;
#'   missing groups draw shared lines in `reference_colour`. Group values must
#'   match the curves' group levels, regardless of reference-row order. Additional
#'   facet columns select panels; omitting them (or using `NA`) repeats a line in each panel.
#'   Duplicate rows are removed. Optional `linewidth` and `alpha` columns override
#'   the corresponding reference defaults per line.
#' @param reference_linetypes Named vector of line types keyed by reference
#'   labels. By default use dashed, dotted, dotdash, longdash, twodash, then solid,
#'   in factor-level or first-appearance order. No reference position is inferred.
#' @param reference_colour Neutral colour for shared lines and reference legend
#'   keys. Group-specific lines use the same colour scale as the curves.
#' @param reference_linewidth Default reference width in mm.
#' @param reference_alpha Default reference opacity between 0 and 1.
#' @param group_legend,reference_legend Logical; independently show the
#'   distribution-group and reference-type legends? The existing `legend`
#'   argument controls overall placement/extraction for both.
#' @param group_legend_title Optional distribution legend title; defaults to
#'   the grouping column names.
#' @param reference_legend_title Reference legend title, default `"Reference"`.
#' @param group_legend_nrow,reference_legend_nrow Optional legend row counts.
#' @details Group factor levels fix the palette order, including unused levels;
#'   groups absent in individual facets keep the same colour. Keep factor levels
#'   when splitting data into separate plots for shared legends.
#'   Reference layers do not train position scales or change KDE evaluation.
#'   Use [plot_zoom()] or coordinate limits to change the displayed range; scale
#'   limits/filtering can change estimation. Precomputed values are never scaled
#'   to unit area. `fill_alpha = 0` leaves outlines without filled regions.
#'   Use [plot_layout()] for shared legends and [plot_legend()] for legend-only
#'   export. Different reference and distribution titles keep guides independent.
#' @return A composable ggplot.
#' @export
#' @examples
#' d <- data.frame(value = c(-2, -1, 0, 1, 2, -1, 0, 1, 2, 3),
#'                 task = factor(rep(c("A", "B"), each = 5)), weight = 1)
#' refs <- data.frame(xintercept = c(0, .5, 1.5),
#'                    label = c("Probed reward", "Supplied position", "Supplied position"),
#'                    group = c(NA, "A", "B"))
#' plot_density(d, "value", group = "task", weight = "weight", references = refs,
#'   reference_linetypes = c("Probed reward" = "dashed", "Supplied position" = "dotted"))
plot_density <- function(data, x, group = NULL, palette = "accent", adjust = 1,
                         fill_alpha = 0.2, linewidth = 0.6, ..., subgroup = NULL,
                         condition_groups = NULL, preset = "distribution",
                         legend = c("inside", "separate", "none"), weight = NULL,
                         density_y = NULL, linetypes = NULL, references = NULL,
                         reference_linetypes = NULL, reference_colour = "black",
                         reference_linewidth = .5, reference_alpha = 1,
                         group_legend = TRUE, reference_legend = TRUE,
                         group_legend_title = NULL, reference_legend_title = "Reference",
                         group_legend_nrow = NULL, reference_legend_nrow = NULL) {
  legend <- match.arg(legend)
  check_columns(data, c(x, group, subgroup, weight, density_y), numeric = c(x, weight, density_y))
  check_positive(adjust, "adjust")
  check_opacity(fill_alpha, "fill_alpha")
  check_positive(linewidth, "linewidth")
  if (!is.null(references) && !is.data.frame(references)) stop("`references` must be a data frame.", call. = FALSE)
  for (flag in list(group_legend, reference_legend)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) stop("Legend switches must be TRUE or FALSE.", call. = FALSE)
  }
  for (rows in list(group_legend_nrow, reference_legend_nrow)) if (!is.null(rows)) check_positive(rows, "legend row count", integer = TRUE)
  if (!is.null(weight) && !is.null(density_y)) stop("Precomputed densities cannot also use observation weights.", call. = FALSE)
  if (!is.null(weight) && any(!is.finite(data[[weight]]) | data[[weight]] < 0)) {
    stop("Observation weights must be finite and non-negative.", call. = FALSE)
  }
  if (!is.null(density_y) && any((!is.finite(data[[density_y]]) & !is.na(data[[density_y]])) | data[[density_y]] < 0, na.rm = TRUE)) {
    stop("Precomputed densities must be non-negative finite values or NA.", call. = FALSE)
  }
  grouping <- prepare_plot_groups(data, group, subgroup, palette, condition_groups)
  if (!is.null(grouping$group) && is.null(grouping$limits)) grouping$limits <- levels(grouping$data[[grouping$group]])
  if (!is.null(group_legend_title)) grouping$title <- group_legend_title
  mapping <- plot_mapping(x, y = density_y, group = grouping$group)
  if (!is.null(weight)) mapping$weight <- ggplot2::aes(weight = .data[[weight]])$weight
  curve_types <- density_curve_types(linetypes, grouping)
  if (!is.null(curve_types)) {
    column <- ".kiyonaga_curve_linetype"
    while (column %in% names(grouping$data)) column <- paste0(column, "_")
    grouping$data[[column]] <- if (is.null(grouping$group)) rep(unname(curve_types), nrow(grouping$data)) else
      unname(curve_types[as.character(grouping$data[[grouping$group]])])
    mapping$curve_linetype <- ggplot2::aes(curve_linetype = .data[[column]])$curve_linetype
  }
  params <- c(list(linewidth = linewidth, alpha = fill_alpha, na.rm = TRUE,
                   orientation = "x", outline.type = "upper"), plot_colour(grouping, fill = TRUE))
  if (is.null(density_y)) params$adjust <- adjust
  p <- ggplot2::ggplot(grouping$data, mapping) + ggplot2::layer(
    geom = if (is.null(curve_types)) ggplot2::GeomDensity else GeomKiyonagaDensity,
    stat = if (!is.null(density_y)) "identity" else if (is.null(weight)) ggplot2::StatDensity else StatKiyonagaWeightedDensity,
    position = "identity", params = params,
    show.legend = if (is.null(group)) FALSE else c(colour = TRUE, fill = TRUE, linetype = FALSE, curve_linetype = FALSE)) +
    plot_scales(grouping, palette) + theme_kiyonaga(..., preset = preset)
  if (!is.null(curve_types)) {
    identity_scale <- if (is.numeric(curve_types)) ggplot2::scale_continuous_identity else ggplot2::scale_discrete_identity
    p <- p + identity_scale(aesthetics = "curve_linetype", guide = "none")
  }
  override <- if (is.null(curve_types)) list() else list(linetype = unname(curve_types))
  group_guide <- if (group_legend) ggplot2::guide_legend(order = 1, nrow = group_legend_nrow, byrow = TRUE, override.aes = override) else "none"
  fill_guide <- if (group_legend) ggplot2::guide_legend(order = 1, nrow = group_legend_nrow, byrow = TRUE) else "none"
  p <- p + ggplot2::guides(colour = group_guide, fill = fill_guide)
  if (!is.null(references) && nrow(references)) p <- density_references(
    p, references, grouping, reference_linetypes, reference_colour,
    reference_linewidth, reference_alpha, reference_legend, reference_legend_title,
    reference_legend_nrow)
  finish_plot(p, legend)
}

#' Validate an opacity parameter
#' @noRd
check_opacity <- function(value, name) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value < 0 || value > 1) {
    stop("`", name, "` must be between 0 and 1.", call. = FALSE)
  }
}
