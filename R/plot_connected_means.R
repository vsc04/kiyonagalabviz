#' Connected mean points over discrete x values
#'
#' Draws the same mean points, uncertainty intervals and optional individual
#' dots as [plot_means()], with a line connecting the means within each
#' group/subgroup combination. Lines are drawn behind the points and intervals.
#'
#' @inheritParams plot_means
#' @param x Name of the discrete x column. Numeric values are sorted in
#'   increasing order and displayed at equally spaced positions. Factor levels
#'   define a custom order; character values use alphabetical order.
#' @param preset Panel ratio preset; defaults to `"scatter"`.
#' @param linewidth Width of the connecting lines, uncertainty intervals and
#'   optional horizontal mean markers.
#' @details Each mean summarizes input rows at one x/group/subgroup combination.
#'   For subject-level uncertainty, average to one row per subject and condition
#'   first. Lines join the available means in x order, skipping unobserved
#'   combinations; they do not fit or smooth the data. Without groups, all means
#'   form one line. Use [plot_lines()] for a continuous numeric x axis and ribbons,
#'   or [plot_paired()] to connect individual subjects instead of group means.
#' @return A ggplot object. Use [plot_legend()] for a separate legend.
#' @export
#' @examples
#' d <- expand.grid(subject = 1:6, time = c(0, 2, 5),
#'                  task = c("A", "B"), session = c("first", "second"))
#' d$value <- with(d, time + subject / 3 + (task == "B") + (session == "second"))
#' plot_connected_means(d, "time", "value", group = "task", subgroup = "session",
#'                 palette = "blue_yellow_2", error = "ci")
plot_connected_means <- function(data, x, y, group = NULL,
                            error = c("se", "sd", "ci", "none"),
                            show_points = FALSE, palette = "accent", point_size = 1.5,
                            linewidth = 0.5, dodge_width = 0.8, jitter_width = 0.4,
                            seed = 1, point_style = list(), ..., subgroup = NULL,
                            condition_groups = NULL, preset = "scatter",
                            legend = c("inside", "separate", "none"),
                            mean_line = FALSE, mean_line_width = NULL,
                            point_preset = "grey_filled") {
  error <- match.arg(error)
  legend <- match.arg(legend)
  p <- plot_means(
    data, x, y, group = group, error = error, show_points = show_points,
    palette = palette, point_size = point_size, linewidth = linewidth,
    dodge_width = dodge_width, jitter_width = jitter_width, seed = seed,
    point_style = point_style, ..., subgroup = subgroup,
    condition_groups = condition_groups, preset = preset, legend = legend,
    mean_line = mean_line, mean_line_width = mean_line_width, point_preset = point_preset
  )
  # The mean-point helper has already prepared the combined colour groups.
  # Ungrouped discrete plots need an explicit group to join different x levels.
  line_args <- list(fun = mean, geom = "line", linewidth = linewidth,
                    position = ggplot2::position_dodge(width = dodge_width), na.rm = TRUE)
  if (is.null(group)) {
    line_args$mapping <- ggplot2::aes(group = 1)
    line_args$colour <- kiyonaga_colors$GREY_DARK
  }
  line <- do.call(ggplot2::stat_summary, line_args)
  p$layers <- c(list(line), p$layers)
  attr(p, "kiyonaga_mean_layer") <- attr(p, "kiyonaga_mean_layer") + 1L
  p
}
