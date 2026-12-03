# Run from the package root after devtools::load_all(). No tests are performed:
# all p-values below are illustrative, supplied annotation inputs.
dir.create("tools/output/panels", recursive = TRUE, showWarnings = FALSE)
# Keep font measurements on a device that supports installed font families.
metrics_file <- tempfile(fileext = ".pdf")
grDevices::cairo_pdf(metrics_file)
set.seed(92)
observations <- expand.grid(subject = 1:12, condition = c("A", "B", "C"),
                            task = c("first", "second"), session = c("early", "late"))
observations$value <- with(observations, 1 + as.integer(condition) * .5 +
  as.integer(task) * .3 + as.integer(session) * .2 + rnorm(nrow(observations), sd = .25))
means <- plot_means(observations, "condition", "value", group = "task", subgroup = "session",
                     palette = "blue_yellow_2", error = "ci", show_points = TRUE,
                     point_preset = "grey_small", jitter_width = .2) +
  ggplot2::labs(x = "Condition", y = "Value", title = "Mean-point plot")
means <- add_significance(means, data.frame(xmin = c("A", "A", "B"),
  xmax = c("A", "C", "C"), group1 = c("first / early", NA, NA),
  group2 = c("first / late", NA, NA), p = c(.03, .0004, .14)))
boxes <- plot_boxplots(observations, "condition", "value", group = "task", subgroup = "session",
                        palette = "blue_yellow_2", show_points = FALSE) +
  ggplot2::labs(x = "A longer condition-axis label", y = "Outcome with a long\nmultiline axis label", title = "Boxplot")
boxes <- add_significance(boxes, data.frame(xmin = "B", xmax = "C",
  group1 = "second / early", group2 = "second / late", label = "p = 0.024"))
brackets <- plot_layout(list(means, boxes), ncol = 2, panel_width = c(35, 50),
  panel_height = 38, legend = "shared", legend_nrow = 2, labels = c("A", "B"))

curves <- expand.grid(time = seq(0, 10, length.out = 101), task = c("A", "B"))
curves$value <- with(curves, sin(time / 1.8) + as.integer(task) * .4)
curves$lower <- curves$value - .15
curves$upper <- curves$value + .15
curves$segment <- 1
# Keep the first three demonstrations continuous; isolate support gaps in D.
gap_curves <- curves[curves$time < 4 | curves$time > 5, ]
gap_curves$segment <- ifelse(gap_curves$time < 4, 1, 2)
curve <- ggplot2::ggplot(curves, ggplot2::aes(time, value, colour = task, fill = task,
  group = interaction(task, segment))) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), colour = NA, alpha = .2) +
  ggplot2::geom_line(linewidth = .6) + scale_colour_kiyonaga("skyblue_orange") +
  scale_fill_kiyonaga("skyblue_orange") + theme_kiyonaga(preset = "timecourse", font = "Verdana") +
  ggplot2::labs(x = "Time", y = "Value", colour = "Task", fill = "Task")
main <- add_zoom_box(curve, c(3, 7), c(-.2, 1.5), fill = "grey70", alpha = .12) +
  ggplot2::labs(title = "Selected region")
zoom <- plot_zoom(curve, c(3, 7), c(-.2, 1.5), yintercept = 0) + ggplot2::labs(title = "Coordinate zoom")
# Panel B is 28 x 35 mm; shrink both dimensions by the same factor for C.
zoom_size <- c(width = 28, height = 35)
inset_scale <- .4
inset_bounds <- c(1 - zoom_size[1] * inset_scale / 45,
                  1 - zoom_size[2] * inset_scale / 35, 1, 1)
inset <- plot_zoom(curve, c(3, 7), c(-.2, 1.5), inset = inset_bounds,
                    inset_aspect_ratio = zoom_size[2] / zoom_size[1]) +
  ggplot2::labs(title = "Optional inset")
gap_curve <- curve
gap_curve$data <- gap_curves
gap_inset <- plot_zoom(gap_curve, c(3, 7), c(-.2, 1.5), inset = inset_bounds,
                        inset_aspect_ratio = zoom_size[2] / zoom_size[1]) +
  ggplot2::labs(title = "Inset with support gap")
zooms <- plot_layout(list(main, zoom, inset, gap_inset), ncol = 4,
  panel_width = c(45, 28, 45, 45), panel_height = 35, legend = "shared",
  legend_position = "bottom", labels = c("A", "B", "C", "D"))

source("tools/rolling_facet_examples.R")
facet_plots <- rolling_facet_examples()
facets <- plot_layout(list(facet_plots$grid), panel_width = 35, panel_height = 25,
                       legend = "shared", legend_position = "right")
facets_row <- plot_layout(list(facet_plots$row), panel_width = 35, panel_height = 25,
                           legend = "shared", legend_position = "right")
facets_column <- plot_layout(list(facet_plots$column), panel_width = 35, panel_height = 25,
                              legend = "shared", legend_position = "right")
examples <- list(brackets = brackets, zooms = zooms, facets = facets,
                  facets_row = facets_row, facets_column = facets_column)
for (name in names(examples)) for (extension in c("png", "pdf")) {
  file <- file.path("tools/output/panels", paste0(name, ".", extension))
  if (name == "zooms" && extension == "pdf") {
    # Cairo embeds the example's installed font rather than substituting it.
    size <- c(grid::convertWidth(sum(examples[[name]]$widths), "mm", valueOnly = TRUE),
              grid::convertHeight(sum(examples[[name]]$heights), "mm", valueOnly = TRUE))
    ggplot2::ggsave(file, examples[[name]], width = size[1], height = size[2],
                    units = "mm", bg = "white", device = grDevices::cairo_pdf)
  } else nice_save(file, examples[[name]], dpi = if (name == "zooms") 300 else 180, bg = "white")
}
# README preview uses the same layout as the PNG/PDF validation example.
nice_save("man/figures/annotations-layouts.svg", brackets, bg = "white")
nice_save("man/figures/rolling-facets.svg", facets, bg = "white")
nice_save("man/figures/rolling-facets-row.svg", facets_row, bg = "white")
nice_save("man/figures/rolling-facets-column.svg", facets_column, bg = "white")
grDevices::dev.off()
unlink(metrics_file)
