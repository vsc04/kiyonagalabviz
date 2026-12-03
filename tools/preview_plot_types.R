# Run from the package root after devtools::load_all().
if (!requireNamespace("svglite", quietly = TRUE)) stop("Install svglite first.")
set.seed(24)
d <- expand.grid(subject = factor(1:12), task = factor(c("A", "B")),
                 session = factor(c("1", "2")), time = seq(0, 1, length.out = 21))
d$value <- as.integer(d$task) + as.integer(d$session) * 0.4 +
  sin(d$time * 4) + as.integer(d$subject) * 0.07 + rnorm(nrow(d), sd = 0.35)
scatter_example <- expand.grid(time = seq(0, 1, length.out = 12),
                                task = factor(c("A", "B")), subject = 1:2)
scatter_example$value <- with(scatter_example,
  1 + 0.5 * as.integer(task) + time * ifelse(task == "A", 1.2, -0.6) +
    0.2 * sin(seq_len(nrow(scatter_example)) * 1.7))
set.seed(53)
raincloud_example <- expand.grid(subject = 1:35, task = c("A", "B"),
                                  session = c("first", "second"))
raincloud_example$value <- with(raincloud_example,
  rnorm(nrow(raincloud_example), sd = .55) + (task == "B") + .4 * (session == "second"))
plots <- list(
  "Mean bars" = plot_bars(d, "task", "value", group = "task", subgroup = "session",
                           palette = "blue_yellow_2", show_points = FALSE),
  "Mean points" = plot_means(d, "task", "value", group = "task", subgroup = "session",
                             palette = "blue_yellow_2", error = "ci"),
  "Connected means" = plot_connected_means(d[d$time %in% c(0, 0.25, 0.5, 0.75, 1), ],
                                      "time", "value", group = "task", subgroup = "session",
                                      palette = "blue_yellow_2", error = "ci"),
  "Scatterplot" = plot_scatter(scatter_example, "time", "value", group = "task", fit = TRUE,
                                palette = "skyblue_orange"),
  "Fits and binned means" = plot_predictions(d, "time", "value", group = "task",
                                             subgroup = "session", palette = "blue_yellow_2"),
  "Histogram and density" = plot_histogram(d, "value", group = "task", density = TRUE),
  "Density distributions" = plot_density(d, "value", group = "task"),
  "Boxplots" = plot_boxplots(d[d$time == 0, ], "task", "value", group = "task"),
  "Rainclouds" = plot_raincloud(raincloud_example, "task", "value", group = "task",
                                subgroup = "session", palette = "blue_yellow_2") +
    ggplot2::labs(x = "Task", y = "Value"),
  "Connected subjects" = plot_paired(d, "task", "value", subject = "subject"),
  "Rolling means" = plot_lines(d, "time", "value", subject = "subject", group = "task",
                                rolling_window = 0.15),
  "Timecourse" = plot_timecourse(d, "time", "value", group = "task", window = c(0.6, 0.8))
)
overview_columns <- 2
overview_rows <- ceiling(length(plots) / overview_columns)
svglite::svglite("man/figures/plot-types.svg", width = 9, height = 3 * overview_rows)
draw_plot_types <- function() {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(overview_rows, overview_columns)))
  for (i in seq_along(plots)) {
    p <- plots[[i]] + ggplot2::labs(title = names(plots)[i]) +
      ggplot2::theme(plot.margin = ggplot2::margin(8, 12, 8, 8))
    print(p, newpage = FALSE,
          vp = grid::viewport(layout.pos.row = (i - 1) %/% overview_columns + 1,
                               layout.pos.col = (i - 1) %% overview_columns + 1))
  }
  grid::popViewport()
}
draw_plot_types()
grDevices::dev.off()
