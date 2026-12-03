# Shared data and plots for the rolling-average faceting examples.
rolling_facet_examples <- function() {
  d <- expand.grid(subject = 1:8, time = 0:40,
                   task = c("A", "B"), session = c("Early", "Late"),
                   duration = c("Short", "Long"))
  d$time <- d$time / 8 * ifelse(d$duration == "Short", 1, 2)
  d$value <- with(d, 1 + .4 * sin(time / 2) + .25 * (task == "B") +
                    1.5 * (session == "Late") + .12 * sin(subject))
  rolling <- function(data) {
    plot_lines(data, "time", "value", subject = "subject", group = "task",
                rolling_window = .5, palette = "skyblue_orange", error = "se") +
      ggplot2::labs(x = "Time", y = "Value", colour = "Task", fill = "Task")
  }
  list(
    grid = rolling(d) + ggplot2::facet_grid(
      rows = ggplot2::vars(session), cols = ggplot2::vars(duration),
      scales = "free", axes = "margins") + ggplot2::labs(title = "Rolling averages"),
    row = rolling(d[d$session == "Early", ]) + ggplot2::facet_grid(
      cols = ggplot2::vars(duration), scales = "free_x", axes = "margins") +
      ggplot2::labs(title = "Rolling averages: one row"),
    column = rolling(d[d$duration == "Long", ]) + ggplot2::facet_grid(
      rows = ggplot2::vars(session), scales = "free_y", axes = "margins") +
      ggplot2::labs(title = "Rolling averages: one column")
  )
}
