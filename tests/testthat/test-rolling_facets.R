rolling_facet_data <- function() {
  d <- expand.grid(subject = 1:4, time = 0:20,
                   task = c("A", "B"), session = c("Early", "Late"),
                   duration = c("Short", "Long"))
  d$time <- d$time / 4 * ifelse(d$duration == "Short", 1, 2)
  d$value <- with(d, sin(time / 2) + (task == "B") / 4 +
                   2 * (session == "Late") + subject / 10)
  d
}

rolling_facet_plot <- function(d) {
  plot_lines(d, "time", "value", subject = "subject", group = "task", rolling_window = .5)
}

test_that("rolling facet grids share x within columns and y within rows", {
  d <- rolling_facet_data()
  p <- rolling_facet_plot(d) + ggplot2::facet_grid(
    rows = ggplot2::vars(session), cols = ggplot2::vars(duration),
    scales = "free", axes = "margins")
  b <- ggplot2::ggplot_build(p)
  layout <- b$layout$layout
  expect_equal(nrow(layout), 4)
  for (col in unique(layout$COL)) {
    ids <- which(layout$COL == col)
    expect_equal(b$layout$panel_params[[ids[1]]]$x.range, b$layout$panel_params[[ids[2]]]$x.range)
  }
  for (row in unique(layout$ROW)) {
    ids <- which(layout$ROW == row)
    expect_equal(b$layout$panel_params[[ids[1]]]$y.range, b$layout$panel_params[[ids[2]]]$y.range)
  }
  expect_false(identical(b$layout$panel_params[[1]]$x.range, b$layout$panel_params[[2]]$x.range))
  expect_false(identical(b$layout$panel_params[[1]]$y.range, b$layout$panel_params[[3]]$y.range))
  g <- ggplot2::ggplotGrob(p)
  expect_equal(sum(grepl("^strip-t", g$layout$name)), 2)
  expect_equal(sum(grepl("^strip-r", g$layout$name)), 2)
  nonzero <- !vapply(g$grobs, inherits, logical(1), "zeroGrob")
  expect_equal(sum(grepl("^axis-b", g$layout$name) & nonzero), 2)
  expect_equal(sum(grepl("^axis-l", g$layout$name) & nonzero), 2)
  for (i in seq_len(nrow(layout))) {
    subset <- d[d$session == layout$session[i] & d$duration == layout$duration[i], ]
    separate <- ggplot2::ggplot_build(rolling_facet_plot(subset))
    for (layer in 1:2) {
      cols <- intersect(c("x", "y", "ymin", "ymax", "group"), names(b$data[[layer]]))
      together <- b$data[[layer]][as.integer(b$data[[layer]]$PANEL) == i, cols]
      alone <- separate$data[[layer]][, cols]
      rownames(together) <- rownames(alone) <- NULL
      expect_equal(together, alone)
    }
  }
})

test_that("single rows, single columns and fixed-range grids remain exportable", {
  d <- rolling_facet_data()
  row <- rolling_facet_plot(d[d$session == "Early", ]) +
    ggplot2::facet_grid(cols = ggplot2::vars(duration), scales = "free_x", axes = "margins")
  column <- rolling_facet_plot(d[d$duration == "Long", ]) +
    ggplot2::facet_grid(rows = ggplot2::vars(session), scales = "free_y", axes = "margins")
  fixed <- rolling_facet_plot(d) + ggplot2::facet_grid(
    rows = ggplot2::vars(session), cols = ggplot2::vars(duration), scales = "fixed")
  panels <- ggplot2::ggplot_build(fixed)$layout$panel_params
  expect_true(all(vapply(panels, function(p) identical(p$x.range, panels[[1]]$x.range), logical(1))))
  expect_true(all(vapply(panels, function(p) identical(p$y.range, panels[[1]]$y.range), logical(1))))
  for (p in list(row, column, fixed)) {
    figure <- plot_layout(list(p), panel_width = 30, panel_height = 20,
                           legend = "shared", legend_position = "right")
    for (ext in c("png", "pdf")) {
      file <- tempfile(fileext = paste0(".", ext))
      expect_no_error(nice_save(file, figure, dpi = 72))
      expect_gt(file.info(file)$size, 0)
    }
  }
})
