connected_means_data <- function() {
  d <- expand.grid(x = c(10, 1, 2), subject = 1:4,
                   task = factor(c("B", "A"), levels = c("B", "A")),
                   session = factor(c("late", "early"), levels = c("late", "early")))
  d$y <- with(d, x * 3 + subject + as.integer(task) * 4 + as.integer(session) * 2)
  d
}

test_that("numeric x values are equally spaced in increasing order", {
  d <- connected_means_data()
  p <- plot_connected_means(d, "x", "y", error = "none")
  built <- ggplot2::ggplot_build(p)
  expect_identical(built$layout$panel_params[[1]]$x$get_labels(), c("1", "2", "10"))
  expect_equal(as.numeric(built$data[[1]]$x), 1:3)
  expect_equal(built$data[[1]]$y, vapply(c(1, 2, 10), function(x) mean(d$y[d$x == x]), numeric(1)))
  expect_length(unique(built$data[[1]]$group), 1)
  expect_identical(built$data[[1]]$colour, rep(kiyonaga_colors$GREY_DARK, 3))
  expect_s3_class(p$layers[[1]]$geom, "GeomLine")
  expect_no_warning(ggplot2::ggplotGrob(p))
})

test_that("factor order and missing x combinations determine connections", {
  d <- connected_means_data()
  d$x <- factor(d$x, levels = c(10, 2, 1))
  d <- d[!(d$task == "A" & d$x == 2), ]
  p <- plot_connected_means(d, "x", "y", group = "task", error = "none")
  built <- ggplot2::ggplot_build(p)
  expect_identical(built$layout$panel_params[[1]]$x$get_labels(), c("10", "2", "1"))
  expect_equal(sort(as.integer(table(built$data[[1]]$group))), c(2L, 3L))
  lines <- built$data[[1]]
  points <- built$data[[2]]
  columns <- c("x", "y", "colour", "group")
  expect_equal(lines[order(lines$group, lines$x), columns],
               points[order(points$group, points$x), columns], ignore_attr = TRUE)
  expect_no_warning(ggplot2::ggplotGrob(p))
})

test_that("each group and subgroup has its own line through the mean points", {
  d <- connected_means_data()
  p <- plot_connected_means(d, "x", "y", group = "task", subgroup = "session",
                       palette = "blue_yellow_2", error = "sd")
  built <- ggplot2::ggplot_build(p)
  line <- built$data[[1]]
  interval <- built$data[[2]]
  point <- built$data[[3]]
  expect_equal(length(unique(line$group)), 4)
  expect_true(all(table(line$group) == 3))
  expect_setequal(line$colour, make_kiyonaga_palette("blue_yellow_2", condition_groups = 2)(4))
  expected <- stats::aggregate(y ~ x + task + session, d, mean)
  expect_equal(sort(line$y), sort(expected$y))
  columns <- c("x", "y", "colour", "group", "PANEL")
  expect_equal(line[order(line$group, line$x), columns],
               point[order(point$group, point$x), columns], ignore_attr = TRUE)
  expect_equal(interval$ymax - interval$ymin, rep(2 * stats::sd(1:4), 12))
  expect_equal(line$linewidth, rep(.5, 12))
  expect_equal(point$size, rep(1.5, 12))
  expect_no_warning(ggplot2::ggplotGrob(p))
})

test_that("uncertainty and individual-dot controls match mean plots", {
  d <- data.frame(x = rep(c(1, 2), each = 4), y = 1:8)
  for (error in c("se", "sd", "ci")) {
    p <- plot_connected_means(d, "x", "y", error = error)
    interval <- ggplot2::layer_data(p, 2)
    half_width <- switch(error, se = stats::sd(1:4) / 2, sd = stats::sd(1:4),
                         ci = stats::qt(.975, 3) * stats::sd(1:4) / 2)
    expect_equal(interval$ymax - interval$y, rep(half_width, 2))
  }
  p <- plot_connected_means(d, "x", "y", error = "none", show_points = TRUE,
                       point_style = list(size = 2, alpha = .3))
  expect_length(p$layers, 3)
  dots <- ggplot2::layer_data(p, 2)
  expect_equal(nrow(dots), nrow(d))
  expect_equal(dots$size, rep(2, nrow(d)))
  expect_equal(dots$alpha, rep(.3, nrow(d)))
})

test_that("facets summarize independently and retain matching line endpoints", {
  d <- connected_means_data()
  p <- plot_connected_means(d, "x", "y", group = "task") + ggplot2::facet_wrap(~session)
  built <- ggplot2::ggplot_build(p)
  line <- built$data[[1]]
  point <- built$data[[3]]
  expect_equal(length(unique(line$PANEL)), 2)
  expect_equal(line$y[line$PANEL == 2] - line$y[line$PANEL == 1], rep(2, 6))
  columns <- c("x", "y", "group", "PANEL")
  expect_equal(line[order(line$PANEL, line$group, line$x), columns],
               point[order(point$PANEL, point$group, point$x), columns], ignore_attr = TRUE)
  expect_no_warning(ggplot2::ggplotGrob(p))
})
