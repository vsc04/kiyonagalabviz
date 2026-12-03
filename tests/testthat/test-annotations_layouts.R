annotation_data <- function() {
  d <- expand.grid(subject = 1:6, condition = c("A", "B", "C"),
                   task = c("low", "high"), facet = c("first", "second"))
  d$value <- with(d, as.integer(factor(condition)) * 2 + subject / 4 +
                   as.integer(factor(task)) + as.integer(factor(facet)))
  d
}

test_that("brackets use supplied labels and stack without training position scales", {
  d <- annotation_data()
  p <- plot_means(d, "condition", "value")
  original <- ggplot2::ggplot_build(p)
  a <- add_significance(p, data.frame(xmin = c("A", "A", "B"),
    xmax = c("B", "C", "C"), p = c(.04, .001, .2), label = c(NA, NA, "custom")))
  built <- ggplot2::ggplot_build(a)
  expect_equal(built$layout$panel_params[[1]]$y.range, original$layout$panel_params[[1]]$y.range)
  expect_equal(built$layout$panel_params[[1]]$x.range, original$layout$panel_params[[1]]$x.range)
  expect_equal(built$data[seq_along(original$data)], original$data)
  marks <- built$data[[length(built$data)]]
  expect_equal(marks$label, c("*", "***", "custom"))
  expect_equal(marks$height_mm, c(3, 8, 13))
  expect_identical(a$coordinates$clip, "off")
  expect_identical(p$coordinates$clip, "on")
  expect_gt(attr(a, "kiyonaga_annotation_mm"), max(marks$label_mm))
  expect_no_warning(ggplot2::ggplotGrob(a))
  expect_equal(tail(a$layers, 1)[[1]]$geom_params$tip_length, 0)
  tipped <- add_significance(p, data.frame(xmin = "A", xmax = "B", label = "*"), tip_length = 1)
  expect_equal(tail(tipped$layers, 1)[[1]]$geom_params$tip_length, 1)
  expect_no_warning(ggplot2::ggplotGrob(tipped))
  expect_error(add_significance(p, data.frame(xmin = "A", xmax = "B", label = "*"), tip_length = -1), "non-negative")
  exact <- add_significance(p, data.frame(xmin = 1, xmax = 2, p = .01234,
    height = 7, label_height = 10, label_x = 1.3), label_format = "p")
  mark <- tail(ggplot2::ggplot_build(exact)$data, 1)[[1]]
  expect_identical(mark$label, "p = 0.0123")
  expect_equal(mark$height_mm, 7)
  expect_equal(mark$label_at, 1.3)
})

test_that("discrete dodged groups resolve to actual bar, box and summary centres", {
  d <- annotation_data()
  comparisons <- data.frame(xmin = "A", xmax = "A", group1 = "high", group2 = "low", p = .03)
  plots <- list(
    plot_bars(d, "condition", "value", group = "task", palette = "accent", show_points = FALSE),
    plot_boxplots(d, "condition", "value", group = "task", show_points = FALSE),
    plot_means(d, "condition", "value", group = "task", show_points = TRUE))
  expect_equal(nrow(ggplot2::layer_data(plots[[2]], 1)), 6L)
  for (p in plots) {
    a <- add_significance(p, comparisons)
    built <- ggplot2::ggplot_build(a)
    marks <- tail(built$data, 1)[[1]]
    expect_gt(marks$endpoint1, marks$endpoint2)
    expect_true(all(c(marks$endpoint1, marks$endpoint2) > .5))
    expect_true(all(c(marks$endpoint1, marks$endpoint2) < 1.5))
    expect_no_warning(ggplot2::ggplotGrob(a))
  }
  p <- plot_means(d, "condition", "value", group = "task", subgroup = "facet", palette = "blue_yellow_2")
  a <- add_significance(p, data.frame(xmin = "B", xmax = "B",
    group1 = "high / first", group2 = "high / second", label = "paired"))
  mark <- tail(ggplot2::ggplot_build(a)$data, 1)[[1]]
  expect_lt(mark$endpoint1, mark$endpoint2)
  expect_error(add_significance(p, data.frame(xmin = "B", xmax = "B",
    group1 = "missing", label = "x")), "Cannot uniquely")
})

test_that("facet selectors and panel IDs route outside annotations correctly", {
  d <- annotation_data()
  p <- plot_boxplots(d, "condition", "value", show_points = FALSE) +
    ggplot2::facet_wrap(~facet, scales = "free_y", ncol = 1)
  a <- add_significance(p, data.frame(xmin = "A", xmax = "C", label = "first only", facet = "first"))
  b <- ggplot2::ggplot_build(a)
  expect_equal(as.integer(tail(b$data, 1)[[1]]$PANEL), 1L)
  a <- add_significance(a, data.frame(xmin = "A", xmax = "B", label = "second only", panel = 2))
  b <- ggplot2::ggplot_build(a)
  expect_equal(as.integer(tail(b$data, 1)[[1]]$PANEL), 2L)
  expect_no_warning(ggplot2::ggplotGrob(a))
  repeated <- add_significance(p, data.frame(xmin = 1, xmax = 2, label = "both"))
  expect_equal(nrow(tail(ggplot2::ggplot_build(repeated)$data, 1)[[1]]), 2L)
  expect_error(add_significance(p, data.frame(xmin = "A", xmax = "B", label = "bad", facet = "unknown")), "no facet")
})

test_that("annotations reserve space below titles and preserve ordinary plot margins", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) +
    ggplot2::geom_boxplot() + ggplot2::labs(title = "Title stays above brackets")
  a <- add_significance(p, data.frame(xmin = "4", xmax = "8", label = "two\nlines"))
  expect_identical(ggplot2::get_labs(a)$subtitle, "")
  expect_null(a$theme$plot.margin)
  margin <- ggplot2::calc_element("plot.subtitle", ggplot2::theme_get() + a$theme)$margin
  expect_gte(grid::convertHeight(margin[3], "mm", valueOnly = TRUE), attr(a, "kiyonaga_annotation_mm"))
  expect_no_warning(ggplot2::ggplotGrob(a + ggplot2::labs(subtitle = "A later subtitle")))
  log_plot <- ggplot2::ggplot(data.frame(x = c(1, 10, 100), y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_point() + ggplot2::scale_x_log10()
  marked <- add_significance(log_plot, data.frame(xmin = 10, xmax = 100, label = "*"))
  expect_equal(tail(ggplot2::ggplot_build(marked)$data, 1)[[1]]$endpoint1, 1)
  expect_no_warning(ggplot2::ggplotGrob(marked))
})

test_that("coordinate zoom preserves full-data rolling summaries, fits and densities", {
  d <- expand.grid(subject = 1:4, time = 0:20)
  d$value <- with(d, sin(time / 3) + subject / 2)
  plots <- list(
    plot_lines(d, "time", "value", subject = "subject", rolling_window = 4),
    plot_scatter(d, "time", "value", fit = TRUE),
    plot_density(d, "value"))
  for (p in plots) {
    original <- ggplot2::ggplot_build(p)
    z <- plot_zoom(p, c(1, 3), c(0, 1))
    built <- ggplot2::ggplot_build(z)
    expect_equal(built$data[seq_along(original$data)], original$data)
    expect_equal(built$layout$panel_params[[1]]$x.range, c(1, 3))
    expect_equal(built$layout$panel_params[[1]]$y.range, c(0, 1))
    expect_null(p$coordinates$limits$x)
    box <- ggplot2::ggplot_build(add_zoom_box(p, c(1, 3), c(0, 1), xintercept = 100))
    expect_equal(box$layout$panel_params[[1]]$x.range, original$layout$panel_params[[1]]$x.range)
    expect_equal(box$layout$panel_params[[1]]$y.range, original$layout$panel_params[[1]]$y.range)
    expect_no_warning(ggplot2::ggplotGrob(z))
  }
})

test_that("precomputed segmented curves and ribbons retain gaps in zooms and insets", {
  d <- data.frame(x = c(1:3, 7:9), mean = c(1:3, 3:1), segment = rep(1:2, each = 3))
  d$lower <- d$mean - .3
  d$upper <- d$mean + .3
  p <- ggplot2::ggplot(d, ggplot2::aes(x, mean, group = segment)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), alpha = .2) +
    ggplot2::geom_line() + theme_kiyonaga()
  z <- plot_zoom(p, c(2, 8), c(1, 3), xintercept = 2, yintercept = 1)
  original <- ggplot2::ggplot_build(p)$data
  expect_equal(ggplot2::ggplot_build(z)$data[1:2], original)
  expect_equal(length(unique(ggplot2::layer_data(z, 2)$group)), 2)
  expect_no_warning(ggplot2::ggplotGrob(plot_zoom(p, c(2, 8), c(1, 3), inset = c(.6, .55, .98, .98))))
  inset <- plot_zoom(p, c(2, 8), c(1, 3), inset = c(.6, .55, .98, .98))
  inset_grob <- tail(inset$layers, 1)[[1]]$geom_params$grob
  expect_s3_class(inset_grob$grobs[[which(inset_grob$layout$name == "xlab-b")]], "zeroGrob")
  matched <- plot_zoom(p, c(2, 8), c(1, 3), inset = c(.75, .6, 1, 1), inset_aspect_ratio = 35 / 28)
  matched_grob <- tail(matched$layers, 1)[[1]]$geom_params$grob
  panel <- matched_grob$layout[matched_grob$layout$name == "panel", ]
  expect_equal(as.numeric(matched_grob$heights[panel$t]) /
                 as.numeric(matched_grob$widths[panel$l]), 35 / 28)
  expect_equal(ggplot2::ggplot_build(matched)$data[1:2], original)
  expect_error(plot_zoom(p, c(2, 8), c(1, 3), inset_aspect_ratio = 0), "positive")
  expect_error(plot_zoom(p + ggplot2::coord_fixed(), c(2, 8), c(1, 3),
                          inset = c(.75, .6, 1, 1), inset_aspect_ratio = 1.25), "fixed coordinate")
  facets <- p + ggplot2::facet_wrap(~segment)
  expect_no_warning(ggplot2::ggplotGrob(plot_zoom(facets, c(2, 8), c(1, 3))))
  expect_error(plot_zoom(facets, c(2, 8), c(1, 3), inset = c(.5, .5, .9, .9)), "single main panel")
})

test_that("layouts fix unequal inner dimensions and align long labels", {
  d <- annotation_data()
  p <- plot_means(d, "condition", "value")
  q <- plot_boxplots(d, "condition", "value", show_points = FALSE) +
    ggplot2::labs(y = "A long multiline\naxis title")
  design <- matrix(c(1, 2, 3, 4), 2, byrow = TRUE)
  figure <- plot_layout(list(p, p, q, p), design = design,
    panel_width = c(25, 45), panel_height = c(20, 35), labels = LETTERS[1:4])
  cells <- figure$grobs
  for (i in 1:4) {
    g <- cells[[i]]
    expect_equal(grid::convertWidth(g$widths[attr(g, "panel_cols")], "mm", valueOnly = TRUE),
                 c(25, 45)[if (i %% 2) 1 else 2])
    expect_equal(grid::convertHeight(g$heights[attr(g, "panel_rows")], "mm", valueOnly = TRUE),
                 if (i <= 2) 20 else 35)
  }
  left <- function(g) grid::convertWidth(sum(g$widths[seq_len(attr(g, "panel_cols")[1] - 1L)]), "mm", valueOnly = TRUE)
  expect_equal(left(cells[[1]]), left(cells[[3]]))
  expect_equal(left(cells[[2]]), left(cells[[4]]))
  expect_s3_class(figure, "gtable")
  expect_null(p$labels$tag)
  titled <- p + ggplot2::labs(title = "Aligned title")
  marked <- add_significance(titled, data.frame(xmin = "A", xmax = "C", label = "*"))
  pair <- plot_layout(list(marked, titled), ncol = 2)
  expect_equal(pair$grobs[[1]]$heights, pair$grobs[[2]]$heights)
})

test_that("shared axes use coordinate ranges and reject incompatible definitions", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_smooth(method = "lm", formula = y ~ x)
  q <- p + ggplot2::coord_cartesian(xlim = c(2, 4))
  figure <- plot_layout(list(p, q), share_x = TRUE, share_y = TRUE, axes = "collect")
  prepared <- attr(figure, "kiyonaga_plots")
  expect_equal(prepared[[1]]$coordinates$limits, prepared[[2]]$coordinates$limits)
  expect_equal(ggplot2::layer_data(prepared[[1]]), ggplot2::layer_data(p))
  expect_null(p$coordinates$limits$x)
  expect_error(plot_layout(list(p, p + ggplot2::scale_y_log10()), share_y = TRUE), "Incompatible y")
  expect_error(plot_layout(list(p, p + ggplot2::labs(y = "Different outcome")), share_y = TRUE), "Incompatible y")
  expect_error(plot_layout(list(p), axes = "collect"), "explicitly sharing")
  expect_error(plot_layout(list(p), panel_width = 0), "positive sizes")
  expect_error(plot_layout(list(p), design = matrix(c(1, 1), 1)), "each plot index once")
  discrete <- plot_means(mtcars, "cyl", "mpg")
  expect_error(plot_layout(list(p, discrete), share_x = TRUE), "Incompatible x")
  reversed <- discrete
  reversed$data$cyl <- factor(reversed$data$cyl, levels = c("8", "6", "4"))
  expect_error(plot_layout(list(discrete, reversed), share_x = TRUE), "Incompatible x")
  independent <- plot_layout(list(p, p + ggplot2::labs(y = "Other outcome")))
  expect_null(attr(independent, "kiyonaga_plots")[[1]]$coordinates$limits$y)
  g <- plot_layout(list(discrete, discrete), share_y = TRUE, axes = "collect")
  # Interior axis titles, text, ticks and lines are suppressed together.
  expect_s3_class(g$grobs[[2]]$grobs[[which(g$grobs[[2]]$layout$name == "ylab-l")]], "zeroGrob")
})

test_that("shared legends support multiple rows, missing guides and separate export", {
  d <- annotation_data()
  p <- plot_means(d, "condition", "value", group = "condition")
  q <- plot_bars(d, "condition", "value", group = "condition", palette = "accent", show_points = FALSE)
  no_key <- plot_means(d, "condition", "value")
  one_row <- plot_layout(list(p, q, no_key), legend = "shared", legend_nrow = 1)
  two_rows <- plot_layout(list(p, q, no_key), legend = "shared", legend_nrow = 2)
  expect_s3_class(plot_legend(two_rows), "gtable")
  expect_gt(grob_mm(plot_legend(two_rows))[2], grob_mm(plot_legend(one_row))[2])
  expect_error(plot_layout(list(p, q + ggplot2::scale_fill_manual(values = c("red", "blue", "green"))), legend = "shared"), "Incompatible shared legends")
  separate <- plot_layout(list(p, no_key), legend = "separate")
  expect_s3_class(plot_legend(separate), "gtable")
  expect_error(plot_legend(plot_layout(list(no_key), legend = "shared")), "no collected legend")
  for (position in c("top", "bottom", "left", "right")) {
    expect_s3_class(plot_layout(list(p), legend = "shared", legend_position = position), "gtable")
  }
  # Distinct guides remain distinct; collecting one must not drop another.
  other <- p + ggplot2::labs(colour = "Other condition", fill = "Other condition")
  combined <- plot_layout(list(p, other), legend = "shared")
  expect_equal(length(plot_legend(combined)$grobs), 2)
  heat <- expand.grid(x = 1:3, y = 1:3)
  heat$value <- seq_len(nrow(heat))
  h <- plot_heatmap(heat, "x", "y", "value")
  expect_s3_class(plot_layout(list(h, h), legend = "shared"), "gtable")
  expect_error(plot_layout(list(h, plot_heatmap(heat, "x", "y", "value", palette = "blue_red_continuous")),
                           legend = "shared"), "Incompatible shared legends")
})

test_that("invalid annotation and zoom inputs fail clearly", {
  p <- plot_means(mtcars, "cyl", "mpg")
  expect_error(add_significance(p, data.frame(xmin = "missing", xmax = "4", label = "*")), "Unknown x category")
  expect_error(add_significance(p, data.frame(xmin = 1, xmax = 2, p = 2)), "between 0 and 1")
  expect_error(add_significance(p, data.frame(xmin = 1, xmax = 2)), "Supply")
  expect_error(plot_zoom(p, c(1, 2), c(1, 2)), "continuous")
  expect_error(add_zoom_box(p, c(2, 1), c(1, 2)), "increasing")
  expect_error(add_significance(p + ggplot2::coord_flip(), data.frame(xmin = 1, xmax = 2, label = "*")), "unflipped")
})

test_that("facet panels and coordinate aspect constraints have explicit sizing rules", {
  d <- annotation_data()
  p <- plot_means(d, "condition", "value") + ggplot2::facet_wrap(~facet, nrow = 1)
  figure <- plot_layout(list(p, p), ncol = 1, panel_width = 22, panel_height = 25)
  expect_equal(length(attr(figure$grobs[[1]], "panel_cols")), 2)
  expect_error(plot_layout(list(p, plot_means(d, "condition", "value")), ncol = 1), "Facet panel counts")
  fixed <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_point() + ggplot2::coord_fixed()
  expect_s3_class(plot_layout(list(fixed), panel_width = 25, panel_height = 25), "gtable")
  expect_error(plot_layout(list(fixed), panel_width = 25, panel_height = 30), "fixed coordinate aspect")
})

test_that("outside annotations, zoom panels, layouts and legends export as PNG and PDF", {
  p <- plot_means(mtcars, "cyl", "mpg", group = "cyl")
  a <- add_significance(p, data.frame(xmin = c("4", "4"), xmax = c("6", "8"), label = c("*", "**")))
  g <- plot_layout(list(a, p), ncol = 2, panel_width = c(25, 40), panel_height = 30,
                    legend = "shared", legend_nrow = 2, labels = c("A", "B"))
  for (ext in c("png", "pdf")) {
    curve <- plot_lines(data.frame(x = 1:20, y = sin(1:20)), "x", "y")
    inset <- plot_zoom(curve, c(4, 10), c(-1, .5), inset = c(.5, .5, .98, .98))
    for (object in list(a, g, plot_legend(g), inset)) {
      file <- tempfile(fileext = paste0(".", ext))
      expect_no_error(nice_save(file, object, dpi = 72, bg = "white"))
      expect_gt(file.info(file)$size, 0)
    }
  }
  expect_error(nice_save(tempfile(fileext = ".png"), g, custom = c(.1, .1)), "cannot shrink")
})
