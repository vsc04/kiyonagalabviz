raincloud_data <- function() {
  d <- expand.grid(subject = 1:8, condition = c("A", "B"), task = c("first", "second"))
  d$value <- with(d, sin(subject) + (condition == "B") + .4 * (task == "second"))
  d
}

test_that("raincloud layers preserve KDEs, box statistics and individual outcomes", {
  d <- raincloud_data()
  p <- plot_raincloud(d, "condition", "value", group = "task")
  b <- ggplot2::ggplot_build(p)
  expect_length(b$data, 3)
  reference <- ggplot2::ggplot(d, ggplot2::aes(condition, value, fill = task)) +
    ggplot2::geom_violin(scale = "width", quantiles = NULL)
  expected <- ggplot2::ggplot_build(reference)$data[[1]]
  expect_equal(b$data[[1]]$y, expected$y)
  expect_equal(b$data[[1]]$density, expected$density)
  expect_equal(b$data[[2]]$middle, as.numeric(tapply(d$value, interaction(d$condition, d$task, lex.order = TRUE), stats::median)))
  expect_equal(sort(b$data[[3]]$y), sort(d$value))
  for (g in unique(b$data[[1]]$group)) {
    cloud <- b$data[[1]]$colour[b$data[[1]]$group == g][1]
    expect_true(all(b$data[[3]]$colour[b$data[[3]]$group == g] == cloud))
  }
  expect_equal(p$theme$text$size, 8)
  expect_equal(p$layers[[1]]$aes_params$linewidth, .5)
  expect_equal(p$layers[[2]]$aes_params$linewidth, .5)
  expect_no_warning(ggplot2::ggplotGrob(p))
  expect_equal(p$theme$aspect.ratio, 3.10 / (1.5 * 4))
  expect_equal(count_plot_bars(p), 4)
})

test_that("rain dots stay left of boxes, are reproducible and preserve RNG", {
  d <- raincloud_data()
  p <- plot_raincloud(d, "condition", "value", group = "task")
  set.seed(123); state <- .Random.seed
  b <- ggplot2::ggplot_build(p)
  expect_identical(.Random.seed, state)
  expect_equal(b$data[[3]]$x, ggplot2::ggplot_build(p)$data[[3]]$x)
  for (g in unique(b$data[[2]]$group)) {
    centre <- b$data[[2]]$x[b$data[[2]]$group == g]
    points <- b$data[[3]]$x[b$data[[3]]$group == g]
    expect_true(all(points < centre))
    expect_true(all(points > centre - .4 * .45))
  }
  other <- ggplot2::ggplot_build(plot_raincloud(d, "condition", "value", group = "task", seed = 2))
  expect_false(identical(b$data[[3]]$x, other$data[[3]]$x))
  plain <- ggplot2::ggplot_build(plot_raincloud(d, "condition", "value", show_points = FALSE))
  expect_length(plain$data, 2)
  expect_equal(plain$plot$layers[[2]]$computed_geom_params$outlier_gp$shape, 19)
})

test_that("rainclouds support shades, sparse columns and custom dot styles", {
  d <- raincloud_data()
  p <- plot_raincloud(d, "condition", "value", group = "condition", subgroup = "task",
    palette = "blue_yellow_2", point_preset = "colour_outlined", point_style = list(size = 1.5))
  b <- ggplot2::ggplot_build(p)
  expect_equal(length(unique(b$data[[1]]$fill)), 4)
  expect_true(all(b$data[[3]]$size == 1.5))
  expect_no_warning(ggplot2::ggplotGrob(p))
  for (values in list(c(1, 2), c(1, 2, 2))) {
    sparse <- data.frame(condition = c("A", rep("B", length(values) - 1)), value = values)
    p <- plot_raincloud(sparse, "condition", "value")
    expect_no_warning(ggplot2::ggplotGrob(p))
    expect_equal(count_plot_bars(p), 2)
  }
  expect_error(plot_raincloud(d, "condition", "value", box_width = .5), "box_width")
  expect_error(plot_raincloud(d, "condition", "value", jitter_width = .8), "jitter_width")
  expect_error(plot_raincloud(d, "condition", "value", seed = NA), "seed")
})

test_that("raincloud column ratios use 1.5 times the bar width and respect overrides", {
  d <- raincloud_data()
  for (n in c(2, 4, 6)) {
    expect_equal(theme_kiyonaga(preset = "raincloud", n_bars = n)$aspect.ratio,
      theme_kiyonaga(preset = "bars", n_bars = n)$aspect.ratio / 1.5)
  }
  expect_equal(plot_raincloud(d, "condition", "value", n_bars = 6)$theme$aspect.ratio, 3.10 / (1.5 * 6))
  expect_equal(plot_raincloud(d, "condition", "value", aspect_ratio = .8)$theme$aspect.ratio, .8)
  d$condition <- factor(d$condition, levels = c("A", "B", "unused"))
  d$value[d$condition == "B" & d$task == "second"] <- NA_real_
  p <- plot_raincloud(d, "condition", "value", group = "task")
  expect_equal(p$theme$aspect.ratio, 3.10 / (1.5 * 3))
  expect_equal(count_plot_bars(p + ggplot2::facet_wrap(~task)), 2)
})

test_that("raincloud zooms preserve statistics and legends compose", {
  d <- raincloud_data()
  p <- plot_raincloud(d, "condition", "value", group = "task")
  expect_error(plot_zoom(p, c(.5, 1.5), c(-.5, 1)), "continuous")
  zoom <- p + ggplot2::coord_cartesian(ylim = c(-.5, 1))
  expect_equal(ggplot2::ggplot_build(p)$data, ggplot2::ggplot_build(zoom)$data)
  expect_s3_class(plot_legend(plot_raincloud(d, "condition", "value", group = "task", legend = "separate")), "gtable")
  layout <- plot_layout(list(p, zoom), ncol = 2, legend = "shared", legend_nrow = 2)
  expect_s3_class(plot_legend(layout), "gtable")
  for (ext in c("png", "pdf")) {
    path <- tempfile(fileext = paste0(".", ext))
    expect_no_warning(nice_save(path, p, dpi = 100))
    expect_gt(file.info(path)$size, 500)
    unlink(path)
  }
  skip_if_not_installed("svglite")
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path))
  expect_message(nice_save(path, p + ggplot2::facet_wrap(~task)), "Saving")
  lines <- readLines(path)
  rects <- lines[grep("<clipPath", lines, fixed = TRUE) + 1L]
  sizes <- regmatches(rects, regexec("width='([0-9.]+)' height='([0-9.]+)'", rects))
  ratios <- vapply(sizes, function(m) as.numeric(m[3]) / as.numeric(m[2]), numeric(1))
  expect_true(any(abs(ratios - 3.10 / (1.5 * 2)) < .01))
})
