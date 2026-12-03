density_example_data <- function() {
  d <- expand.grid(value = seq(-2, 2, length.out = 25), task = c("B", "A"),
                   panel = c("Both", "A only"))
  d$task <- factor(d$task, levels = c("B", "A"))
  d <- d[!(d$panel == "A only" & d$task == "B"), ]
  d$value <- d$value + ifelse(d$task == "A", .4, -.4)
  d$weight <- seq_len(nrow(d)) %% 5 + 1
  d
}
density_example_refs <- function() data.frame(
  xintercept = c(0, -.3, .7, .8), label = c("Zero", "Supplied", "Supplied", "Supplied"),
  group = c(NA, "B", "A", "A"), panel = c(NA, "Both", "Both", "A only"))

test_that("weights match ggplot KDE and are normalised within group and facet", {
  d <- density_example_data()
  p <- plot_density(d, "value", group = "task", weight = "weight", adjust = .8) + ggplot2::facet_wrap(~panel)
  b <- ggplot2::ggplot_build(p)$data[[1]]
  ordinary <- ggplot2::ggplot(d, ggplot2::aes(value, weight = weight, group = task)) +
    ggplot2::geom_density(adjust = .8) + ggplot2::facet_wrap(~panel)
  expected <- ggplot2::ggplot_build(ordinary)$data[[1]]
  expect_equal(b[c("x", "y", "group", "PANEL")], expected[c("x", "y", "group", "PANEL")])
  d$weight <- d$weight * ifelse(d$task == "A", 3, 7)
  rescaled <- ggplot2::ggplot_build(plot_density(d, "value", group = "task", weight = "weight", adjust = .8) + ggplot2::facet_wrap(~panel))$data[[1]]
  expect_equal(b$y, rescaled$y)
  for (bad in c(-1, NA, Inf)) {
    d$weight[1] <- bad
    expect_error(plot_density(d, "value", weight = "weight"), "finite and non-negative")
  }
  d$weight <- 0
  expect_error(ggplot2::ggplot_build(plot_density(d, "value", group = "task", weight = "weight")), "positive total weight")
})

test_that("precomputed curves retain values, missing intervals and scale", {
  d <- data.frame(x = 1:7, y = c(2, 3, NA, NA, 5, 4, 2))
  p <- plot_density(d, "x", density_y = "y", linetypes = "dotted")
  b <- ggplot2::ggplot_build(p)$data[[1]]
  expect_equal(b$x, d$x)
  expect_equal(b$y, d$y)
  expect_true(inherits(p$layers[[1]]$stat, "StatIdentity"))
  expect_no_warning(ggplot2::ggplotGrob(p))
  z <- plot_zoom(p, c(2, 5), c(0, 6))
  expect_equal(ggplot2::ggplot_build(z)$data[[1]]$y, d$y)
  expect_error(plot_density(d, "x", density_y = "y", weight = "x"), "cannot also")
  d$y[1] <- -1
  expect_error(plot_density(d, "x", density_y = "y"), "non-negative")
})

test_that("references use the curve colour mapping regardless of row order or missing groups", {
  d <- density_example_data(); refs <- density_example_refs()
  make <- function(r) plot_density(d, "value", group = "task", references = r,
    linetypes = c(A = "dashed", B = "solid"),
    reference_linetypes = c(Zero = "dashed", Supplied = "dotted")) + ggplot2::facet_wrap(~panel)
  p <- make(refs); b <- ggplot2::ggplot_build(p)
  expect_equal(nrow(b$layout$layout), 2L)
  lines <- do.call(rbind, b$data[-1])
  shared <- lines[lines$reference_at == 0, ]
  expect_equal(nrow(shared), 2L)
  expect_true(all(shared$colour == "black" & shared$linetype == "dashed"))
  scale <- b$plot$scales$get_scales("colour")
  expect_equal(lines$colour[lines$reference_at == -.3], scale$map("B"))
  expect_equal(lines$colour[lines$reference_at %in% c(.7, .8)], rep(scale$map("A"), 2))
  shuffled <- ggplot2::ggplot_build(make(refs[c(4, 2, 1, 3), ]))
  other <- do.call(rbind, shuffled$data[-1])
  expect_equal(lines$colour[order(lines$reference_at)], other$colour[order(other$reference_at)])
  expect_no_warning(ggplot2::ggplotGrob(p))
  expect_equal(b$plot$scales$get_scales("colour")$get_limits(), c("B", "A"))
  guides <- b$plot$guides$params
  expect_equal(length(guides), 2L)
  expect_equal(guides[[1]]$key$.label, c("B", "A"))
  expect_equal(guides[[2]]$key$.label, c("Zero", "Supplied"))
  expect_equal(b$data[[1]]$curve_linetype, ifelse(b$data[[1]]$colour == scale$map("B"), "solid", "dashed"))
  refs$group[2] <- "unknown"
  expect_error(make(refs), "must match")
  expect_error(plot_density(d, "value", group = "task", linetypes = c(A = "solid")), "every group")
})

test_that("reference layers and coordinate zooms never alter KDE estimation", {
  d <- density_example_data()
  p <- plot_density(d, "value", group = "task", weight = "weight", fill_alpha = 0) + ggplot2::facet_wrap(~panel)
  r <- plot_density(d, "value", group = "task", weight = "weight", fill_alpha = 0,
    references = data.frame(xintercept = 1000, label = "Outside")) + ggplot2::facet_wrap(~panel)
  b <- ggplot2::ggplot_build(p); with_refs <- ggplot2::ggplot_build(r)
  expect_equal(b$data[[1]], with_refs$data[[1]])
  expect_equal(b$layout$panel_params[[1]]$x.range, with_refs$layout$panel_params[[1]]$x.range)
  z <- plot_zoom(r, c(-1, 1), c(0, .5))
  expect_equal(ggplot2::ggplot_build(z)$data[[1]], with_refs$data[[1]])
  expect_no_warning(ggplot2::ggplotGrob(z))
})

test_that("reference routing, duplicate removal and subgroup colour mapping are explicit", {
  d <- density_example_data()
  d$shade <- factor(ifelse(seq_len(nrow(d)) %% 2, "first", "second"))
  p <- plot_density(d, "value", group = "task", subgroup = "shade", palette = "blue_yellow_2",
    references = data.frame(xintercept = c(.2, .2), label = "Position", group = "A / second"))
  b <- ggplot2::ggplot_build(p)
  expect_equal(nrow(b$data[[2]]), 1L)
  expect_equal(b$data[[2]]$colour, b$plot$scales$get_scales("colour")$map("A / second"))
  p <- plot_density(d, "value", group = "task", references = data.frame(
    xintercept = c(0, 1), label = c("Zero", "Position"), group = c(NA, "A"), linewidth = c(.4, .8), alpha = c(.5, 1)))
  b <- ggplot2::ggplot_build(p)
  lines <- do.call(rbind, b$data[-1])
  expect_equal(lines$reference_width, c(.4, .8))
  expect_equal(lines$reference_alpha, c(.5, 1))
  expect_error(plot_density(d, "value", references = data.frame(xintercept = Inf, label = "bad")), "finite")
  expect_error(plot_density(d, "value", references = list()), "data frame")
})

test_that("independent and shared multirow legends export with density panels and zooms", {
  d <- density_example_data(); refs <- density_example_refs()
  make <- function(...) plot_density(d, "value", group = "task", references = refs,
    group_legend_nrow = 2, reference_legend_nrow = 2, ...) + ggplot2::facet_wrap(~panel)
  p <- make()
  expect_equal(length(ggplot2::ggplot_build(p)$plot$guides$params), 2L)
  expect_equal(length(ggplot2::ggplot_build(make(group_legend = FALSE))$plot$guides$params), 1L)
  expect_equal(length(ggplot2::ggplot_build(make(reference_legend = FALSE))$plot$guides$params), 1L)
  expect_error(plot_legend(make(group_legend = FALSE, reference_legend = FALSE)), "no legend")
  expect_s3_class(plot_legend(make(legend = "separate")), "gtable")
  layout <- plot_layout(list(p, plot_zoom(p, c(-1, 1), c(0, .5))), nrow = 2,
    panel_width = 35, panel_height = 25, legend = "shared", legend_position = "bottom", legend_nrow = 2)
  expect_s3_class(plot_legend(layout), "gtable")
  for (ext in c("png", "pdf")) {
    path <- tempfile(fileext = paste0(".", ext))
    expect_no_warning(nice_save(path, layout, dpi = 100))
    expect_gt(file.info(path)$size, 1000)
    unlink(path)
    path <- tempfile(fileext = paste0(".", ext))
    expect_no_warning(nice_save(path, plot_legend(layout), dpi = 100))
    expect_gt(file.info(path)$size, 100)
    unlink(path)
  }
})
