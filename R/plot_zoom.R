#' Mark a zoom region without changing data scales
#'
#' Adds a rectangle in data coordinates. The rectangle and optional reference
#' lines do not train the scales or change any statistics. Existing layers and
#' supported-segment grouping are retained unchanged.
#'
#' @param plot A ggplot with unflipped Cartesian coordinates and continuous axes.
#' @param xlim,ylim Explicit finite increasing bounds in original data units.
#' @param colour Outline colour.
#' @param fill Selection fill; `NA` leaves the region transparent.
#' @param alpha Fill transparency, from 0 to 1. The outline remains opaque.
#' @param linewidth Outline width in mm.
#' @param linetype Outline line type.
#' @param xintercept,yintercept Optional numeric reference-line positions, in
#'   original data units. These lines also leave the data scales unchanged.
#' @param reference_colour,reference_linetype Reference-line appearance.
#' @return A composable ggplot.
#' @export
#' @examples
#' p <- plot_lines(data.frame(time = 1:20, value = sin(1:20)), "time", "value")
#' add_zoom_box(p, c(5, 10), c(-1, 0.5))
add_zoom_box <- function(plot, xlim, ylim, colour = "grey35", fill = NA,
                         alpha = .15, linewidth = .3, linetype = "solid",
                         xintercept = NULL, yintercept = NULL,
                         reference_colour = "grey50", reference_linetype = "dashed") {
  check_zoom(plot, xlim, ylim)
  check_opacity(alpha, "alpha")
  check_positive(linewidth, "linewidth")
  for (name in c("xintercept", "yintercept")) {
    values <- get(name)
    if (!is.null(values) && (!is.numeric(values) || any(!is.finite(values)))) {
      stop("Reference positions must be finite numbers.", call. = FALSE)
    }
  }
  plot + zoom_layer(xlim = xlim, ylim = ylim, colour = colour, fill = fill,
                     alpha = alpha, linewidth = linewidth, linetype = linetype,
                     xintercept = xintercept, yintercept = yintercept,
                     reference_colour = reference_colour, reference_linetype = reference_linetype)
}

#' Create a coordinate-only zoom panel or inset
#'
#' Copies the plot and changes only its coordinate view. Statistics still use
#' all data available to the source plot; existing scale limits and any earlier
#' filtering cannot be undone. Curves, ribbons and supported-segment grouping
#' are not reconstructed or reweighted.
#'
#' @inheritParams add_zoom_box
#' @param border Draw a matching border around the zoom panel (and selection box
#'   when creating an inset)?
#' @param inset `NULL` returns a separate, composable zoom ggplot. Supply
#'   `c(left, bottom, right, top)` in panel fractions between 0 and 1 to return
#'   the main plot with a zoom inset and selection box. Insets require a single
#'   main panel; separate zooms support facets.
#' @param inset_axes Include axis text/titles in an inset? By default these and
#'   the inset legend are hidden. Separate zoom panels preserve their axes.
#' @param inset_aspect_ratio Optional height / width ratio for the inset's inner
#'   plotting region. `NULL` preserves the source theme's ratio. Use this to
#'   match a separate zoom panel with explicitly chosen physical dimensions;
#'   choose `inset` bounds that leave enough room for the same ratio.
#' @return A composable ggplot, either the zoom view or the main plot with inset.
#' @export
#' @examples
#' p <- plot_lines(data.frame(time = 1:20, value = sin(1:20)), "time", "value")
#' plot_zoom(p, c(5, 10), c(-1, 0.5))
#' plot_zoom(p, c(5, 10), c(-1, 0.5), inset = c(.55, .55, .95, .95))
plot_zoom <- function(plot, xlim, ylim, border = TRUE, colour = "grey35",
                      linewidth = .3, linetype = "solid", xintercept = NULL,
                      yintercept = NULL, reference_colour = "grey50",
                      reference_linetype = "dashed", inset = NULL, inset_axes = FALSE,
                      inset_aspect_ratio = NULL) {
  check_zoom(plot, xlim, ylim)
  if (!is.logical(border) || length(border) != 1L || is.na(border)) stop("`border` must be TRUE or FALSE.", call. = FALSE)
  if (!is.logical(inset_axes) || length(inset_axes) != 1L || is.na(inset_axes)) stop("`inset_axes` must be TRUE or FALSE.", call. = FALSE)
  if (!is.null(inset_aspect_ratio)) check_positive(inset_aspect_ratio, "inset_aspect_ratio")
  zoom <- copy_coord(plot, xlim = xlim, ylim = ylim, expand = FALSE)
  if (border) {
    zoom <- zoom + ggplot2::theme(panel.border = ggplot2::element_rect(
      colour = colour, fill = NA, linewidth = linewidth, linetype = linetype))
  }
  # Reference lines share the no-scale-training rectangle geom, with no box.
  zoom <- add_zoom_box(zoom, xlim, ylim, colour = NA, fill = NA, linewidth = linewidth,
                        xintercept = xintercept, yintercept = yintercept,
                        reference_colour = reference_colour, reference_linetype = reference_linetype)
  if (is.null(inset)) return(zoom)
  if (!is.numeric(inset) || length(inset) != 4L || any(!is.finite(inset)) ||
      any(inset < 0 | inset > 1) || inset[1] >= inset[3] || inset[2] >= inset[4]) {
    stop("`inset` must be c(left, bottom, right, top) within [0, 1].", call. = FALSE)
  }
  if (nrow(ggplot2::ggplot_build(plot)$layout$layout) != 1L) {
    stop("Insets require a single main panel; use separate faceted zoom panels.", call. = FALSE)
  }
  zoom <- zoom + ggplot2::theme(legend.position = "none",
    plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  if (!is.null(inset_aspect_ratio)) {
    param <- ggplot2::ggplot_build(zoom)$layout$panel_params[[1]]
    fixed <- zoom$coordinates$aspect(param)
    if (!is.null(fixed) && !isTRUE(all.equal(fixed, inset_aspect_ratio, tolerance = 1e-6))) {
      stop("`inset_aspect_ratio` conflicts with the fixed coordinate aspect ratio.", call. = FALSE)
    }
    zoom <- zoom + ggplot2::theme(aspect.ratio = inset_aspect_ratio)
  }
  if (!inset_axes) {
    settings <- list(plot.title = ggplot2::element_blank(), plot.subtitle = ggplot2::element_blank(),
                     plot.caption = ggplot2::element_blank(), plot.margin = ggplot2::margin(1, 1, 1, 1, "mm"))
    for (axis in c("x", "y")) for (element in c("text", "ticks", "title", "line")) {
      for (suffix in c("", if (axis == "x") c(".bottom", ".top") else c(".left", ".right"))) {
        settings[[paste0("axis.", element, ".", axis, suffix)]] <- ggplot2::element_blank()
      }
    }
    zoom <- zoom + do.call(ggplot2::theme, settings)
  }
  main <- if (border) add_zoom_box(plot, xlim, ylim, colour = colour,
                                   linewidth = linewidth, linetype = linetype) else plot
  main + ggplot2::layer(geom = GeomKiyonagaInset, stat = "identity", position = "identity",
    data = data.frame(.inset = 1), mapping = NULL, inherit.aes = FALSE, show.legend = FALSE,
    params = list(grob = ggplot2::ggplotGrob(zoom), bounds = inset))
}

check_zoom <- function(plot, xlim, ylim) {
  check_cartesian(plot)
  check_bounds(xlim, "xlim")
  check_bounds(ylim, "ylim")
  built <- ggplot2::ggplot_build(plot)
  for (axis in c("x", "y")) {
    scales <- built$layout[[paste0("panel_scales_", axis)]]
    if (any(vapply(scales, function(s) s$is_discrete(), logical(1)))) {
      stop("Zoom helpers require continuous x and y axes.", call. = FALSE)
    }
    bounds <- if (axis == "x") xlim else ylim
    if (any(vapply(scales, function(s) any(!is.finite(s$transform(bounds))), logical(1)))) {
      stop("Zoom bounds are outside the scale transformation domain.", call. = FALSE)
    }
  }
}

zoom_layer <- function(...) {
  ggplot2::layer(geom = GeomKiyonagaZoom, stat = "identity", position = "identity",
    data = data.frame(.zoom = 1), mapping = NULL, inherit.aes = FALSE,
    show.legend = FALSE, params = list(...))
}

GeomKiyonagaZoom <- ggplot2::ggproto("GeomKiyonagaZoom", ggplot2::Geom,
  draw_key = ggplot2::draw_key_blank,
  draw_panel = function(data, panel_params, coord, xlim, ylim, colour = "grey35",
                         fill = NA, alpha = .15, linewidth = .3, linetype = "solid",
                         xintercept = NULL, yintercept = NULL,
                         reference_colour = "grey50", reference_linetype = "dashed") {
    transform <- function(x, y) coord$transform(data.frame(
      x = panel_params$x$scale$transform(x), y = panel_params$y$scale$transform(y)), panel_params)
    bounds <- transform(xlim, ylim)
    gp <- grid::gpar(col = colour, fill = grDevices::adjustcolor(fill, alpha.f = alpha),
                     lwd = linewidth * 72.27 / 25.4, lty = linetype)
    box <- grid::rectGrob(x = mean(bounds$x), y = mean(bounds$y),
                          width = abs(diff(bounds$x)), height = abs(diff(bounds$y)), gp = gp)
    ref_gp <- grid::gpar(col = reference_colour, lty = reference_linetype,
                         lwd = linewidth * 72.27 / 25.4)
    refs <- list(box)
    if (length(xintercept)) {
      x <- transform(xintercept, rep(ylim[1], length(xintercept)))$x
      refs[[length(refs) + 1L]] <- grid::segmentsGrob(x0 = x, x1 = x, y0 = 0, y1 = 1, gp = ref_gp)
    }
    if (length(yintercept)) {
      y <- transform(rep(xlim[1], length(yintercept)), yintercept)$y
      refs[[length(refs) + 1L]] <- grid::segmentsGrob(x0 = 0, x1 = 1, y0 = y, y1 = y, gp = ref_gp)
    }
    do.call(grid::grobTree, refs)
  }
)

GeomKiyonagaInset <- ggplot2::ggproto("GeomKiyonagaInset", ggplot2::Geom,
  draw_key = ggplot2::draw_key_blank,
  draw_panel = function(data, panel_params, coord, grob, bounds) {
    grid::grobTree(grob, vp = grid::viewport(x = bounds[1], y = bounds[2],
      width = bounds[3] - bounds[1], height = bounds[4] - bounds[2],
      just = c("left", "bottom"), clip = "on"))
  }
)
