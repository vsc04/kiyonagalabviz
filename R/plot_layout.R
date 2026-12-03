#' Assemble plots with fixed physical inner-panel sizes
#'
#' Aligns the plotting regions, including when labels, legends and annotation
#' margins differ. Sizes refer to each inner facet panel, not the whole plot.
#' Returns a fixed-size gtable for [nice_save()] or [grid::grid.draw()].
#'
#' @param plots Non-empty list of ggplots. Package helpers and ordinary ggplots
#'   can be mixed. Inputs are copied, not modified.
#' @param nrow,ncol Grid dimensions. If omitted, use a roughly square grid.
#' @param design Optional matrix of plot indices, with `NA` for empty cells.
#'   Each plot must occupy exactly one cell; spanning cells are not supported.
#' @param panel_width,panel_height Positive physical sizes, one value or one per
#'   layout column/row. Every inner facet panel receives that size. Plots in a
#'   column must have the same number of facet columns; plots in a row must have
#'   the same number of facet rows, so plotting regions can align.
#' @param units Physical size units: `"mm"`, `"cm"` or `"in"`.
#' @param spacing Gap between complete plot cells, in mm.
#' @param share_x,share_y Explicitly share the corresponding view range? Defaults
#'   to `FALSE`. Sharing requires unflipped Cartesian coordinates, identical
#'   scale classes, transformations, axis titles, and discrete category order.
#'   Ranges are combined using coordinate limits; statistics and scale limits
#'   are left unchanged. Different outcomes should retain independent y ranges.
#' @param axes `"keep"` retains axes; `"collect"` suppresses redundant interior
#'   axes only for dimensions explicitly shared with `share_x` / `share_y`.
#' @param legend `"inside"` retains individual legends; `"shared"` collects
#'   compatible guides; `"separate"` collects them for [plot_legend()] without
#'   drawing them in the layout; `"none"` hides all guides.
#' @param legend_position Shared legend position: `"top"`, `"bottom"`, `"left"`
#'   or `"right"`.
#' @param legend_nrow Optional row count for discrete legend entries. Colour bars
#'   are preserved. Distinct legend titles remain separate guides. Guides with
#'   the same title must have identical types, labels, values and visual mappings;
#'   otherwise collection errors rather than silently discarding a guide.
#'   Compatible guides use the key glyphs from their first source plot.
#' @param labels Optional character vector of panel labels, one per plot.
#'   Labels are plain text in the plot's top-left margin, without boxes.
#' @param label_size Panel-label font size in points.
#' @details Physical sizes override theme aspect-ratio presets. A coordinate
#'   system with a fixed aspect ratio is retained and must agree with the requested
#'   panel dimensions, otherwise an error is raised. Axis alignment includes
#'   space reserved by [add_significance()]. Shared guides are stacked vertically
#'   and the canvas grows to fit them; panel dimensions do not shrink.
#'   Compose layers, facets and themes on the source ggplots before assembly.
#'   For one data frame split into row/column conditions, add
#'   [ggplot2::facet_grid()] to a source plot first. Its `scales = "free"` shares
#'   x within columns and y within rows, with column strips at the top and row
#'   strips at the right. The layout's `share_x` / `share_y` instead synchronise
#'   a range across all supplied plots and are not needed for a facet grid.
#' @return A gtable with fixed dimensions and attached prepared plots. Save it
#'   with [nice_save()]; extract a collected legend with [plot_legend()].
#' @export
#' @examples
#' p <- plot_means(mtcars, "cyl", "mpg")
#' q <- plot_boxplots(mtcars, "cyl", "mpg", show_points = FALSE)
#' figure <- plot_layout(list(p, q), ncol = 2, panel_width = c(30, 45),
#'                       panel_height = 35, share_y = TRUE, axes = "collect",
#'                       labels = c("A", "B"))
#' \dontrun{
#' nice_save("figure.pdf", figure)
#' }
plot_layout <- function(plots, nrow = NULL, ncol = NULL, design = NULL,
                         panel_width = 35, panel_height = 30, units = c("mm", "cm", "in"),
                         spacing = 3, share_x = FALSE, share_y = FALSE,
                         axes = c("keep", "collect"),
                         legend = c("inside", "shared", "separate", "none"),
                         legend_position = c("top", "bottom", "left", "right"),
                         legend_nrow = NULL, labels = NULL, label_size = 9) {
  if (!is.list(plots) || !length(plots) || !all(vapply(plots, inherits, logical(1), "ggplot"))) {
    stop("`plots` must be a non-empty list of ggplots.", call. = FALSE)
  }
  units <- match.arg(units)
  axes <- match.arg(axes)
  legend <- match.arg(legend)
  legend_position <- match.arg(legend_position)
  for (flag in list(share_x, share_y)) if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
    stop("`share_x` and `share_y` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(spacing) || length(spacing) != 1 || !is.finite(spacing) || spacing < 0) stop("`spacing` must be non-negative mm.", call. = FALSE)
  if (!is.null(legend_nrow)) check_positive(legend_nrow, "legend_nrow", integer = TRUE)
  check_positive(label_size, "label_size")
  design <- panel_design(length(plots), nrow, ncol, design)
  nc <- base::ncol(design)
  nr <- base::nrow(design)
  widths <- panel_sizes(panel_width, nc, units, "panel_width")
  heights <- panel_sizes(panel_height, nr, units, "panel_height")
  if (!is.null(labels) && (!is.character(labels) || length(labels) != length(plots) || anyNA(labels))) {
    stop("`labels` must have one character label per plot.", call. = FALSE)
  }
  if (axes == "collect" && !share_x && !share_y) stop("Collect axes only after explicitly sharing their ranges.", call. = FALSE)
  built <- lapply(plots, ggplot2::ggplot_build)
  if (share_x) plots <- share_panel_axis(plots, built, "x")
  if (share_y) plots <- share_panel_axis(plots, built, "y")
  shared <- if (legend %in% c("shared", "separate")) collect_panel_legends(plots, legend_position, legend_nrow) else NULL
  positions <- lapply(seq_along(plots), function(i) which(design == i, arr.ind = TRUE)[1, ])
  grobs <- lapply(seq_along(plots), function(i) {
    p <- plots[[i]]
    at <- positions[[i]]
    if (legend != "inside") p <- p + ggplot2::theme(legend.position = "none")
    if (axes == "collect") p <- suppress_panel_axes(p, design, at, share_x, share_y)
    if (!is.null(labels)) p <- p + ggplot2::labs(tag = labels[i]) + ggplot2::theme(
      plot.tag = ggplot2::element_text(size = label_size, face = "bold"),
      plot.tag.position = "topleft", plot.tag.location = "margin")
    g <- ggplot2::ggplotGrob(p)
    panels <- g$layout[grepl("^panel($|-)", g$layout$name), ]
    cols <- sort(unique(panels$l))
    rows <- sort(unique(panels$t))
    # Coordinate aspect constraints carry meaning; theme presets are only defaults.
    b <- ggplot2::ggplot_build(p)
    for (param in b$layout$panel_params) {
      aspect <- p$coordinates$aspect(param)
      if (!is.null(aspect) && !isTRUE(all.equal(aspect, heights[at[1]] / widths[at[2]], tolerance = 1e-6))) {
        stop("Requested panel dimensions conflict with a fixed coordinate aspect ratio in plot ", i, ".", call. = FALSE)
      }
    }
    g$widths[cols] <- grid::unit(rep(widths[at[2]], length(cols)), "mm")
    g$heights[rows] <- grid::unit(rep(heights[at[1]], length(rows)), "mm")
    g$respect <- FALSE
    attr(g, "panel_cols") <- cols
    attr(g, "panel_rows") <- rows
    g
  })
  # Equalise each exterior/inter-facet band without changing panel dimensions.
  for (col in seq_len(nc)) {
    ids <- which(vapply(positions, function(at) at[2] == col, logical(1)))
    grobs[ids] <- align_panel_bands(grobs[ids], "widths", "panel_cols")
  }
  for (row in seq_len(nr)) {
    ids <- which(vapply(positions, function(at) at[1] == row, logical(1)))
    grobs[ids] <- align_panel_bands(grobs[ids], "heights", "panel_rows")
  }
  # Resolve font/grob-dependent exterior bands once so device changes cannot
  # change the canvas budget while the inner panel sizes stay fixed.
  grobs <- lapply(grobs, function(g) {
    g$widths <- grid::unit(grid::convertWidth(g$widths, "mm", valueOnly = TRUE), "mm")
    g$heights <- grid::unit(grid::convertHeight(g$heights, "mm", valueOnly = TRUE), "mm")
    g
  })
  cell_width <- vapply(seq_len(nc), function(col) max(vapply(which(vapply(positions,
    function(at) at[2] == col, logical(1))), function(i) grob_mm(grobs[[i]])[1], numeric(1))), numeric(1))
  cell_height <- vapply(seq_len(nr), function(row) max(vapply(which(vapply(positions,
    function(at) at[1] == row, logical(1))), function(i) grob_mm(grobs[[i]])[2], numeric(1))), numeric(1))
  interleave <- function(values) as.numeric(rbind(values, c(rep(spacing, length(values) - 1L), 0)))[seq_len(2L * length(values) - 1L)]
  figure <- gtable::gtable(widths = grid::unit(interleave(cell_width), "mm"),
                            heights = grid::unit(interleave(cell_height), "mm"))
  for (i in seq_along(grobs)) figure <- gtable::gtable_add_grob(figure, grobs[[i]],
    t = 2L * positions[[i]][1] - 1L, l = 2L * positions[[i]][2] - 1L,
    name = paste0("plot-", i), clip = "off")
  if (legend == "shared" && !is.null(shared)) figure <- attach_panel_legend(figure, shared, legend_position, spacing)
  attr(figure, "kiyonaga_shared_legend") <- shared
  attr(figure, "kiyonaga_fixed_panels") <- TRUE
  attr(figure, "kiyonaga_plots") <- plots
  attr(figure, "kiyonaga_design") <- design
  figure
}

panel_design <- function(n, nr, nc, design) {
  if (is.null(design)) {
    if (!is.null(nr)) check_positive(nr, "nrow", integer = TRUE)
    if (!is.null(nc)) check_positive(nc, "ncol", integer = TRUE)
    if (is.null(nr) && is.null(nc)) nc <- ceiling(sqrt(n))
    if (is.null(nc)) nc <- ceiling(n / nr)
    if (is.null(nr)) nr <- ceiling(n / nc)
    if (nr * nc < n) stop("Grid is too small for the plots.", call. = FALSE)
    design <- matrix(c(seq_len(n), rep(NA_integer_, nr * nc - n)), nrow = nr, byrow = TRUE)
  }
  if (!is.matrix(design) || !is.numeric(design) || !identical(sort(as.numeric(design[!is.na(design)])), as.numeric(seq_len(n))) ||
      any(rowSums(!is.na(design)) == 0) || any(colSums(!is.na(design)) == 0)) {
    stop("`design` must contain each plot index once, with no empty rows or columns.", call. = FALSE)
  }
  design
}

panel_sizes <- function(values, n, units, name) {
  if (!is.numeric(values) || !length(values) || !length(values) %in% c(1L, n) || any(!is.finite(values) | values <= 0)) {
    stop("`", name, "` must be positive sizes: one value or one per grid column/row.", call. = FALSE)
  }
  grid::convertWidth(grid::unit(rep_len(values, n), units), "mm", valueOnly = TRUE)
}

align_panel_bands <- function(grobs, dimension, panels) {
  if (!length(grobs)) return(grobs)
  counts <- vapply(grobs, function(g) length(attr(g, panels)), integer(1))
  if (length(unique(counts)) != 1L) stop("Facet panel counts must match within each layout column/row.", call. = FALSE)
  # Matching gtable structures allow alignment of titles, strips and annotation
  # bands as well as the plotting regions themselves.
  same_structure <- all(vapply(grobs, function(g) {
    length(g[[dimension]]) == length(grobs[[1]][[dimension]]) &&
      identical(attr(g, panels), attr(grobs[[1]], panels))
  }, logical(1)))
  if (same_structure) {
    common <- do.call(grid::unit.pmax, lapply(grobs, `[[`, dimension))
    return(lapply(grobs, function(g) { g[[dimension]] <- common; g }))
  }
  bands <- lapply(grobs, function(g) {
    at <- attr(g, panels)
    edges <- c(0, at, length(g[[dimension]]) + 1L)
    lapply(seq_len(length(edges) - 1L), function(i) {
      if (edges[i] + 1L >= edges[i + 1L]) integer() else seq.int(edges[i] + 1L, edges[i + 1L] - 1L)
    })
  })
  convert <- if (dimension == "widths") grid::convertWidth else grid::convertHeight
  sizes <- lapply(seq_along(grobs), function(i) vapply(bands[[i]], function(ids) {
    if (!length(ids)) 0 else convert(sum(grobs[[i]][[dimension]][ids]), "mm", valueOnly = TRUE)
  }, numeric(1)))
  maximum <- do.call(pmax, sizes)
  for (i in seq_along(grobs)) for (j in seq_along(maximum)) {
    delta <- maximum[j] - sizes[[i]][j]
    ids <- bands[[i]][[j]]
    if (delta > 1e-8 && length(ids)) {
      at <- ids[1]
      grobs[[i]][[dimension]][at] <- grobs[[i]][[dimension]][at] + grid::unit(delta, "mm")
    }
  }
  grobs
}

share_panel_axis <- function(plots, built, axis) {
  lapply(plots, check_cartesian)
  scales <- unlist(lapply(built, function(b) b$layout[[paste0("panel_scales_", axis)]]), recursive = FALSE)
  signature <- function(s) list(class = class(s)[1], trans = if (s$is_discrete()) NULL else s$get_transformation()$name,
                                 limits = if (s$is_discrete()) s$get_limits() else NULL)
  specs <- lapply(scales, signature)
  titles <- lapply(built, function(b) ggplot2::get_labs(b$plot)[[axis]])
  if (!all(vapply(specs, identical, logical(1), specs[[1]])) || !all(vapply(titles, identical, logical(1), titles[[1]]))) {
    stop("Incompatible ", axis, " scales or axis titles; keep ranges independent or explicitly harmonise their definitions.", call. = FALSE)
  }
  limits <- range(unlist(lapply(built, function(b) lapply(b$layout$panel_params, function(p) p[[paste0(axis, ".range")]]))))
  if (!all(is.finite(limits))) stop("Cannot share a non-finite range.", call. = FALSE)
  if (!scales[[1]]$is_discrete()) limits <- scales[[1]]$get_transformation()$inverse(limits)
  lapply(plots, function(p) {
    expand <- c(top = TRUE, right = TRUE, bottom = TRUE, left = TRUE)
    original <- p$coordinates$expand
    if (is.null(names(original))) expand[] <- rep_len(original, 4L) else expand[names(original)] <- original
    expand[if (axis == "x") c("left", "right") else c("top", "bottom")] <- FALSE
    copy_coord(p, xlim = if (axis == "x") limits else NULL,
                ylim = if (axis == "y") limits else NULL, expand = expand)
  })
}

suppress_panel_axes <- function(plot, design, at, share_x, share_y) {
  settings <- list()
  for (side in c("bottom", "top", "left", "right")) {
    axis <- if (side %in% c("bottom", "top")) "x" else "y"
    if (!(if (axis == "x") share_x else share_y)) next
    neighbour <- switch(side,
      bottom = any(!is.na(design[seq_len(nrow(design)) > at[1], at[2]])),
      top = any(!is.na(design[seq_len(nrow(design)) < at[1], at[2]])),
      left = any(!is.na(design[at[1], seq_len(ncol(design)) < at[2]])),
      right = any(!is.na(design[at[1], seq_len(ncol(design)) > at[2]])))
    if (neighbour) for (element in c("text", "ticks", "title", "line")) {
      settings[[paste("axis", element, axis, side, sep = ".")]] <- ggplot2::element_blank()
    }
  }
  plot + do.call(ggplot2::theme, settings)
}

collect_panel_legends <- function(plots, position, nrow) {
  legends <- list()
  signatures <- list()
  for (plot in plots) {
    source <- plot + ggplot2::theme(legend.position = position)
    b <- ggplot2::ggplot_build(source)
    params <- b$plot$guides$params
    for (id in names(params)) {
      param <- params[[id]]
      key <- param$key
      # Colour and fill can encode the same categories across different geoms.
      if (all(c("colour", "fill") %in% names(key)) && identical(key$colour, key$fill)) key$fill <- NULL
      if ("fill" %in% names(key) && !"colour" %in% names(key)) names(key)[names(key) == "fill"] <- "colour"
      key <- key[sort(names(key))]
      rownames(key) <- NULL
      continuous <- list()
      for (aesthetic in param$aesthetic) {
        scale <- b$plot$scales$get_scales(aesthetic)
        if (is.null(scale) || scale$is_discrete()) next
        limits <- scale$get_limits()
        sample <- list(limits = limits, values = scale$map(seq(min(limits), max(limits), length.out = 51)))
        if (!any(vapply(continuous, identical, logical(1), sample))) continuous[[length(continuous) + 1L]] <- sample
      }
      sig <- list(title = param$title, type = param$name, key = key,
                  continuous = continuous,
                  override = if (length(param$override.aes)) param$override.aes else NULL,
                  reverse = param$reverse)
      matches <- which(vapply(signatures, function(x) identical(x$title, sig$title), logical(1)))
      if (length(matches)) {
        if (!identical(signatures[[matches[1]]], sig)) stop("Incompatible shared legends with the same title; use separate titles or legend = 'inside'.", call. = FALSE)
        next
      }
      aes <- b$plot$guides$aesthetics
      aes <- unique(c(aes, unlist(lapply(params, `[[`, "aesthetic"))))
      options <- stats::setNames(rep(list("none"), length(aes)), aes)
      guide <- ggplot2::ggproto(NULL, b$plot$guides$guides[[id]])
      if (!is.null(nrow) && identical(param$name, "legend")) {
        settings <- guide$params
        settings$nrow <- nrow
        settings$ncol <- NULL
        settings$byrow <- TRUE
        guide$params <- settings
      }
      options[[param$aesthetic[1]]] <- guide
      one <- source + do.call(ggplot2::guides, options)
      legends[[length(legends) + 1L]] <- plot_legend(one)
      signatures[[length(signatures) + 1L]] <- sig
    }
  }
  if (!length(legends)) return(NULL)
  sizes <- lapply(legends, grob_mm)
  width <- max(vapply(sizes, `[[`, numeric(1), 1L))
  heights <- vapply(sizes, `[[`, numeric(1), 2L)
  # A small fixed buffer also protects legend text across raster/vector font
  # metrics and when the legend is exported on its own.
  g <- gtable::gtable(widths = grid::unit(c(1, width, 1), "mm"),
                       heights = grid::unit(c(1, heights, 1), "mm"))
  for (i in seq_along(legends)) g <- gtable::gtable_add_grob(g, legends[[i]], t = i + 1L, l = 2, clip = "off")
  g
}

attach_panel_legend <- function(figure, legend, position, spacing) {
  size <- grob_mm(figure)
  key <- grob_mm(legend)
  horizontal <- position %in% c("top", "bottom")
  width <- if (horizontal) max(size[1], key[1]) else size[1] + spacing + key[1]
  height <- if (horizontal) size[2] + spacing + key[2] else max(size[2], key[2])
  xplot <- if (horizontal) (width - size[1]) / 2 else if (position == "left") key[1] + spacing else 0
  yplot <- if (horizontal && position == "top") key[2] + spacing else if (!horizontal) (height - size[2]) / 2 else 0
  xkey <- if (horizontal) (width - key[1]) / 2 else if (position == "right") size[1] + spacing else 0
  ykey <- if (horizontal && position == "bottom") size[2] + spacing else if (!horizontal) (height - key[2]) / 2 else 0
  g <- gtable::gtable(widths = grid::unit(width, "mm"), heights = grid::unit(height, "mm"))
  place <- function(child, x, y, size) grid::grobTree(child, vp = grid::viewport(
    x = grid::unit(x, "mm"), y = grid::unit(1, "npc") - grid::unit(y, "mm"),
    width = grid::unit(size[1], "mm"), height = grid::unit(size[2], "mm"), just = c("left", "top"), clip = "off"))
  g <- gtable::gtable_add_grob(g, place(figure, xplot, yplot, size), t = 1, l = 1, name = "plots", clip = "off")
  gtable::gtable_add_grob(g, place(legend, xkey, ykey, key), t = 1, l = 1, name = "shared-legend", clip = "off")
}
