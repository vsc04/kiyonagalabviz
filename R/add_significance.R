#' Add supplied significance comparisons outside a plot's data panel
#'
#' Draws brackets in physical space above each panel, without training or
#' extending the data scales. No tests or p-value adjustments are performed.
#'
#' @param plot A Cartesian ggplot, including faceted bar, box or point plots.
#'   Add facets and position scales before calling this helper.
#' @param comparisons Data frame with `xmin`, `xmax` and either `p` or `label`.
#'   Character endpoints identify x categories; numeric endpoints are continuous
#'   x values, or discrete-axis positions (including fractional dodged positions).
#'   Optional `group1` / `group2` identify dodged groups by their colour/fill scale
#'   values; combined subgroup labels use the existing `"group / subgroup"` names.
#'   Optional `height` and `label_height` are millimetres above the panel top;
#'   `label_x` is an x value/position. Facet columns select matching panels;
#'   alternatively, `panel` contains built panel numbers. Omit both to repeat
#'   comparisons in every panel.
#' @param label_format Format for supplied p-values: `"stars"` or `"p"`.
#'   Non-missing supplied labels always take precedence. Stars use p <= .001,
#'   .01 and .05; other values produce `"ns"`. Missing p-values produce `"NA"`.
#' @param digits Significant digits for exact p-value labels.
#' @param spacing First bracket's distance above the panel, in mm.
#' @param step Minimum vertical distance between stacked brackets, in mm.
#'   Multi-line labels increase the spacing when necessary.
#' @param stack Stack successive comparisons within each panel? Explicit heights
#'   override automatic stacking. Calls added separately reserve separate bands.
#' @param tip_length Downward bracket-tip length in mm. Defaults to `0` for a
#'   horizontal line; supply a positive value to add vertical tips.
#' @param text_gap Distance between bracket and label in mm.
#' @param linewidth Bracket line width in mm.
#' @param text_size Label size in points.
#' @param colour Bracket and label colour.
#' @param position_layer Optional layer number used to locate dodged centres.
#'   By default, use the last point, box or bar summary layer with a unique centre
#'   for the requested category and group. Jittered individual dots are excluded.
#' @return A composable ggplot. Coordinate clipping is disabled and physical
#'   space below titles/top strips and between facets is reserved for annotations.
#'   An empty subtitle may be inserted as a spacer. Top facet strip
#'   backgrounds are removed to keep the annotation band unobscured.
#' @export
#' @examples
#' p <- plot_means(mtcars, "cyl", "mpg")
#' add_significance(p, data.frame(xmin = "4", xmax = "6", p = 0.012))
#' p <- plot_means(mtcars, "cyl", "mpg", group = "am")
#' add_significance(p, data.frame(xmin = "4", xmax = "4",
#'   group1 = "0", group2 = "1", label = "p = 0.02"))
add_significance <- function(plot, comparisons, label_format = c("stars", "p"),
                              digits = 3, spacing = 3, step = 5, stack = TRUE,
                              tip_length = 0, text_gap = 1, linewidth = .3,
                              text_size = 8, colour = "black", position_layer = NULL) {
  check_cartesian(plot)
  label_format <- match.arg(label_format)
  check_columns(comparisons, c("xmin", "xmax"))
  for (name in c("spacing", "step", "text_gap", "linewidth", "text_size", "digits")) {
    check_positive(get(name), name)
  }
  if (!is.numeric(tip_length) || length(tip_length) != 1L || !is.finite(tip_length) || tip_length < 0) {
    stop("`tip_length` must be a non-negative number.", call. = FALSE)
  }
  if (!is.logical(stack) || length(stack) != 1L || is.na(stack)) stop("`stack` must be TRUE or FALSE.", call. = FALSE)
  if (!nrow(comparisons)) return(plot)
  if (!any(c("p", "label") %in% names(comparisons))) stop("Supply `p` or `label`.", call. = FALSE)
  if ("p" %in% names(comparisons) && (!is.numeric(comparisons$p) ||
      any(comparisons$p < 0 | comparisons$p > 1, na.rm = TRUE))) {
    stop("Supplied p-values must be between 0 and 1.", call. = FALSE)
  }
  labels <- if ("p" %in% names(comparisons)) {
    vapply(comparisons$p, function(p) {
      if (is.na(p)) return("NA")
      if (label_format == "p") return(paste0("p = ", format(p, digits = digits, scientific = p > 0 && p < .001, trim = TRUE)))
      if (p <= .001) "***" else if (p <= .01) "**" else if (p <= .05) "*" else "ns"
    }, character(1))
  } else rep(NA_character_, nrow(comparisons))
  if ("label" %in% names(comparisons)) {
    custom <- !is.na(comparisons$label)
    labels[custom] <- as.character(comparisons$label[custom])
  }
  if (anyNA(labels)) stop("Each comparison needs a label or p-value.", call. = FALSE)
  # Multi-line custom labels need a larger stacking interval than single stars.
  lines <- max(lengths(strsplit(labels, "\n", fixed = TRUE)))
  if (lines > 1L) step <- max(step, lines * text_size / 72.27 * 25.4 * 1.2 + text_gap + tip_length)
  built <- ggplot2::ggplot_build(plot)
  layout <- built$layout$layout
  facets <- setdiff(names(layout), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))
  selectors <- if ("panel" %in% names(comparisons)) character() else intersect(facets, names(comparisons))
  records <- list()
  counters <- integer(nrow(layout))
  existing <- attr(plot, "kiyonaga_annotation_mm")
  if (is.null(existing)) existing <- 0
  for (i in seq_len(nrow(comparisons))) {
    rows <- rep(TRUE, nrow(layout))
    if ("panel" %in% names(comparisons)) rows <- rows & as.character(layout$PANEL) %in% as.character(comparisons$panel[i])
    for (facet in selectors) rows <- rows & as.character(layout[[facet]]) == as.character(comparisons[[facet]][i])
    if (!any(rows)) stop("Comparison ", i, " matches no facet panel.", call. = FALSE)
    for (j in which(rows)) {
      view <- built$layout$panel_params[[j]]$x
      x1 <- significance_endpoint(comparisons$xmin[i], comparisons$group1[i], view, built, j, position_layer)
      x2 <- significance_endpoint(comparisons$xmax[i], comparisons$group2[i], view, built, j, position_layer)
      height <- if ("height" %in% names(comparisons) && !is.na(comparisons$height[i])) comparisons$height[i] else
        existing + spacing + if (stack) counters[j] * step else 0
      label_height <- if ("label_height" %in% names(comparisons) && !is.na(comparisons$label_height[i])) comparisons$label_height[i] else height + text_gap
      if (!is.numeric(height) || !is.numeric(label_height) || !is.finite(height) ||
          !is.finite(label_height) || height < tip_length || label_height < height) {
        stop("Heights must be finite mm offsets: height >= tip_length and label_height >= height.", call. = FALSE)
      }
      label_x <- if ("label_x" %in% names(comparisons) && !is.na(comparisons$label_x[i]))
        axis_value(comparisons$label_x[i], view) else mean(c(x1, x2))
      rec <- data.frame(endpoint1 = x1, endpoint2 = x2, label = labels[i],
                        height_mm = height, label_mm = label_height, label_at = label_x)
      for (facet in facets) rec[[facet]] <- layout[[facet]][j]
      records[[length(records) + 1L]] <- rec
      counters[j] <- counters[j] + 1L
    }
  }
  data <- do.call(rbind, records)
  label_lines <- lengths(strsplit(data$label, "\n", fixed = TRUE))
  reserve <- max(data$label_mm + label_lines * text_size / 72.27 * 25.4 * 1.5) + 2
  plot <- copy_coord(plot, clip = "off")
  # Put the band immediately above the panel, below titles/legends, rather than
  # increasing an outer margin that would leave annotations overlapping titles.
  top_strip <- any(grepl("^strip-t", ggplot2::ggplot_gtable(built)$layout$name))
  if (top_strip) {
    plot <- text_bottom_space(plot, "strip.text.x.top", max(0, reserve - existing)) +
      ggplot2::theme(strip.background.x = ggplot2::element_blank())
  } else {
    if (is.null(ggplot2::get_labs(plot)$subtitle)) plot <- plot + ggplot2::labs(subtitle = "")
    plot <- text_bottom_space(plot, "plot.subtitle", max(0, reserve - existing))
  }
  if (!inherits(plot$facet, "FacetNull")) {
    current_spacing <- ggplot2::calc_element("panel.spacing.y", ggplot2::theme_get() + plot$theme)
    if (is.null(current_spacing)) current_spacing <- grid::unit(0, "mm")
    plot <- plot + ggplot2::theme(
      panel.spacing.y = grid::unit(max(reserve + 2,
        grid::convertHeight(current_spacing, "mm", valueOnly = TRUE)), "mm")
    )
  }
  plot <- plot + ggplot2::layer(
    geom = GeomKiyonagaSignificance, stat = "identity", position = "identity",
    data = data, inherit.aes = FALSE, show.legend = FALSE,
    mapping = ggplot2::aes(endpoint1 = .data[["endpoint1"]], endpoint2 = .data[["endpoint2"]],
                           label = .data[["label"]], height_mm = .data[["height_mm"]],
                           label_mm = .data[["label_mm"]], label_at = .data[["label_at"]]),
    params = list(tip_length = tip_length, linewidth = linewidth, text_size = text_size, colour = colour)
  )
  attr(plot, "kiyonaga_annotation_mm") <- max(existing, reserve)
  plot
}

significance_endpoint <- function(value, group, view, built, panel, layer) {
  at <- axis_value(value, view)
  if (length(at) != 1L || !is.finite(at)) stop("Comparison endpoints must be single finite values.", call. = FALSE)
  if (!length(group) || is.na(group)) return(at)
  candidates <- if (is.null(layer)) rev(seq_along(built$data)) else layer
  if (!is.numeric(candidates) || any(!candidates %in% seq_along(built$data))) stop("Invalid `position_layer`.", call. = FALSE)
  for (i in candidates) {
    geom <- built$plot$layers[[i]]$geom
    if (!inherits(geom, c("GeomPoint", "GeomBoxplot", "GeomBar", "GeomCol"))) next
    if (inherits(built$plot$layers[[i]]$position, c("PositionJitter", "PositionJitterdodge"))) next
    data <- built$data[[i]]
    if (!all(c("x", "PANEL") %in% names(data))) next
    rows <- as.integer(data$PANEL) == panel & abs(as.numeric(data$x) - at) < .5
    for (aesthetic in intersect(c("colour", "fill"), names(data))) {
      scale <- built$plot$scales$get_scales(aesthetic)
      if (is.null(scale) || !scale$is_discrete() || !as.character(group) %in% scale$get_limits()) next
      colour <- scale$map(as.character(group))
      centres <- unique(as.numeric(data$x[rows & !is.na(data[[aesthetic]]) & data[[aesthetic]] == colour]))
      if (length(centres) == 1L) return(centres)
    }
  }
  stop("Cannot uniquely locate dodged group '", group,
       "'. Supply numeric endpoints or `position_layer` for a summary layer.", call. = FALSE)
}

GeomKiyonagaSignificance <- ggplot2::ggproto("GeomKiyonagaSignificance", ggplot2::Geom,
  required_aes = c("endpoint1", "endpoint2", "label", "height_mm", "label_mm", "label_at"),
  draw_key = ggplot2::draw_key_blank,
  draw_panel = function(data, panel_params, coord, tip_length = 0, linewidth = .3,
                         text_size = 8, colour = "black") {
    children <- lapply(seq_len(nrow(data)), function(i) {
      d <- data[i, ]
      xs <- coord$transform(data.frame(x = c(d$endpoint1, d$endpoint2, d$label_at),
                                       y = panel_params$y.range[1]), panel_params)$x
      y <- grid::unit(1, "npc") + grid::unit(d$height_mm, "mm")
      grid::grobTree(
        grid::polylineGrob(x = grid::unit(c(xs[1], xs[1], xs[2], xs[2]), "npc"),
          y = grid::unit.c(y - grid::unit(tip_length, "mm"), y, y, y - grid::unit(tip_length, "mm")),
          gp = grid::gpar(col = colour, lwd = linewidth * 72.27 / 25.4, lineend = "butt")),
        grid::textGrob(d$label, x = xs[3], y = grid::unit(1, "npc") + grid::unit(d$label_mm, "mm"),
          just = "bottom", gp = grid::gpar(col = colour, fontsize = text_size))
      )
    })
    do.call(grid::grobTree, children)
  }
)
