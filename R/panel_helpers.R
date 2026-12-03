# Internal utilities shared by annotation, zoom and layout helpers.
check_plot <- function(plot) {
  if (!inherits(plot, "ggplot")) stop("`plot` must be a ggplot object.", call. = FALSE)
}

check_cartesian <- function(plot) {
  check_plot(plot)
  if (!inherits(plot$coordinates, "CoordCartesian") ||
      inherits(plot$coordinates, "CoordFlip")) {
    stop("This operation requires unflipped Cartesian coordinates.", call. = FALSE)
  }
}

check_bounds <- function(value, name) {
  if (!is.numeric(value) || length(value) != 2L || any(!is.finite(value)) ||
      value[1] >= value[2]) {
    stop("`", name, "` must be two finite increasing numbers.", call. = FALSE)
  }
}

copy_coord <- function(plot, xlim = NULL, ylim = NULL, expand = NULL, clip = NULL) {
  parent <- plot$coordinates
  force(parent)
  coord <- ggplot2::ggproto(NULL, parent)
  limits <- coord$limits
  if (!is.null(xlim)) limits$x <- xlim
  if (!is.null(ylim)) limits$y <- ylim
  coord$limits <- limits
  if (!is.null(expand)) coord$expand <- expand
  if (!is.null(clip)) coord$clip <- clip
  plot$coordinates <- coord
  plot
}

grob_mm <- function(grob) {
  c(width = grid::convertWidth(sum(grob$widths), "mm", valueOnly = TRUE),
    height = grid::convertHeight(sum(grob$heights), "mm", valueOnly = TRUE))
}

axis_value <- function(value, view) {
  if (view$scale$is_discrete()) {
    if (is.numeric(value)) return(as.numeric(value))
    at <- match(as.character(value), view$scale$get_limits())
    if (anyNA(at)) stop("Unknown x category in comparisons.", call. = FALSE)
    return(as.numeric(at))
  }
  if (!is.numeric(value)) stop("Continuous endpoints must be numeric.", call. = FALSE)
  value <- view$scale$transform(value)
  if (any(!is.finite(value))) stop("Endpoints are outside the scale transformation domain.", call. = FALSE)
  value
}

text_bottom_space <- function(plot, element, amount) {
  text <- ggplot2::calc_element(element, ggplot2::theme_get() + plot$theme)
  margin <- text$margin
  if (is.null(margin)) margin <- ggplot2::margin()
  values <- grid::convertHeight(margin, "mm", valueOnly = TRUE)
  values[3] <- values[3] + amount
  settings <- stats::setNames(list(ggplot2::element_text(margin =
    ggplot2::margin(values[1], values[2], values[3], values[4], unit = "mm"))), element)
  plot + do.call(ggplot2::theme, settings)
}
