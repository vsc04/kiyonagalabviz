# Internal drawing helpers keep curve and reference line types independent.
density_curve_types <- function(linetypes, grouping) {
  if (is.null(linetypes)) return(NULL)
  if (is.null(grouping$group)) {
    if (length(linetypes) != 1L || anyNA(linetypes)) stop("Ungrouped densities need one curve line type.", call. = FALSE)
    return(linetypes)
  }
  density_named_types(linetypes, grouping$limits, "linetypes")
}

density_named_types <- function(types, levels, name) {
  if ((!is.character(types) && !is.numeric(types)) || is.null(names(types)) ||
      anyDuplicated(names(types)) || anyNA(types) || any(!levels %in% names(types))) {
    stop("`", name, "` must name a line type for every group or reference label.", call. = FALSE)
  }
  types[levels]
}

density_references <- function(plot, references, grouping, types, colour, linewidth,
                                alpha, legend, title, nrow) {
  check_columns(references, c("xintercept", "label"), numeric = "xintercept")
  if (any(!is.finite(references$xintercept))) stop("Reference positions must be finite numeric values.", call. = FALSE)
  if (anyNA(references$label) || any(!nzchar(as.character(references$label)))) stop("Reference labels must be non-empty.", call. = FALSE)
  check_positive(linewidth, "reference_linewidth")
  check_opacity(alpha, "reference_alpha")
  references <- unique(references)
  levels <- if (is.factor(references$label)) levels(references$label) else unique(as.character(references$label))
  if (is.null(types)) types <- stats::setNames(rep_len(c("dashed", "dotted", "dotdash", "longdash", "twodash", "solid"), length(levels)), levels)
  types <- density_named_types(types, levels, "reference_linetypes")
  references$label <- factor(references$label, levels = levels)
  if (!"group" %in% names(references)) references$group <- NA_character_
  refs_group <- as.character(references$group)
  grouped <- !is.na(refs_group)
  if (any(grouped) && (is.null(grouping$group) || any(!refs_group[grouped] %in% grouping$limits))) {
    stop("Reference groups must match the distribution's group levels.", call. = FALSE)
  }
  references$.kiyonaga_reference_group <- factor(refs_group, levels = grouping$limits)
  if (!"linewidth" %in% names(references)) references$linewidth <- linewidth
  if (!"alpha" %in% names(references)) references$alpha <- alpha
  if (!is.numeric(references$linewidth) || any(!is.finite(references$linewidth) | references$linewidth <= 0)) stop("Reference widths must be positive numbers.", call. = FALSE)
  if (!is.numeric(references$alpha) || any(!is.finite(references$alpha) | references$alpha < 0 | references$alpha > 1)) stop("Reference alpha must be between 0 and 1.", call. = FALSE)
  # Missing facet selectors broadcast across panels. Split by selector presence
  # so a shared row with NA does not accidentally create an extra NA facet.
  selectors <- setdiff(intersect(names(references), names(grouping$data)),
    c("xintercept", "label", "group", "linewidth", "alpha", ".kiyonaga_reference_group"))
  masks <- if (length(selectors)) apply(is.na(references[selectors]), 1, paste, collapse = "/") else rep("", nrow(references))
  partitions <- split(seq_len(nrow(references)), paste(grouped, masks))
  key_shown <- FALSE
  for (rows in partitions) {
    shared <- !grouped[rows[1]]
    line_data <- references[rows, , drop = FALSE]
    absent <- selectors[vapply(line_data[selectors], function(x) all(is.na(x)), logical(1))]
    line_data[absent] <- NULL
    if (shared) line_data$group <- NULL
    mapping <- ggplot2::aes(reference_at = .data[["xintercept"]],
      linetype = .data[["label"]], reference_width = .data[["linewidth"]],
      reference_alpha = .data[["alpha"]])
    if (!shared) mapping$colour <- ggplot2::aes(colour = .data[[".kiyonaga_reference_group"]])$colour
    plot <- plot + ggplot2::layer(geom = GeomKiyonagaDensityReference,
      stat = "identity", position = "identity", data = line_data,
      mapping = mapping, inherit.aes = FALSE,
      show.legend = c(colour = FALSE, fill = FALSE, linetype = legend && !key_shown),
      params = if (shared) list(colour = colour) else list())
    key_shown <- TRUE
  }
  guide <- if (legend) ggplot2::guide_legend(order = 2, nrow = nrow, byrow = TRUE,
    override.aes = list(colour = colour, linewidth = linewidth, alpha = alpha)) else "none"
  plot + ggplot2::scale_linetype_manual(values = types, limits = levels, drop = FALSE,
                                        name = title, guide = guide) +
    ggplot2::theme(legend.box = "vertical")
}

GeomKiyonagaDensity <- ggplot2::ggproto("GeomKiyonagaDensity", ggplot2::GeomDensity,
  default_aes = utils::modifyList(ggplot2::GeomDensity$default_aes, ggplot2::aes(curve_linetype = "solid")),
  draw_panel = function(self, data, panel_params, coord, ...) {
    data$linetype <- data$curve_linetype
    ggplot2::GeomDensity$draw_panel(data, panel_params, coord, ...)
  }
)

StatKiyonagaWeightedDensity <- ggplot2::ggproto("StatKiyonagaWeightedDensity", ggplot2::StatDensity,
  setup_data = function(data, params) {
    finite <- is.finite(data$x)
    totals <- tapply(data$weight[finite], interaction(data$PANEL[finite], data$group[finite], drop = TRUE), sum)
    if (any(totals <= 0, na.rm = TRUE)) stop("Every estimated group/facet must have positive total weight.", call. = FALSE)
    ggplot2::StatDensity$setup_data(data, params)
  }
)

GeomKiyonagaDensityReference <- ggplot2::ggproto("GeomKiyonagaDensityReference", ggplot2::GeomVline,
  required_aes = c("reference_at", "reference_width", "reference_alpha"),
  draw_panel = function(data, panel_params, coord, lineend = "butt") {
    data$xintercept <- panel_params$x$scale$transform(data$reference_at)
    data$linewidth <- data$reference_width
    data$alpha <- data$reference_alpha
    ggplot2::GeomVline$draw_panel(data, panel_params, coord, lineend = lineend)
  }
)
