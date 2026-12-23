#' Draw outward petals for selected hierarchy rings
#'
#' Add after [geom_radsun()] or [radar_sunburst()]. The base of each
#' petal follows a sector's outer arc. Its two sides curve from the ends
#' of that arc to a common tip. Use [flower_manual()] for individual paths.
#'
#' @param mapping Optional ggplot2 aes() on the component's input rows.
#'   Map `value` (alias `polar_value`) to a numeric column, column name or
#'   row expression. The first metric is the fallback, then record counts.
#'   `aes(polar_value = ...)` on the base component supplies a shared default.
#' @param levels Positive integer levels counted from 1 at the root, or
#'   "all" (default) to consider every occupied level.
#' @param origin Only "rim" is supported. Petals start on the sector arc.
#' @param allow_overlap FALSE draws on exposed arcs only. If some rows stop
#'   at a parent, only these rows and the arc left free by its children are
#'   used. Covered arcs are skipped. TRUE uses every selected node's full
#'   arc and all its rows, allowing petals to cover child sectors.
#' @param stat A statistic from [radar_sunburst_data()] or a function of one
#'   numeric vector returning one finite number. A callback can request
#'   `data`, `path`, `root` and `metric` by name. Defaults to the mean of
#'   mapped values, the sum for stacks, or counts without a measurement.
#' @param height Positive radial distance for the value range. Defaults to
#'   0.9 for petals, 0.55 for other outer marks, and the space from the
#'   starting circle to the first ring for inner marks.
#' @param width Fraction of the available arc used, greater than 0 and at
#'   most 1. Petals use the entire arc by default.
#' @param curvature Side curvature, greater than 0 and at most 1. Larger
#'   values keep the base broad and pull the sides closer near the tip.
#' @param bend Radial position of the control points as a fraction of petal
#'   height, from 0 (near the base) to 1 (near the tip).
#' @param tip Tip position clockwise across the selected width, from 0 to 1.
#' @param show Logical default visibility. Combine FALSE with path-specific
#'   `show = TRUE` to draw only selected paths.
#' @param fill Fill colour. NULL uses the root palette or the stack palette.
#' @param color,colour,col Outline or stem colour. Supply only one spelling.
#' @param linewidth,linetype Non-negative stroke width in mm and a line type.
#' @param alpha Opacity between 0 and 1.
#' @param ylim,ymin,ymax Layer-specific finite increasing limits, supplied as
#'   a pair or individual bounds. By default the range includes zero and the
#'   displayed data. Values outside the limits are errors. Petals start at
#'   the lower limit. Bars and lollipops require non-negative summaries and
#'   limits. Their baseline is zero or the supplied positive lower bound.
#' @returns A plot modifier. See [radsun_extract()] with `what = "overlays"`
#'   for the values and positions of the displayed marks.
#' @examples
#' p <- radar_sunburst(radar_tickets, hierarchy = c("category", "issue"),
#'                     stat = NA, inner_radius = 1.4)
#' p + geom_flower(ggplot2::aes(value = solved), ylim = c(0, 100)) +
#'   flower_manual(path1 = c("Delivery", "Delay"), bend1 = .8, fill1 = "tomato",
#'                 path2 = "Other", show2 = FALSE)
#' p + geom_flower(levels = 1, allow_overlap = TRUE, alpha = .35, stat = "n")
#' @export
geom_flower <- function(mapping = NULL, levels = "all", origin = "rim",
                        allow_overlap = FALSE, stat = NULL, height = NULL,
                        width = 1, curvature = .65, bend = .55, tip = .5,
                        show = TRUE, fill = NULL, color = "white", linewidth = .35,
                        linetype = "solid", alpha = .85, ylim = NULL, ymin = NULL,
                        ymax = NULL, colour = NULL, col = NULL) {
  overlay_layer("flower", as.list(environment()), names(match.call()))
}

#' Add polar bars, stacked bars, lollipops or boxplots
#'
#' Add to a chart with [geom_radsun()]. Inner marks summarise all rows of
#' each root. Outer marks summarise rows ending at the same complete path.
#' When some rows stop at a parent with children, their marks occupy just
#' the unpainted interval before its first child.
#'
#' Bars can start at the centre, at an inner circle or outside the sunburst.
#' Stacks require a positive inner circle. Boxes use a positive inner circle
#' or the outside. Lollipops are always outside. All scales grow outwards.
#'
#' @inheritParams geom_flower
#' @param mapping Optional ggplot2 aes() evaluated on the original rows.
#'   Map `value` or `polar_value` to a finite numeric vector. The first
#'   metric is used if omitted. Boxes need observations. Other layers can
#'   count records. Stacks also require `stack` or `polar_stack` identifying
#'   each segment. Use `polar_value` and `polar_stack` for inherited mappings.
#' @param inner_out,outer_out For bars and boxes, select inner or outer marks.
#'   By default supplying `base_radius` selects inner marks, otherwise outer.
#'   Set both switches to TRUE to display both. Use `show` to hide marks.
#' @param base_radius Radius of the starting circle inside the first ring.
#'   Must be smaller than the chart's `inner_radius`. For inner bars the
#'   default is 0 (the centre). Stacks and inner boxes need a positive
#'   radius, defaulting to one quarter of `inner_radius`. The available
#'   height is `inner_radius - base_radius`.
#' @param align_zero If TRUE all outer marks share a zero circle outside
#'   the deepest occupied ring. Signed data reserve room for negative values
#'   below zero. FALSE attaches the scale to each path's own end.
#' @param stack_fills Colours in first appearance order or named for all
#'   observed stack groups. Stack segments must be non-negative and the
#'   limits must include zero and every cumulative total.
#' @param size Dot or outlier size in mm.
#' @param coef Non-negative whisker length multiplier. Whiskers end at the
#'   most extreme observations within this many interquartile ranges of
#'   the first and third quartiles (linear interpolation, type 7).
#' @param outliers Draw outlying observations and include them in the limits.
#' @returns An addable plot modifier. See [polarbar_manual()] for path
#'   overrides and [radsun_extract()] for numerical results.
#' @examples
#' p <- radar_sunburst(radar_tickets, hierarchy = c("category", "issue"),
#'                     stat = "echofalse", inner_radius = 1.25)
#' p + geom_polarbar(inner_out = TRUE)
#' p + geom_polarbar(base_radius = .4, outer_out = TRUE)
#' p + geom_polarstackbar(ggplot2::aes(stack = solved), base_radius = .3)
#' p + geom_polarlollipop(ggplot2::aes(value = reply), ylim = c(0, 100))
#' p + geom_polarboxplot(ggplot2::aes(value = solved), base_radius = .3)
#' @export
geom_polarbar <- function(mapping = NULL, stat = NULL, base_radius = NULL,
                          inner_out = !is.null(base_radius), outer_out = !isTRUE(inner_out),
                          align_zero = TRUE, height = NULL, width = .8,
                          show = TRUE, fill = NULL, color = "white", linewidth = .35,
                          linetype = "solid", alpha = .85, ylim = NULL, ymin = NULL,
                          ymax = NULL, colour = NULL, col = NULL) {
  overlay_layer("polarbar", as.list(environment()), names(match.call()))
}

#' @rdname geom_polarbar
#' @export
geom_polarstackbar <- function(mapping = NULL, stat = NULL, base_radius = NULL,
                               height = NULL, width = .8,
                               show = TRUE, fill = NULL, color = "white", linewidth = .35,
                               linetype = "solid", alpha = .85, stack_fills = NULL,
                               ylim = NULL, ymin = NULL, ymax = NULL, colour = NULL, col = NULL) {
  overlay_layer("polarstackbar", as.list(environment()), names(match.call()))
}

#' @rdname geom_polarbar
#' @export
geom_polarlollipop <- function(mapping = NULL, stat = NULL,
                               align_zero = TRUE, height = NULL, width = .8,
                               show = TRUE, fill = NULL, color = "#283142", linewidth = .35,
                               linetype = "solid", alpha = .85, size = 1.6,
                               ylim = NULL, ymin = NULL, ymax = NULL, colour = NULL, col = NULL) {
  overlay_layer("polarlollipop", as.list(environment()), names(match.call()))
}

#' @rdname geom_polarbar
#' @export
geom_polarboxplot <- function(mapping = NULL, base_radius = NULL,
                              inner_out = !is.null(base_radius), outer_out = !isTRUE(inner_out),
                              align_zero = TRUE, height = NULL, width = .8,
                              show = TRUE, fill = NULL, color = "#283142", linewidth = .35,
                              linetype = "solid", alpha = .85, size = 1.6, coef = 1.5,
                              outliers = TRUE, ylim = NULL, ymin = NULL, ymax = NULL,
                              colour = NULL, col = NULL) {
  overlay_layer("polarboxplot", as.list(environment()), names(match.call()))
}

overlay_layer <- function(kind, options, supplied) {
  if (length(intersect(supplied, c("color", "colour", "col"))) > 1L) {
    stop("Supply only one of color, colour and col.", call. = FALSE)
  }
  for (key in c("colour", "col")) {
    if (key %in% supplied) options$color <- options[[key]]
    options[[key]] <- NULL
  }
  if (is.null(options$color)) stop("Supply a valid outline color.", call. = FALSE)
  mapping <- options$mapping
  if (!is.null(mapping) && !inherits(mapping, "uneval") && !inherits(mapping, "ggplot2::mapping")) {
    stop("Create the layer mapping with ggplot2::aes().", call. = FALSE)
  }
  keys <- sub("^polar_", "", names(mapping))
  allowed <- c("value", if (kind == "polarstackbar") "stack")
  if (anyDuplicated(keys) || !all(keys %in% allowed)) {
    stop("For geom_", kind, "() map each of ", paste(allowed, collapse = ", "),
         " at most once in aes(). Check: ", paste(names(mapping), collapse = ", "), ".", call. = FALSE)
  }
  options$mapping <- NULL
  if (kind %in% c("polarstackbar", "polarlollipop")) {
    options$inner_out <- kind == "polarstackbar"
    options$outer_out <- !options$inner_out
  }
  options <- check_overlay_options(options)
  if (kind != "flower") {
    if (!options$inner_out && !options$outer_out) {
      stop("Enable `inner_out` or `outer_out`. Use `show = FALSE` to hide marks.", call. = FALSE)
    }
    if (!is.null(options$base_radius)) {
      if (!options$inner_out) stop("`base_radius` requires `inner_out = TRUE`.", call. = FALSE)
      positive_scalar(options$base_radius, "base_radius", zero = kind == "polarbar")
    }
  }
  local <- if (length(keys)) stats::setNames(as.list(mapping), paste0("polar_", keys)) else list()
  modifier("overlay", list(kind = kind, options = options, mapping = local, paths = list()))
}

check_overlay_options <- function(opts) {
  for (key in intersect(names(opts), c("inner_out", "outer_out", "align_zero",
                                        "show", "allow_overlap", "outliers"))) {
    if (!is.null(dim(opts[[key]])) || !rlang::is_bool(opts[[key]])) {
      stop("`", key, "` must be TRUE or FALSE.", call. = FALSE)
    }
  }
  for (key in intersect(names(opts), c("width", "curvature", "tip", "bend", "alpha"))) {
    x <- opts[[key]]
    strict <- key %in% c("width", "curvature")
    if (!is_number(x) || x < 0 || x > 1 || (strict && x == 0)) {
      stop("`", key, "` must be ", if (strict) "greater than 0 and at most 1." else
        "between 0 and 1.", call. = FALSE)
    }
  }
  for (key in intersect(names(opts), c("height", "size", "linewidth", "coef"))) {
    if (!is.null(opts[[key]]) || key != "height") {
      positive_scalar(opts[[key]], key, zero = key %in% c("linewidth", "coef"))
    }
  }
  if (!is.null(opts$fill)) validate_colors(opts$fill, "fill", scalar = TRUE)
  if ("color" %in% names(opts)) validate_colors(opts$color, "color", scalar = TRUE)
  if ("linetype" %in% names(opts)) opts$linetype <- check_line(opts$linetype)
  if ("origin" %in% names(opts)) choice(opts$origin, "rim", "origin")
  if ("levels" %in% names(opts) && !identical(opts$levels, "all")) {
    x <- opts$levels
    if (!is.numeric(x) || !is.null(dim(x)) || !length(x) || any(!is.finite(x)) ||
        any(x < 1 | x != floor(x)) || anyDuplicated(x)) {
      stop("Use distinct positive integer `levels` or 'all'.", call. = FALSE)
    }
  }
  if (!is.null(opts$stat) && axis_statistic(opts$stat)$empty) {
    stop("Use `show = FALSE` to hide marks, or supply a numeric statistic.", call. = FALSE)
  }
  if ("value" %in% names(opts) && !is_number(opts$value)) {
    stop("Manual `value` must be one finite number.", call. = FALSE)
  }
  opts
}
