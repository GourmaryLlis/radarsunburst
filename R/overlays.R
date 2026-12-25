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
#'   mapped values, including stack segments, or counts without a measurement.
#'   With `"identity"` each group must supply exactly one observation.
#' @param df Optional non-empty data frame for this layer. Omit for the
#'   original rows. Match by hierarchy names, or use a local mapping such
#'   as `aes(hierarchy = c(area, site), value = score)` for renamed columns.
#'   Rows can repeat or omit paths. Only existing paths are accepted. Inner
#'   marks and overlapping petals can use a prefix of the hierarchy.
#'   The base angles are unchanged. Base metrics and mappings are inherited
#'   only when using the original data.
#' @param value Fixed numeric value or list of values overriding the statistic.
#' @param style_stat Named list of statistics for styles mapped in aes(),
#'   e.g. `list(size = "max", point_fill = "first")`. Numeric columns
#'   default to mean. Text and logical columns default to mode (first tie).
#'   Numeric colour summaries are scaled from #D8EAF3 to #17476B within
#'   the layer. Character colours must be valid colour names or hex codes.
#' @details Map any applicable style in aes() including show, height, width,
#'   fill, color, linewidth, linetype, alpha and the petal shape fields.
#'   Alternatively use a scalar or a list per argument. Unnamed lists
#'   follow matching node order before hiding marks. Named lists override
#'   selected paths, e.g. `fill = list("A/B" = "tomato")`. An explicit
#'   path in a manual modifier takes precedence over a list or mapping.
#'   `allow_overlap` is always a single setting for the entire layer.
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
                        ymax = NULL, colour = NULL, col = NULL,
                        df = NULL, value = NULL, style_stat = list()) {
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
#' @param mapping A ggplot2 aes() evaluated on this layer's rows. Map
#'   `value` (alias `polar_value`) to a numeric column or expression.
#'   With original data the first base metric is a fallback for bars,
#'   boxes and lollipops. Stacks use `stack` (alias `polar_stack`) with an
#'   optional `value` for long data, or `metrics = c(a, b)` for wide data.
#'   With only `stack`, each segment counts records. Styles summarise
#'   once per root for stacks. For other marks they use the value's rows.
#' @param stat Summary as in [geom_flower()]. Numeric values default to the
#'   mean, counts to n. For boxes use `"boxplot"` on raw observations or
#'   `"identity"` with one row per path and all five ordered fields in
#'   `aes(ymin = lo, lower = q1, middle = med, upper = q3, ymax = hi)`.
#'   These aesthetics supply whiskers and hinges, distinct from scale limits.
#' @param base_radius -1 starts outside at the ring edge. -1.2 leaves
#'   a gap of 0.2 radial units. Values strictly between -1 and 0 are
#'   invalid. Only plain bars may start at 0. Positive radii below
#'   `inner_radius` give inner bars, stacks or boxes. Stacks default to
#'   one quarter of `inner_radius` and cannot go outside. Lollipops
#'   always require a value at or below -1.
#' @param align_zero,zero_align Equivalent outer alignment switches. TRUE
#'   uses the deepest ring for every path. FALSE uses each path's own
#'   end. Signed boxes reserve space below zero. Supply one spelling.
#' @param zero_line Show the reference arc at zero. By default it is drawn
#'   for outer marks if aligned or lifted (`base_radius < -1`). It is
#'   always suppressed if zero is outside the limits.
#' @param zero_color,zero_linewidth,zero_linetype,zero_alpha Reference
#'   arc colour, width in mm, line type and opacity.
#' @param length Alias for the lollipop value, also in aes() and manual
#'   settings. Stem length is proportional to the scaled value.
#' @param point_color,point_fill,point_alpha,point_stroke Point outline,
#'   interior, opacity and stroke width. Defaults follow color, fill,
#'   alpha and linewidth respectively. Stem styles are independent.
#' @param shape Lollipop point shape, one of circle, square, diamond, triangle.
#' @details Supply styles (including size, shape, point colours, coef
#'   and outliers where applicable) as in [geom_flower()], with a scalar,
#'   an ordered or path-named list, or an aesthetic plus `style_stat`.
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
#' p + geom_polarbar(base_radius = 0)
#' p + geom_polarbar(base_radius = .4) + geom_polarbar(base_radius = -1.2)
#' p + geom_polarstackbar(ggplot2::aes(stack = solved), base_radius = .3)
#' p + geom_polarlollipop(ggplot2::aes(length = reply, point_fill = solved),
#'                        size = list("Delivery/Delay" = 3), style_stat = list(point_fill = "max"))
#' p + geom_polarboxplot(ggplot2::aes(value = solved), base_radius = .3)
#' @export
geom_polarbar <- function(mapping = NULL, stat = NULL, base_radius = -1,
                          align_zero = TRUE, height = NULL, width = .8,
                          show = TRUE, fill = NULL, color = "white", linewidth = .35,
                          linetype = "solid", alpha = .85, ylim = NULL, ymin = NULL,
                          ymax = NULL, colour = NULL, col = NULL,
                          df = NULL, style_stat = list(),
                          value = NULL, zero_align = NULL,
                          zero_line = NULL, zero_color = "#B3B3B3",
                          zero_linewidth = .4, zero_linetype = "dashed",
                          zero_alpha = 1) {
  overlay_layer("polarbar", as.list(environment()), names(match.call()))
}

#' @rdname geom_polarbar
#' @export
geom_polarstackbar <- function(mapping = NULL, stat = NULL, base_radius = NULL,
                               height = NULL, width = .8,
                               show = TRUE, fill = NULL, color = "white", linewidth = .35,
                               linetype = "solid", alpha = .85, stack_fills = NULL,
                               ylim = NULL, ymin = NULL, ymax = NULL, colour = NULL, col = NULL,
                               df = NULL, style_stat = list(),
                               zero_line = NULL, zero_color = "#B3B3B3",
                               zero_linewidth = .4, zero_linetype = "dashed",
                               zero_alpha = 1) {
  overlay_layer("polarstackbar", as.list(environment()), names(match.call()))
}

#' @rdname geom_polarbar
#' @export
geom_polarlollipop <- function(mapping = NULL, stat = NULL, base_radius = -1,
                               align_zero = TRUE, height = NULL, width = .8,
                               show = TRUE, fill = NULL, color = "#283142", linewidth = .35,
                               linetype = "solid", alpha = .85, size = 1.6,
                               ylim = NULL, ymin = NULL, ymax = NULL, colour = NULL, col = NULL,
                               df = NULL, style_stat = list(),
                               value = NULL, length = NULL, zero_align = NULL,
                               point_color = NULL, point_fill = NULL,
                               point_alpha = NULL, point_stroke = NULL,
                               shape = "circle",
                               zero_line = NULL, zero_color = "#B3B3B3",
                               zero_linewidth = .4, zero_linetype = "dashed",
                               zero_alpha = 1) {
  overlay_layer("polarlollipop", as.list(environment()), names(match.call()))
}

#' @rdname geom_polarbar
#' @export
geom_polarboxplot <- function(mapping = NULL, base_radius = -1, stat = "boxplot",
                              align_zero = TRUE, height = NULL, width = .8,
                              show = TRUE, fill = NULL, color = "#283142", linewidth = .35,
                              linetype = "solid", alpha = .85, size = 1.6, coef = 1.5,
                              outliers = TRUE, ylim = NULL, ymin = NULL, ymax = NULL,
                              colour = NULL, col = NULL,
                              df = NULL, style_stat = list(),
                              zero_align = NULL,
                              zero_line = NULL, zero_color = "#B3B3B3",
                              zero_linewidth = .4, zero_linetype = "dashed",
                              zero_alpha = 1) {
  overlay_layer("polarboxplot", as.list(environment()), names(match.call()))
}

overlay_fields <- function(kind) {
  c("show", "width", "height", "fill", "color", "alpha", "linewidth", "linetype",
    switch(kind,
      flower = c("curvature", "bend", "tip"),
      polarlollipop = c("size", "shape", "point_color", "point_fill", "point_alpha", "point_stroke"),
      polarboxplot = c("size", "coef", "outliers")))
}

overlay_keys <- function(keys, kind) {
  keys <- sub("^polar_", "", keys)
  keys[keys %in% c("col", "colour")] <- "color"
  keys[keys == "point_colour"] <- "point_color"
  if (kind == "polarlollipop") keys[keys == "length"] <- "value"
  keys
}

box_fields <- c("ymin", "lower", "middle", "upper", "ymax")

overlay_layer <- function(kind, options, supplied) {
  aliases <- list(color = c("colour", "col"), value = "length", align_zero = "zero_align")
  for (key in names(aliases)) {
    keys <- c(key, aliases[[key]])
    used <- intersect(keys, supplied)
    if (length(used) > 1L) stop("Supply only one of ", paste(keys, collapse = ", "), ".", call. = FALSE)
    if (length(used)) options[key] <- options[used]
    options[aliases[[key]]] <- NULL
  }
  df <- options$df
  options$df <- NULL
  if (!is.null(df)) {
    tryCatch(check_data(df), error = function(e) {
      stop("Invalid `df` for geom_", kind, "(): ", conditionMessage(e), call. = FALSE)
    })
  }
  mapping <- options$mapping
  if (!is.null(mapping) && !inherits(mapping, "uneval") && !inherits(mapping, "ggplot2::mapping")) {
    stop("Create the layer mapping with ggplot2::aes().", call. = FALSE)
  }
  keys <- overlay_keys(names(mapping), kind)
  fields <- overlay_fields(kind)
  allowed <- c(fields, "value", "hierarchy", if (kind == "polarstackbar") c("stack", "metrics"),
               if (kind == "polarboxplot") box_fields)
  if (anyDuplicated(keys) || !all(keys %in% allowed)) {
    stop("For geom_", kind, "() map each of ", paste(allowed, collapse = ", "),
         " at most once in aes(). Check: ", paste(names(mapping), collapse = ", "), ".", call. = FALSE)
  }
  if ("hierarchy" %in% keys && is.null(df)) {
    stop("Local aes(hierarchy = ...) requires a layer `df`.", call. = FALSE)
  }
  if ("metrics" %in% keys && any(c("stack", "value") %in% keys)) {
    stop("Choose wide aes(metrics = ...) or long aes(stack = ..., value = ...).", call. = FALSE)
  }
  if (kind == "polarboxplot") {
    choice(options$stat, c("boxplot", "identity"), "stat")
    if (options$stat == "identity") {
      if (!all(box_fields %in% keys) || "value" %in% keys) {
        stop("For boxplot stat = 'identity', map only the five statistics ymin, lower, middle, ",
             "upper, ymax instead of value.", call. = FALSE)
      }
    } else if (any(box_fields %in% keys)) {
      stop("Use stat = 'identity' for five precomputed boxplot fields.", call. = FALSE)
    }
  }
  options$mapping <- NULL
  if (kind != "flower") options <- overlay_position(kind, options)
  stats <- options$style_stat
  options$style_stat <- NULL
  if (!is.list(stats) || is.data.frame(stats) || (length(stats) && is.null(names(stats)))) {
    stop("`style_stat` requires a named list of statistics for mapped styles.", call. = FALSE)
  }
  if (length(stats)) {
    names(stats) <- overlay_keys(names(stats), kind)
    if (anyDuplicated(names(stats)) || !all(names(stats) %in% intersect(fields, keys))) {
      stop("Each `style_stat` name must match a distinct style mapped in aes(). ",
           "Use `stat` for value or length.", call. = FALSE)
    }
    for (fn in stats) check_overlay_stat(fn)
  }

  # Keep a scalar fallback for each path omitted by a named list.
  lists <- list()
  defaults <- formals(get(paste0("geom_", kind), mode = "function"))
  for (key in intersect(c(fields, "value"), names(options))) {
    x <- options[[key]]
    if (!is.list(x) || is.null(x)) next
    if (!length(x) || is.data.frame(x) || !is.null(dim(x)) ||
        (!is.null(names(x)) && (anyNA(names(x)) || any(!nzchar(trimws(names(x)))) ||
                                anyDuplicated(names(x))))) {
      stop("Use a non-empty `", key, "` list in node order or with distinct path names.", call. = FALSE)
    }
    lists[[key]] <- lapply(x, function(item) {
      if (is.null(item)) stop("Missing list value for `", key, "`.", call. = FALSE)
      check_overlay_options(stats::setNames(list(item), key))[[key]]
    })
    options[key] <- list(defaults[[key]])
  }
  options <- check_overlay_options(options, kind)
  local <- if (length(keys)) stats::setNames(as.list(mapping), keys) else list()
  modifier("overlay", list(kind = kind, options = options, mapping = local, paths = list(),
                           df = df, lists = lists, style_stat = stats))
}

overlay_position <- function(kind, opts) {
  r <- opts$base_radius
  if (kind == "polarstackbar" && is.null(r)) {
    outer <- FALSE
  } else {
    if (!is_number(r) || (r > -1 && r < 0)) {
      stop("`base_radius` must be finite and either <= -1 or >= 0.", call. = FALSE)
    }
    outer <- r <= -1
    if (kind == "polarlollipop" && !outer) {
      stop("Lollipops require `base_radius` <= -1.", call. = FALSE)
    }
    if (kind == "polarstackbar" && r <= 0) {
      stop("Inner stacks require a positive `base_radius`.", call. = FALSE)
    }
    if (kind == "polarboxplot" && r == 0) {
      stop("Boxplots require `base_radius` > 0 or <= -1.", call. = FALSE)
    }
  }
  if (is.null(opts$zero_line)) opts$zero_line <- outer && (isTRUE(opts$align_zero) || r < -1)
  opts
}

check_overlay_stat <- function(stat) {
  if (identical(stat, "identity")) return(invisible(NULL))
  method <- tryCatch(axis_statistic(stat), error = function(e) {
    stop("Invalid overlay `stat`. Use 'identity', a function, p0 to p100, or ",
         paste(names(radar_stats), collapse = ", "), ".", call. = FALSE)
  })
  if (method$empty) {
    stop("Use `show = FALSE` to hide marks, or supply a numeric statistic.", call. = FALSE)
  }
}

check_overlay_options <- function(opts, kind = "") {
  for (key in intersect(names(opts), c("zero_line", "align_zero",
                                        "show", "allow_overlap", "outliers"))) {
    if (!is.null(dim(opts[[key]])) || !rlang::is_bool(opts[[key]])) {
      stop("`", key, "` must be TRUE or FALSE.", call. = FALSE)
    }
  }
  for (key in intersect(names(opts), c("width", "curvature", "tip", "bend", "alpha", "point_alpha", "zero_alpha"))) {
    x <- opts[[key]]
    if (key == "point_alpha" && is.null(x)) next
    strict <- key %in% c("width", "curvature")
    if (!is_number(x) || x < 0 || x > 1 || (strict && x == 0)) {
      stop("`", key, "` must be ", if (strict) "greater than 0 and at most 1." else
        "between 0 and 1.", call. = FALSE)
    }
  }
  for (key in intersect(names(opts), c("height", "size", "linewidth", "coef", "zero_linewidth", "point_stroke"))) {
    if (!is.null(opts[[key]]) || !key %in% c("height", "point_stroke")) {
      positive_scalar(opts[[key]], key, zero = !key %in% c("size", "height"))
    }
  }
  for (key in c("fill", "point_color", "point_fill")) {
    if (!is.null(opts[[key]])) validate_colors(opts[[key]], key, scalar = TRUE)
  }
  if ("shape" %in% names(opts)) choice(opts$shape, c("circle", "square", "diamond", "triangle"), "shape")
  if ("zero_color" %in% names(opts)) validate_colors(opts$zero_color, "zero_color", scalar = TRUE)
  if ("zero_linetype" %in% names(opts)) opts$zero_linetype <- check_line(opts$zero_linetype)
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
  if (!is.null(opts$stat) && kind != "polarboxplot") check_overlay_stat(opts$stat)
  if (!is.null(opts$value) && !is_number(opts$value)) {
    stop("Manual `value` must be one finite number.", call. = FALSE)
  }
  opts
}
