#' Summarise records for a radar-sunburst chart
#'
#' With no group, each root of the counted hierarchy supplies one radar axis.
#' Each metric column supplies a series. Records ending early still count.
#' An explicit group selects the legacy mean-by-group layout.
#'
#' @param data A non-empty data frame. Each row counts once.
#' @param metrics Distinct numeric column names. Supply one or more series
#'   for the root-axis layout, or at least three axes for the legacy layout.
#'   Use complete finite values. Omit metrics for an empty centre.
#' @param group Leave NULL for root axes (at least three observed roots).
#'   A single column name selects the legacy layout with evenly spaced metric
#'   axes and one profile per observed group. Missing or blank groups are invalid.
#' @param stat One of mean, median, mode (first tie), min, max, sum, first,
#'   last (input order), n, n_distinct, var, sd, se, cv (sd / absolute mean),
#'   mad, iqr, range (max minus min), rms, trimmed_mean (10 percent per tail),
#'   geometric_mean, harmonic_mean, q1, q3, p0 to p100, or a function returning
#'   one finite number per vector. NA reserves the centre. "echofalse" hides
#'   the radar and defaults to sectors starting at radius zero. Use
#'   `inner_radius` in [geom_radsun()] to reserve a different radius.
#'   Explicit groups support only "mean".
#' @param radius Root angular shares, "count" by record or "uniform" by root.
#' @param style "circle", "semicircle" or "fan". Open styles omit polygon fills
#'   and the closing segment.
#' @param fandegree Opening of a fan in degrees, strictly between 0 and 360.
#'   The default is 120. Other styles have fixed spans.
#' @param fan_angle Original fan argument (above 0 and at most 180). Supply
#'   only one of fandegree and fan_angle.
#' @param rotation Clockwise degrees from the default position. Negative values
#'   rotate counterclockwise. A turn of 360 degrees restores the same layout.
#' @param hierarchy Character vector of distinct column names, from root to leaf.
#'   Missing or blank values below the root terminate a branch. Levels cannot be
#'   skipped. Use character, factor, logical or numeric identifiers.
#' @param radar_limits Optional finite, increasing numeric vector of length two.
#'   It must contain all plotted statistics (all raw values in the legacy layout).
#'   By default the corresponding range
#'   is expanded by 5 percent of its span at both ends. A constant value is
#'   expanded by `max(1, abs(value) * 0.05)` at each end.
#' @param ylim,ymin,ymax Set the radar scale in data units. Supply `ylim` as
#'   an alternative to `radar_limits`, or specify `ymin` and/or `ymax` to
#'   replace individual automatic bounds. Use only one of these forms.
#'   Additional polar layers have their own limits.
#' @param group_order,root_order Optional character vectors containing each
#'   observed series (legacy group) or root exactly once. Series follow metrics order.
#'   Roots and legacy groups follow first appearance in `data`.
#' @param branch_order A named list of character vectors setting child order.
#'   Names are parent node IDs (see the returned `nodes$id`). Every supplied
#'   order must contain all observed non-empty children of that parent exactly
#'   once. Terminated records always reserve the first, unpainted child interval.
#'
#' @returns A list of class `radar_sunburst_data` with `radar` (a series-by-root or legacy group-by-metric
#'   matrix), `nodes` (a data frame), `radar_limits`, `metrics`, `group_order`,
#'   `root_order`, and `n`. The `layout`, `stat`, `hierarchy` and
#'   named `angles` (radians clockwise from the top) describe the chart.
#'   `rotation` is in degrees modulo 360 and `span` is in radians.
#'   Node columns are `id`, `parent_id`, `root_id`, `level`,
#'   `label`, `path` (a list of complete character paths), `root`, `count`,
#'   `parent_count`, `root_count`, `total_count`, `parent_proportion`,
#'   `root_proportion`, `global_proportion`, `start`, and `end` (radians clockwise
#'   from the top). Proportions lie between zero and one. A root's parent is the entire table.
#'   IDs encode UTF-8 path components without relying on a slash delimiter.
#'   No files or user-session settings are changed.
#' @export
#' @examples
#' scores <- data.frame(subject = c("Art", "Art", "PE", "Music"),
#'                      A = c(70, 90, 60, 75), B = c(80, 60, 70, 95))
#' radar_sunburst_data(scores, c("A", "B"), hierarchy = "subject")$radar
#' d <- data.frame(group = c("A", "A", "B"), category = c("X", "Y", "X"),
#'                 a = c(2, 4, 6), b = c(3, 5, 7), c = c(4, 6, 8))
#' s <- radar_sunburst_data(d, c("a", "b", "c"), "group", "category")
#' s$radar
#' s$nodes[, c("label", "count", "global_proportion")]
radar_sunburst_data <- function(data, metrics = NULL, group = NULL, hierarchy,
                                radar_limits = NULL, group_order = NULL,
                                root_order = NULL, branch_order = list(),
                                stat = "mean", radius = "count", style = "circle",
                                fan_angle = 120, fandegree = NULL, rotation = 0,
                                ylim = NULL, ymin = NULL, ymax = NULL) {
  if (!missing(fan_angle) && !is.null(fandegree)) stop("Use only one of fandegree and fan_angle.")
  compute_summary(data, metrics, group, hierarchy, radar_limits, group_order,
                  root_order, branch_order, stat, radius, style, fan_angle, fandegree, rotation,
                  rules = list(), ylim = ylim, ymin = ymin, ymax = ymax)
}

compute_summary <- function(data, metrics, group, hierarchy, radar_limits, group_order,
                            root_order, branch_order, stat, radius, style, fan_angle,
                            fandegree, rotation, rules, channels = list(),
                            ylim = NULL, ymin = NULL, ymax = NULL) {
  radius <- choice(radius, c("count", "uniform"), "radius")
  style <- choice(style, c("circle", "semicircle", "fan"), "style")
  positive_scalar(fan_angle, "fan_angle")
  if (fan_angle > 180) stop("Use a fan_angle of at most 180 degrees.", call. = FALSE)
  if (!is.null(fandegree)) {
    positive_scalar(fandegree, "fandegree")
    if (fandegree >= 360) stop("Use fandegree below 360, or style = 'circle'.", call. = FALSE)
    fan_angle <- fandegree
  }
  if (!is_number(rotation)) stop("Use one finite rotation in degrees.", call. = FALSE)
  rotation <- rotation %% 360
  offset <- rotation * pi / 180
  arc <- switch(style, circle = 2 * pi, semicircle = pi, fan = fan_angle * pi / 180)
  check_data(data)
  aligned <- is.null(group)
  method <- axis_statistic(stat)
  if (!aligned && (method$name != "mean" || !is.null(rules$radar))) {
    stop("Omit `group` to use a statistic other than 'mean' or manual values.", call. = FALSE)
  }
  if (!is.null(rules$radar) && method$name != "echofalse") {
    method <- list(name = if (is.null(rules$radar$fun)) "manual" else "algorithm",
                   fun = rules$radar$fun, empty = FALSE)
  }
  calculate <- !method$empty && method$name != "manual"
  if (calculate || !is.null(metrics)) check_columns(metrics, "metrics", minimum = if (aligned) 1L else 3L)
  if (!aligned) check_columns(group, "group", minimum = 1L, maximum = 1L)
  check_columns(hierarchy, "hierarchy", minimum = 1L)
  if (aligned && length(intersect(metrics, hierarchy))) {
    stop("`metrics` and `hierarchy` must use separate columns.", call. = FALSE)
  }
  needed <- c(if (calculate) metrics, group, hierarchy)
  missing <- setdiff(needed, names(data))
  if (length(missing)) {
    stop("`data` is missing columns: ", paste(missing, collapse = ", "), ".",
         call. = FALSE)
  }
  if (calculate) check_metrics(data, metrics)
  if (!aligned) {
    groups <- identifiers(data[[group]], group)
    bad <- is.na(groups) | !nzchar(groups)
    if (any(bad)) {
      stop("Group column `", group, "` contains missing or blank identifiers at rows: ", invalid_rows(bad),
           call. = FALSE)
    }
  }
  categories <- lapply(hierarchy, function(field) identifiers(data[[field]], field))
  names(categories) <- hierarchy
  categories <- lapply(categories, function(x) { x[is.na(x)] <- ""; x })
  bad <- !nzchar(categories[[1L]])
  if (any(bad)) {
    stop("Root hierarchy column `", hierarchy[1L], "` must not be missing or blank at rows: ", invalid_rows(bad),
         call. = FALSE)
  }
  if (length(hierarchy) > 1L) {
    for (i in seq_len(length(hierarchy) - 1L)) {
      bad <- which(!nzchar(categories[[i]]) & nzchar(categories[[i + 1L]]))
      if (length(bad)) {
        stop("Hierarchy skips a level between `", hierarchy[i], "` and `",
             hierarchy[i + 1L], "` at rows: ", paste(utils::head(bad, 8L), collapse = ", "),
             ".", call. = FALSE)
      }
    }
  }
  group_order <- check_order(group_order, if (aligned) metrics else unique(groups), "group_order")
  root_order <- check_order(root_order, unique(categories[[1L]]), "root_order")
  root_order <- sibling_order(root_order, rules$order[["ROOT"]])
  if (!is.list(branch_order) || is.data.frame(branch_order) || (length(branch_order) &&
      (any(!vapply(branch_order, is.character, logical(1L))) || is.null(names(branch_order)) || anyNA(names(branch_order)) ||
       any(!nzchar(names(branch_order))) || anyDuplicated(names(branch_order))))) {
    stop("`branch_order` must be a list with unique, non-empty parent node IDs as names.",
         call. = FALSE)
  }
  root_rows <- split(seq_len(nrow(data)), factor(categories[[1L]], levels = root_order))
  if (method$empty) {
    radar <- matrix(numeric(), 0L, length(root_order), dimnames = list(NULL, root_order))
    input_range <- numeric()
  } else if (aligned) {
    if (length(root_order) < 3L && style == "circle") {
      stop("Root axes need at least 3 distinct observed root categories.", call. = FALSE)
    }
    if (length(root_order) < 2L) stop("Open profiles need at least two roots.", call. = FALSE)
    if (calculate) {
      radar <- axis_values(data, group_order, root_rows, method)
    } else {
      radar <- manual_matrix(rules$radar$values, root_order, group_order, hierarchy[1L])
      if (is.null(metrics)) metrics <- group_order <- rownames(radar)
    }
    input_range <- range(radar)
  } else {
    radar <- t(vapply(group_order, function(g) {
      vapply(data[groups == g, metrics, drop = FALSE], mean, numeric(1L))
    }, numeric(length(metrics))))
    dimnames(radar) <- list(group_order, metrics)
    input_range <- range(unlist(data[metrics], use.names = FALSE))
  }
  bounds <- !is.null(ymin) || !is.null(ymax)
  if (!is.null(radar_limits) && (!is.null(ylim) || bounds)) {
    stop("Use only one of `radar_limits`, `ylim` or individual `ymin` and `ymax`.",
         call. = FALSE)
  }
  field <- if (!is.null(ylim)) "ylim" else if (bounds) "ymin/ymax" else "radar_limits"
  if (is.null(ylim)) ylim <- radar_limits
  # Report offending metrics and roots or row numbers below.
  radar_limits <- radial_limits(input_range, ylim, ymin, ymax, field = field, check_values = FALSE)
  if (any(input_range < radar_limits[1L] | input_range > radar_limits[2L])) {
    if (aligned) {
      index <- which(radar < radar_limits[1L] | radar > radar_limits[2L], arr.ind = TRUE)[1L, ]
      stop("Statistic for metric `", group_order[index[1L]], "`, root `",
           root_order[index[2L]], "` is outside `", field, "`.", call. = FALSE)
    }
    for (metric in metrics) {
      bad <- which(data[[metric]] < radar_limits[1L] | data[[metric]] > radar_limits[2L])
      if (length(bad)) {
        stop("Metric `", metric, "` is outside `", field, "` at rows: ",
             paste(utils::head(bad, 8L), collapse = ", "), ".", call. = FALSE)
      }
    }
  }
  nodes <- layout_nodes(categories, root_order, branch_order, radius, style, arc, rules, channels)
  if (offset != 0) {
    nodes$start <- nodes$start + offset
    nodes$end <- nodes$end + offset
    if (any(nodes$end <= nodes$start)) stop("Sector too narrow after rotation.", call. = FALSE)
  }
  roots <- nodes[nodes$level == 1L, ]
  angles <- if (aligned) {
    (roots$start + roots$end) / 2
  } else {
    step <- arc / length(metrics)
    offset + step * (seq_along(metrics) - 1L) + if (style == "circle") 0 else (step - arc) / 2
  }
  structure(list(radar = radar, nodes = nodes, radar_limits = unname(radar_limits),
                 style = style, radius = radius, span = arc, rotation = rotation,
                 layout = if (aligned) "root" else "group", stat = method$name,
                 angles = stats::setNames(angles, colnames(radar)),
                 metrics = metrics, hierarchy = hierarchy, group_order = group_order,
                 root_order = root_order, n = nrow(data)), class = "radar_sunburst_data")
}

# Radar defaults include padding. Polar layers anchor their automatic range
# at zero. An explicit bound always takes precedence over that default.
radial_limits <- function(values, ylim = NULL, ymin = NULL, ymax = NULL,
                          include_zero = FALSE, field = "ylim", check_values = TRUE) {
  if (!is.null(ylim) && (!is.null(ymin) || !is.null(ymax))) {
    stop("Use `ylim` or individual `ymin` and `ymax`, not both.", call. = FALSE)
  }
  if (!is.null(ymin) && !is_number(ymin)) stop("`ymin` must be one finite number.", call. = FALSE)
  if (!is.null(ymax) && !is_number(ymax)) stop("`ymax` must be one finite number.", call. = FALSE)
  if (any(!is.finite(values))) stop("Radial values must be finite.", call. = FALSE)
  if (is.null(ylim)) {
    if (!is.null(ymin) || !is.null(ymax)) field <- "ymin/ymax"
    if (!length(values)) {
      ylim <- c(if (is.null(ymax)) 0 else min(0, ymax - 1),
                if (is.null(ymin)) 1 else max(1, ymin + 1))
    } else if (include_zero) {
      ylim <- range(0, values)
      if (ylim[1L] == ylim[2L]) ylim[2L] <- 1
      if (is.null(ymax) && !is.null(ymin) && ymin == ylim[2L]) ylim[2L] <- ymin + 1
      if (is.null(ymin) && !is.null(ymax) && ymax == ylim[1L]) ylim[1L] <- ymax - 1
    } else {
      limits <- as.numeric(range(values))
      span <- diff(limits)
      padding <- if (span == 0) max(1, abs(limits[1L]) * 0.05) else span * 0.05
      ylim <- limits + c(-padding, padding)
    }
    if (!is.null(ymin)) ylim[1L] <- ymin
    if (!is.null(ymax)) ylim[2L] <- ymax
  }
  if (!is.numeric(ylim) || !is.null(dim(ylim)) || length(ylim) != 2L ||
      any(!is.finite(ylim)) || ylim[1L] >= ylim[2L] || !is.finite(diff(as.numeric(ylim)))) {
    stop("`", field, "` must be two finite, increasing numbers with a finite span. ",
         "Provide an explicit range if the automatic range overflows.", call. = FALSE)
  }
  if (check_values && any(values < ylim[1L] | values > ylim[2L])) {
    stop("A plotted value is outside `", field, "`. Choose limits containing all values.",
         call. = FALSE)
  }
  as.numeric(ylim)
}

check_columns <- function(x, name, minimum, maximum = Inf) {
  if (!is.character(x) || !is.null(dim(x)) || length(x) < minimum || length(x) > maximum ||
      anyNA(x) || any(!nzchar(trimws(x))) || anyDuplicated(x)) {
    stop("`", name, "` must contain ", if (minimum == maximum) minimum else
      paste0("at least ", minimum), " distinct, non-empty column name(s).", call. = FALSE)
  }
}

identifiers <- function(x, field) {
  if (!(is.character(x) || is.factor(x) || is.numeric(x) || is.logical(x)) ||
      !is.null(dim(x)) || is.complex(x)) {
    stop("Identifier column `", field, "` must be character, factor, numeric or logical.",
         call. = FALSE)
  }
  if (is.numeric(x) && any(is.infinite(x))) {
    stop("Identifier column `", field, "` contains infinite values.", call. = FALSE)
  }
  missing <- is.na(x)
  x <- trimws(enc2utf8(as.character(x)))
  x[missing] <- NA_character_
  x
}

check_order <- function(order, observed, name) {
  if (is.null(order)) return(observed)
  if (!is.character(order) || !is.null(dim(order)) || anyNA(order) || anyDuplicated(order) ||
      !setequal(order, observed) || length(order) != length(observed)) {
    stop("`", name, "` must contain every observed identifier exactly once.", call. = FALSE)
  }
  order
}

hex_label <- function(x) paste(as.character(charToRaw(enc2utf8(x))), collapse = "")

path_id <- function(path) paste(vapply(path, hex_label, ""), collapse = ".")
