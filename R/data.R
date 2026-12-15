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
#'   one finite number per vector. NA reserves the centre. "echofalse" draws
#'   sectors from radius zero. Explicit groups support only "mean".
#' @param radius Root angular shares, "count" by record or "uniform" by root.
#' @param style "circle", "semicircle" or "fan". Open styles omit polygon fills
#'   and the closing segment.
#' @param fan_angle Fan span in degrees, greater than zero and at most 180.
#' @param hierarchy Character vector of distinct column names, from root to leaf.
#'   Missing or blank values below the root terminate a branch. Levels cannot be
#'   skipped. Use character, factor, logical or numeric identifiers.
#' @param radar_limits Optional finite, increasing numeric vector of length two.
#'   It must contain all plotted statistics (all raw values in the legacy layout).
#'   By default the corresponding range
#'   is expanded by 5 percent of its span at both ends. A constant value is
#'   expanded by `max(1, abs(value) * 0.05)` at each end.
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
                                fan_angle = 120) {
  compute_summary(data, metrics, group, hierarchy, radar_limits, group_order,
                  root_order, branch_order, stat, radius, style, fan_angle, list())
}

compute_summary <- function(data, metrics, group, hierarchy, radar_limits, group_order,
                            root_order, branch_order, stat, radius, style, fan_angle, rules) {
  radius <- match.arg(radius, c("count", "uniform"))
  style <- match.arg(style, c("circle", "semicircle", "fan"))
  positive_scalar(fan_angle, "fan_angle")
  if (fan_angle > 180) stop("Use a fan_angle of at most 180 degrees.", call. = FALSE)
  arc <- switch(style, circle = 2 * pi, semicircle = pi, fan = fan_angle * pi / 180)
  if (!is.data.frame(data) || !nrow(data)) {
    stop("`data` must be a non-empty data frame.", call. = FALSE)
  }
  if (anyNA(names(data)) || anyDuplicated(names(data)) || any(!nzchar(names(data)))) {
    stop("`data` must have unique, non-empty column names.", call. = FALSE)
  }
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
  if (calculate || length(metrics)) check_columns(metrics, "metrics", minimum = if (aligned) 1L else 3L)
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
    if (anyNA(groups) || any(!nzchar(groups))) {
      stop("Group column `", group, "` contains missing or blank identifiers.",
           call. = FALSE)
    }
  }
  categories <- lapply(hierarchy, function(field) identifiers(data[[field]], field))
  names(categories) <- hierarchy
  categories <- lapply(categories, function(x) { x[is.na(x)] <- ""; x })
  if (any(!nzchar(categories[[1L]]))) {
    stop("Root hierarchy column `", hierarchy[1L], "` must not be missing or blank.",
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
  if (!is.list(branch_order) || (length(branch_order) &&
      (is.null(names(branch_order)) || anyNA(names(branch_order)) ||
       any(!nzchar(names(branch_order))) || anyDuplicated(names(branch_order))))) {
    stop("`branch_order` must be a list with unique, non-empty parent node IDs as names.",
         call. = FALSE)
  }
  root_rows <- split(seq_len(nrow(data)), factor(categories[[1L]], levels = root_order))
  if (method$empty) {
    radar <- matrix(numeric(), 0L, length(root_order), dimnames = list(NULL, root_order))
    input_range <- numeric()
    if (is.null(radar_limits)) radar_limits <- c(0, 1)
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
  if (is.null(radar_limits)) {
    span <- input_range[2L] - input_range[1L]
    padding <- if (span == 0) max(1, abs(input_range[1L]) * 0.05) else span * 0.05
    radar_limits <- input_range + c(-padding, padding)
  }
  if (!is.numeric(radar_limits) || length(radar_limits) != 2L ||
      any(!is.finite(radar_limits)) || radar_limits[1L] >= radar_limits[2L] ||
      !is.finite(diff(radar_limits))) {
    stop("`radar_limits` must be two finite, increasing numbers with a finite span; ",
         "provide an explicit range if the automatic range overflows.", call. = FALSE)
  }
  if (any(input_range < radar_limits[1L] | input_range > radar_limits[2L])) {
    if (aligned) {
      index <- which(radar < radar_limits[1L] | radar > radar_limits[2L], arr.ind = TRUE)[1L, ]
      stop("Statistic for metric `", group_order[index[1L]], "`, root `",
           root_order[index[2L]], "` is outside `radar_limits`.", call. = FALSE)
    }
    for (metric in metrics) {
      bad <- which(data[[metric]] < radar_limits[1L] | data[[metric]] > radar_limits[2L])
      if (length(bad)) {
        stop("Metric `", metric, "` is outside `radar_limits` at rows: ",
             paste(utils::head(bad, 8L), collapse = ", "), ".", call. = FALSE)
      }
    }
  }
  # This collector belongs only to this call; recursion never writes to a caller
  # environment or the user's workspace.
  collector <- new.env(parent = emptyenv())
  collector$nodes <- list()
  collector$used_orders <- character()
  root_counts <- lengths(root_rows)
  weights <- root_counts
  if (radius == "uniform") weights[] <- 1
  widths <- unname(arc_widths(weights, arc, rules$width[["ROOT"]]))
  edges <- c(0, cumsum(widths)) - (if (style == "circle") widths[1L] else arc) / 2
  add_node <- function(rows, level, path, parent_id, root_id, parent_count,
                       root_count, a, b) {
    id <- path_id(path)
    if (level == 1L) root_id <- id
    count <- length(rows)
    node <- data.frame(id = id, parent_id = parent_id, root_id = root_id,
                       level = level, label = utils::tail(path, 1L), root = path[1L],
                       count = count, parent_count = parent_count,
                       root_count = root_count, total_count = nrow(data),
                       parent_proportion = count / parent_count,
                       root_proportion = count / root_count,
                       global_proportion = count / nrow(data), start = a, end = b,
                       stringsAsFactors = FALSE)
    node$path <- list(path)
    collector$nodes[[length(collector$nodes) + 1L]] <- node
    if (level == length(hierarchy)) return(invisible(NULL))
    next_labels <- categories[[level + 1L]][rows]
    children <- unique(next_labels[nzchar(next_labels)])
    preferred <- branch_order[[id]]
    if (!is.null(preferred)) {
      children <- check_order(preferred, children, paste0("branch_order[['", id, "']]"))
      collector$used_orders <- c(collector$used_orders, id)
    }
    # Terminal records have a real share of the parent, but no painted child.
    cursor <- a + (b - a) * sum(!nzchar(next_labels)) / count
    if (!length(children)) return(invisible(NULL))
    children <- sibling_order(children, rules$order[[id]])
    by_child <- split(rows, factor(next_labels, levels = children))
    widths <- arc_widths(lengths(by_child), b - cursor, rules$width[[id]])
    for (child in children) {
      child_end <- cursor + widths[[child]]
      add_node(by_child[[child]], level + 1L, c(path, child), id, root_id, count,
               root_count, cursor, child_end)
      cursor <- child_end
    }
    invisible(NULL)
  }
  for (i in seq_along(root_order)) {
    add_node(root_rows[[i]], 1L, root_order[i],
             NA_character_, NA_character_, nrow(data), root_counts[i],
             edges[i], edges[i + 1L])
  }
  unknown_orders <- setdiff(names(branch_order), collector$used_orders)
  if (length(unknown_orders)) {
    stop("`branch_order` refers to unknown or terminal parent IDs: ",
         paste(unknown_orders, collapse = ", "), ".", call. = FALSE)
  }
  nodes <- do.call(rbind, collector$nodes)
  rownames(nodes) <- NULL
  paths <- union(names(rules$order), names(rules$width))
  if (length(setdiff(paths, c("ROOT", nodes$parent_id)))) {
    stop("Unknown or terminal parent path for order or width.", call. = FALSE)
  }
  roots <- nodes[nodes$level == 1L, ]
  angles <- if (aligned) {
    (roots$start + roots$end) / 2
  } else {
    step <- arc / length(metrics)
    step * (seq_along(metrics) - 1L) + if (style == "circle") 0 else (step - arc) / 2
  }
  structure(list(radar = radar, nodes = nodes, radar_limits = unname(radar_limits),
                 style = style, radius = radius, span = arc,
                 layout = if (aligned) "root" else "group", stat = method$name,
                 angles = stats::setNames(angles, colnames(radar)),
                 metrics = metrics, hierarchy = hierarchy, group_order = group_order,
                 root_order = root_order, n = nrow(data)), class = "radar_sunburst_data")
}

check_columns <- function(x, name, minimum, maximum = Inf) {
  if (!is.character(x) || length(x) < minimum || length(x) > maximum ||
      anyNA(x) || any(!nzchar(x)) || anyDuplicated(x)) {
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
  trimws(enc2utf8(as.character(x)))
}

check_order <- function(order, observed, name) {
  if (is.null(order)) return(observed)
  if (!is.character(order) || anyNA(order) || anyDuplicated(order) ||
      !setequal(order, observed) || length(order) != length(observed)) {
    stop("`", name, "` must contain every observed identifier exactly once.", call. = FALSE)
  }
  order
}

path_id <- function(path) {
  components <- vapply(path, function(x) {
    paste(sprintf("%02x", as.integer(charToRaw(enc2utf8(x)))), collapse = "")
  }, character(1L))
  paste(components, collapse = ".")
}
