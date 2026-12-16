#' Override radar values or recalculate the statistic
#'
#' Add to a plot after [geom_radsun()]. The last radar override wins.
#' With stat = NA the centre stays empty until a rule is added. With
#' stat = "echofalse" both overrides have no effect.
#' @param values A numeric vector named by root for one series, a named list
#'   of such vectors for several series, or a data frame with one row per
#'   root, the original root field and numeric series columns.
#' @param fun Function taking the numeric vector as its first argument.
#'   Optional named arguments data (rows in this root), root and metric
#'   receive context. Must return one finite number.
#' @returns An addable plot modifier.
#' @concept radarsunburst
#' @examples
#' d <- data.frame(key = c("A","B","C"), x = 1:3)
#' p <- radar_sunburst(d, "x", hierarchy = "key")
#' p + scale_radar_manual(c(C = 2, A = 4, B = 1))
#' p + algorithm_radar_manual(function(x) max(x) * 2)
#' @export
scale_radar_manual <- function(values) modifier("radar", list(values = values))

#' @rdname scale_radar_manual
#' @export
algorithm_radar_manual <- function(fun) {
  if (!is.function(fun)) stop("`fun` must be a function.", call. = FALSE)
  modifier("radar", list(fun = fun))
}

modifier <- function(type, value, path = character()) {
  if (!is.character(path) || !is.null(dim(path)) || anyNA(path) || any(!nzchar(trimws(path)))) {
    stop("Use a character `path` without missing or blank names.", call. = FALSE)
  }
  if (type == "order" && (!is.character(value) || !is.null(dim(value)) ||
      !length(value) || anyNA(value) || any(!nzchar(trimws(value))) || anyDuplicated(value))) {
    stop("Use a non-empty order of distinct observed siblings.", call. = FALSE)
  }
  structure(list(type = type, value = value, path = unname(path)), class = "radsun_rule")
}

#' Set angular widths and order at a specific branch
#'
#' Root helpers address the first ring. Layer 1 addresses children of a
#' root, layer 2 addresses grandchildren. The unnumbered layer helpers
#' accept any non-empty depth. Unspecified siblings retain relative order.
#' @param values Positive finite widths named by child. Degree values are
#'   absolute angles. Unspecified children divide the remainder by their
#'   original shares. When all are specified their sum must match the
#'   available angle. In radius mode the values are relative weights,
#'   with weight one for omitted siblings. Terminal gaps are preserved.
#' @param unit Either "degree" (default) or "radius".
#' @param path Character vector identifying the parent from the root.
#' @param order Distinct sibling names, in desired order. Remaining names follow.
#' @returns An addable plot modifier.
#' @concept radarsunburst
#' @examples
#' d <- data.frame(key = c("A","A","B","C"), part = letters[1:4], x = 1:4)
#' p <- radar_sunburst(d, "x", hierarchy = c("key","part"))
#' p + order_root_manual(c("B","A")) + radius_root_manual(c(A = 150))
#' p + radius_layer_manual("A", c(a = 2, b = 1), unit = "radius")
#' @export
radius_root_manual <- function(values, unit = "degree") {
  modifier("width", list(values = values, unit = choice(unit, c("degree", "radius"), "unit")))
}

#' @rdname radius_root_manual
#' @export
radius_layer_manual <- function(path, values, unit = "degree") {
  if (!length(path)) stop("Supply a parent path.", call. = FALSE)
  modifier("width", radius_root_manual(values, unit)$value, path)
}

#' @rdname radius_root_manual
#' @export
order_root_manual <- function(order) modifier("order", order)

#' @rdname radius_root_manual
#' @export
order_layer_manual <- function(path, order) {
  if (!length(path)) stop("Supply a parent path.", call. = FALSE)
  modifier("order", order, path)
}

layer_path <- function(path, n) {
  if (length(path) != n) stop("Expected ", n, " names in `path`.", call. = FALSE)
  path
}

#' @rdname radius_root_manual
#' @export
radius_layer1_manual <- function(path, values, unit = "degree") {
  radius_layer_manual(layer_path(path, 1L), values, unit)
}

#' @rdname radius_root_manual
#' @export
radius_layer2_manual <- function(path, values, unit = "degree") {
  radius_layer_manual(layer_path(path, 2L), values, unit)
}

#' @rdname radius_root_manual
#' @export
order_layer1_manual <- function(path, order) order_layer_manual(layer_path(path, 1L), order)

#' @rdname radius_root_manual
#' @export
order_layer2_manual <- function(path, order) order_layer_manual(layer_path(path, 2L), order)

sibling_order <- function(labels, order) {
  if (is.null(order)) return(labels)
  if (!all(order %in% labels)) {
    stop("`order` must list distinct observed siblings. Unknown: ",
         paste(setdiff(order, labels), collapse = ", "), ".", call. = FALSE)
  }
  c(order, setdiff(labels, order))
}

arc_widths <- function(weights, span, rule) {
  if (is.null(rule)) return(span * weights / sum(weights))
  v <- rule$values
  if (!is.numeric(v) || !is.null(dim(v)) || !length(v) || is.null(names(v)) || anyDuplicated(names(v)) ||
      !all(names(v) %in% names(weights)) || any(!is.finite(v)) || any(v <= 0)) {
    stop("Supply positive finite widths named by distinct siblings.", call. = FALSE)
  }
  if (rule$unit == "radius") {
    weights[] <- 1
    weights[names(v)] <- v
    return(span * (weights / max(weights)) / sum(weights / max(weights)))
  }
  missing <- setdiff(names(weights), names(v))
  widths <- v * (pi / 180)
  left <- span - sum(widths)
  if (if (length(missing)) left <= 0 else abs(left) > span * 1e-10) {
    stop("Degree values must fit the available arc of ", signif(span * 180 / pi, 8),
         " degrees.", call. = FALSE)
  }
  if (length(missing)) widths[missing] <- left * weights[missing] / sum(weights[missing])
  widths[names(weights)]
}
