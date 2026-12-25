#' Change petals and polar marks globally or by complete path
#'
#' Each modifier updates the most recent layer of its kind. Only the supplied
#' fields change. For styles, path overrides take precedence over global
#' manual fields, then lists, mapped columns and scalar defaults. The flower
#' aliases accept the same arguments, so shape and paint can change together.
#' By default [geom_flower()] uses only exposed arcs. To change a petal on
#' a parent fully covered by its children, set `allow_overlap = TRUE` on
#' the layer and include the parent's level.
#'
#' @param ... Named fields. Omit path to change defaults. For one path use
#'   `path = c("root", "child")`. For several paths use matching suffixes
#'   (`path1`, `fill1`, `path2`, `alpha2`). Unnumbered defaults can be mixed
#'   with numbered paths. All geoms accept show, width, height, fill (fil),
#'   color (colour, col), alpha, linewidth and linetype. Flowers also accept
#'   curvature, bend and tip. Use size for lollipops and boxes, coef and
#'   outliers for boxes. Lollipops also accept length (value), shape,
#'   point_color, point_fill, point_alpha and point_stroke. Set stat for any layer except boxes, or value for
#'   single measurements (petals, bars, lollipops). A fixed value takes
#'   priority over stat. Apply layer-wide positioning, limits and stack
#'   palettes on the geom. Only selected levels and positions are affected.
#' @param fun Statistic function as in [geom_flower()]. It receives the
#'   numeric vector and optionally data, path, root and metric.
#' @param values Finite numeric vector named by root. Only named roots are
#'   updated. Use `flower_manual(path = ..., value = ...)` for deeper rings.
#' @returns A plot modifier. The target layer must already be on the plot.
#' @examples
#' p <- radar_sunburst(radar_tickets, "reply", hierarchy = "category", stat = NA)
#' p + geom_flower(show = FALSE) +
#'   flower_manual(path1 = "Billing", show1 = TRUE, tip1 = .3,
#'                 path2 = "Delivery", show2 = TRUE, fill2 = "coral") +
#'   algorithm_flower_manual(function(x, path) max(x))
#' p + geom_polarbar() + polarbar_manual(alpha = .7, path1 = "Billing", value1 = 50)
#' p + geom_flower() + scale_flower_manual(c(Billing = 75, Delivery = 90))
#' @export
flower_manual <- function(...) overlay_manual("flower", list(...))

#' @rdname flower_manual
#' @export
flower_fill_manual <- flower_manual

#' @rdname flower_manual
#' @export
flower_color_manual <- flower_manual

#' @rdname flower_manual
#' @export
flower_shape_manual <- flower_manual

#' @rdname flower_manual
#' @export
scale_flower_manual <- function(values) {
  roots <- names(values)
  if (!is.numeric(values) || !is.null(dim(values)) || !length(values) ||
      any(!is.finite(values)) || is.null(roots) || anyNA(roots) ||
      any(!nzchar(trimws(roots))) || anyDuplicated(roots)) {
    stop("Supply finite flower values named by distinct roots.", call. = FALSE)
  }
  updates <- lapply(seq_along(values), function(i) {
    list(path = roots[i], fields = list(value = values[[i]]))
  })
  modifier("overlay_manual", list(kind = "flower", updates = updates))
}

#' @rdname flower_manual
#' @export
algorithm_flower_manual <- function(fun) {
  if (!is.function(fun)) stop("`fun` must be a function.", call. = FALSE)
  flower_manual(stat = fun)
}

#' @rdname flower_manual
#' @export
polarbar_manual <- function(...) overlay_manual("polarbar", list(...))

#' @rdname flower_manual
#' @export
polarstackbar_manual <- function(...) overlay_manual("polarstackbar", list(...))

#' @rdname flower_manual
#' @export
polarlollipop_manual <- function(...) overlay_manual("polarlollipop", list(...))

#' @rdname flower_manual
#' @export
polarboxplot_manual <- function(...) overlay_manual("polarboxplot", list(...))

overlay_manual <- function(kind, dots) {
  keys <- names(dots)
  if (!length(keys) || any(!nzchar(keys))) {
    stop("Supply named style or path arguments to ", kind, "_manual().", call. = FALSE)
  }
  allowed <- c(overlay_fields(kind), if (kind != "polarboxplot") "stat",
               if (!kind %in% c("polarboxplot", "polarstackbar")) "value")
  fields <- sub("[0-9]+$", "", keys)
  suffix <- substring(keys, nchar(fields) + 1L)
  fields <- overlay_keys(fields, kind)
  fields[fields == "fil"] <- "fill"
  updates <- list()
  for (key in unique(suffix)) {
    idx <- which(suffix == key)
    item <- stats::setNames(dots[idx], fields[idx])
    path <- item[["path"]]
    if (anyDuplicated(names(item)) || !all(names(item) %in% c("path", allowed)) ||
        !any(names(item) %in% allowed) || any(vapply(item, is.null, logical(1L))) ||
        ((nzchar(key) || !is.null(path)) &&
         (!is.character(path) || !length(path) || !is.null(dim(path)) ||
          anyNA(path) || any(!nzchar(trimws(path)))))) {
      stop("Check ", paste(keys[idx], collapse = ", "), " for ", kind,
           ". Each suffix needs a complete path and distinct attributes from: ",
           paste(allowed, collapse = ", "), ".", call. = FALSE)
    }
    item$path <- NULL
    updates[[length(updates) + 1L]] <- list(path = path, fields = check_overlay_options(item))
  }
  modifier("overlay_manual", list(kind = kind, updates = updates))
}

update_overlays <- function(layers, rule, nodes) {
  if (rule$type == "overlay") return(c(layers, list(rule$value)))
  kind <- rule$value$kind
  idx <- which(vapply(layers, function(x) x$kind == kind, logical(1L)))
  if (!length(idx)) stop("Add geom_", kind, "() before ", kind, "_manual().", call. = FALSE)
  i <- max(idx)
  for (update in rule$value$updates) {
    if (is.null(update$path)) {
      keys <- names(update$fields)
      layers[[i]]$options[keys] <- update$fields
      layers[[i]]$lists[keys] <- NULL
      styles <- intersect(keys, overlay_fields(kind))
      layers[[i]]$mapping[styles] <- NULL
      layers[[i]]$style_stat[styles] <- NULL
    } else {
      id <- path_id(update$path)
      if (!id %in% nodes$id) {
        stop("Unknown ", kind, " path: ", paste(update$path, collapse = " / "),
             ". Use the complete path from the root.", call. = FALSE)
      }
      layers[[i]]$paths[[id]][names(update$fields)] <- update$fields
    }
  }
  layers
}
