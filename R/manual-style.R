#' Style individual sunburst sectors by full path
#'
#' @param ... Named arguments grouped by matching numeric suffix, e.g.
#'   path1, color1, margin1, path2, colour2. Any number of paths may be
#'   supplied. A single path needs no suffix. Border options are color
#'   (colour, col), linewidth, linetype, margin. Fill takes fill (fil).
#'   All text helpers accept label (text), size (fontsize), family (font),
#'   fontface (face), angle, color, hjust, vjust, alpha and lineheight.
#'   Use an empty label to hide it. Unspecified attributes are retained.
#' @param margin Optional global border preset. Codes 0 to 6 correspond to
#'   none, all, bottom (inner arc), outer, horizontal (both arcs),
#'   internal (inner arcs except at the root), vertical (radial sides).
#'   An empty string keeps the existing preset. A shared edge can also
#'   be drawn by its neighbour.
#' @returns An addable plot modifier.
#' @examples
#' d <- data.frame(key = c("A","B","C"), part = letters[1:3], x = 1:3)
#' p <- radar_sunburst(d, "x", hierarchy = c("key","part"))
#' p + sunburst_color_manual(margin = "none", path1 = "A", col1 = "red", margin1 = 1) +
#'   sunburst_fill_manual(path = c("A","a"), fil = "navy") +
#'   sunburst_text_manual(path = "A", label = "Art", face = "italic", size = 3)
#' @export
sunburst_color_manual <- function(..., margin = "") {
  node_rule("border", list(...), margin)
}

#' @rdname sunburst_color_manual
#' @export
sunburst_fill_manual <- function(...) node_rule("fill", list(...))

#' @rdname sunburst_color_manual
#' @export
sunburst_text_manual <- function(...) node_rule("text", list(...))

#' @rdname sunburst_color_manual
#' @export
sunburst_label_manual <- sunburst_text_manual

#' @rdname sunburst_color_manual
#' @export
sunburst_font_manual <- sunburst_text_manual

#' @rdname sunburst_color_manual
#' @export
sunburst_size_manual <- sunburst_text_manual

margin_name <- function(x) {
  presets <- c("none", "all", "bottom", "outer", "horizontal", "internal", "vertical")
  if (length(x) == 1L && is.numeric(x) && x %in% 0:6) return(presets[x + 1L])
  if (rlang::is_string(x) && x %in% presets) return(x)
  stop("Use a margin from 0 to 6 or ", paste(presets, collapse = ", "), ".", call. = FALSE)
}

node_rule <- function(type, dots, margin = "") {
  keys <- names(dots)
  if (length(dots) && (is.null(keys) || any(!nzchar(keys)))) {
    stop("Name every path and style argument.", call. = FALSE)
  }
  fields <- sub("[0-9]+$", "", keys)
  suffix <- substring(keys, nchar(fields) + 1L)
  aliases <- c(col = "color", colour = "color", fil = "fill", face = "fontface",
               fontsize = "size", font = "family", text = "label")
  alias <- fields %in% names(aliases)
  fields[alias] <- aliases[fields[alias]]
  allowed <- switch(type, border = c("color", "linewidth", "linetype", "margin"),
                    fill = "fill", text = c("color", "label", "size", "family", "fontface",
                                            "angle", "hjust", "vjust", "alpha", "lineheight"))
  updates <- list()
  if (!identical(margin, "")) updates$global <- margin_name(margin)
  for (key in unique(suffix)) {
    idx <- which(suffix == key)
    item <- stats::setNames(dots[idx], fields[idx])
    if (!length(item$path) || !is.character(item$path) || anyNA(item$path) ||
        any(!nzchar(item$path)) || length(item) < 2L || anyDuplicated(names(item)) ||
        !all(names(item) %in% c("path", allowed))) {
      stop("Each suffix needs one path and distinct ", type, " attributes.", call. = FALSE)
    }
    id <- path_id(item$path)
    item$path <- NULL
    if (!is.null(item$margin)) item$margin <- margin_name(item$margin)
    for (field in names(item)) {
      x <- item[[field]]
      if (!is.atomic(x) || length(x) != 1L || is.na(x)) {
        stop("Each style value must be one non-missing scalar.", call. = FALSE)
      }
      if (field %in% c("color", "fill")) validate_colors(x, field)
      if (field %in% c("size", "lineheight", "linewidth")) {
        positive_scalar(x, field, zero = field == "linewidth")
      }
      if (field %in% c("angle", "alpha", "hjust", "vjust") &&
          (!is.numeric(x) || !is.finite(x) || (field == "alpha" && (x < 0 || x > 1)))) {
        stop("Invalid numeric text style: ", field, call. = FALSE)
      }
    }
    if (type == "border") names(item)[names(item) == "color"] <- "border"
    updates[[id]] <- if (is.null(updates[[id]])) item else utils::modifyList(updates[[id]], item)
  }
  if (!length(updates)) stop("Supply at least one path or a margin.", call. = FALSE)
  modifier("nodes", updates)
}

style_nodes <- function(nodes, updates) {
  if (!is.null(updates$global)) nodes$margin <- updates$global
  for (id in setdiff(names(updates), "global")) {
    i <- match(id, nodes$id)
    if (is.na(i)) stop("Unknown sector path. Use the complete path from the root.", call. = FALSE)
    for (key in names(updates[[id]])) {
      field <- if (key == "label") "display_label" else key
      nodes[[field]][i] <- updates[[id]][[key]]
    }
  }
  nodes
}

# The sector consists of its outer arc followed by the reversed inner arc.
sector_border <- function(xy, node) {
  if (node$margin == "none" || node$linewidth == 0) return(NULL)
  n <- nrow(xy)
  outer <- seq_len(n / 2)
  inner <- n / 2 + outer
  parts <- switch(node$margin, all = list(c(seq_len(n), 1L)), bottom = list(inner),
                  outer = list(outer), horizontal = list(outer, inner),
                  internal = if (node$level > 1L) list(inner),
                  vertical = list(c(n, 1L), c(n / 2, n / 2 + 1L)))
  do.call(rbind, lapply(seq_along(parts), function(j) {
    z <- xy[parts[[j]], c("x", "y")]
    z$node <- node$id
    z$id <- paste(node$id, j)
    z$tooltip <- ""
    z$colour <- node$border
    z$linewidth <- node$linewidth
    z$linetype <- node$linetype
    z
  }))
}
