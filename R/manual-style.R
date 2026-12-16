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
#'   Codes 7 to 16 select start, end, inner_start, inner_end, outer_start,
#'   outer_end, inner_outer_start, inner_outer_end, inner_start_end and
#'   outer_start_end. Alternatively combine any distinct edges as a vector,
#'   e.g. c("inner", "start", "end"). Start and end are the first and last
#'   radial edges clockwise. Bottom/top and left/right alias inner/outer
#'   and start/end. Use margin1 with path1 to override the global setting.
#'   A single unnumbered path with just margin targets that path.
#'   An empty string keeps the existing preset. A shared edge can also
#'   be drawn by its neighbour.
#' @returns An addable plot modifier.
#' @concept radarsunburst
#' @examples
#' d <- data.frame(key = c("A","B","C"), part = letters[1:3], x = 1:3)
#' p <- radar_sunburst(d, "x", hierarchy = c("key","part"))
#' p + sunburst_color_manual(margin = "none", path1 = "A", col1 = "red", margin1 = 1) +
#'   sunburst_fill_manual(path = c("A","a"), fil = "navy") +
#'   sunburst_text_manual(path = "A", label = "Art", face = "italic", size = 3)
#' @export
sunburst_color_manual <- function(..., margin = "") {
  dots <- list(...)
  if (identical(names(dots), "path") && !identical(margin, "")) {
    dots$margin <- margin
    margin <- ""
  }
  node_rule("border", dots, margin)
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

# Index is the numeric code plus one. "internal" is depth-dependent.
margin_codes <- c("none", "all", "inner", "outer", "inner_outer", "internal",
                  "start_end", "start", "end", "inner_start", "inner_end",
                  "outer_start", "outer_end", "inner_outer_start", "inner_outer_end",
                  "inner_start_end", "outer_start_end")

margin_name <- function(x) {
  if (is_number(x) && x %in% 0:16) return(margin_codes[x + 1L])
  if (is.character(x) && is.null(dim(x)) && length(x) && !anyNA(x)) {
    if (length(x) == 1L && x %in% margin_codes) return(x)
    aliases <- c(bottom = "inner", top = "outer", left = "start", right = "end",
                 vertical = "start_end", horizontal = "inner_outer")
    if (length(x) == 1L && x %in% names(aliases)) return(aliases[[x]])
    if (length(x) == 1L && !endsWith(x, "_")) x <- strsplit(x, "_", fixed = TRUE)[[1L]]
    x[x %in% names(aliases)] <- aliases[x[x %in% names(aliases)]]
    edges <- c("inner", "outer", "start", "end")
    if (length(x) && !anyDuplicated(x) && all(x %in% edges)) {
      if (length(x) == 4L) return("all")
      return(paste(edges[edges %in% x], collapse = "_"))
    }
  }
  stop("Invalid margin. Use a preset, an integer 0 to 16, or distinct edges ",
       "from inner, outer, start and end.", call. = FALSE)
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
    if (!length(item$path) || !is.character(item$path) || !is.null(dim(item$path)) || anyNA(item$path) ||
        any(!nzchar(trimws(item$path))) || length(item) < 2L || anyDuplicated(names(item)) ||
        !all(names(item) %in% c("path", allowed))) {
      stop("Each suffix needs one path and distinct ", type, " attributes. Check ",
           paste(keys[idx], collapse = ", "), ". Allowed: ", paste(allowed, collapse = ", "),
           ".", call. = FALSE)
    }
    id <- path_id(item$path)
    description <- paste(item$path, collapse = " / ")
    item$path <- NULL
    if (!is.null(item$margin)) item$margin <- margin_name(item$margin)
    for (field in names(item)) {
      x <- item[[field]]
      if (field == "margin") next
      if (!is.atomic(x) || !is.null(dim(x)) || length(x) != 1L || is.na(x)) {
        stop("Each style value must be one non-missing scalar.", call. = FALSE)
      }
      if (field == "linetype") item$linetype <- check_line(x)
      if (field == "fontface") item$fontface <- check_face(x, "fontface")
      if (field == "family" && !is.character(x)) stop("Use a font family string.", call. = FALSE)
      if (field == "label" && !is.character(x) && !is_number(x)) {
        stop("Use a label string or finite number.", call. = FALSE)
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
    attr(updates[[id]], "path") <- description
  }
  if (!length(updates)) stop("Supply at least one path or a margin.", call. = FALSE)
  modifier("nodes", updates)
}

style_nodes <- function(nodes, updates) {
  if (!is.null(updates$global)) nodes$margin <- updates$global
  for (id in setdiff(names(updates), "global")) {
    i <- match(id, nodes$id)
    if (is.na(i)) stop("Unknown sector path: ", attr(updates[[id]], "path"),
                       ". Use the complete path from the root.", call. = FALSE)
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
  margin <- node$margin
  if (margin == "internal") {
    if (node$level == 1L) return(NULL)
    margin <- "inner"
  }
  sides <- list(inner = inner, outer = outer, start = c(n, 1L), end = c(n / 2, n / 2 + 1L))
  parts <- if (margin == "all") list(c(seq_len(n), 1L)) else
    sides[strsplit(margin, "_", fixed = TRUE)[[1L]]]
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
