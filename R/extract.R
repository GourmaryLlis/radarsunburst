#' Extract named results without guessing ggplot layer positions
#'
#' @param x A radar-sunburst ggplot or its ggplot2::ggplot_build() result.
#' @param what "summary" returns the calculated layout, "nodes" adds degree
#'   widths and midpoint angles to the node table (including any raw
#'   sunburst_fill, sunburst_colour and sunburst_alpha node summaries), "points" gives unscaled
#'   scores and Cartesian coordinates (with rendered colour for built plots),
#'   "layers" gives the role and actual index of every generated layer.
#'   "overlays" gives one row per displayed petal, bar segment, lollipop
#'   or box, including its layer, path, position, value, stack, limits,
#'   baseline radius, start and end angles, radii r0 and r1, and styles.
#'   raw_start and raw_end give the arc before width trimming. zero_line
#'   indicates whether a zero reference is drawn (role "zero_line").
#'   Point colour, fill, alpha, stroke and shape are resolved separately.
#'   Box rows report quartiles, whiskers and outliers in data units,
#'   with the median as value and hinge radii as r0 and r1.
#'   Roles may repeat, for example when some blocks have fixed fills.
#' @returns A chart summary or a data frame. Angles are in radians clockwise
#'   from twelve o'clock unless the column explicitly indicates degrees.
#' @concept radarsunburst
#' @examples
#' d <- data.frame(key = c("A","B","C"), x = 1:3)
#' p <- radar_sunburst(d, "x", hierarchy = "key")
#' b <- ggplot2::ggplot_build(p)
#' radsun_extract(b, "points")
#' roles <- radsun_extract(b, "layers")
#' b$data[[roles$index[roles$role == "points"]]]
#' @export
radsun_extract <- function(x, what = c("summary", "nodes", "points", "layers", "overlays")) {
  what <- match.arg(what)
  built <- inherits(x, "ggplot_built") || inherits(x, "ggplot2::ggplot_built")
  p <- if (built) x$plot else x
  s <- attr(p, "radar_sunburst_summary")
  if (is.null(s)) stop("Expected a radar-sunburst plot or its ggplot_build() result.", call. = FALSE)
  if (what == "summary") return(s)
  if (what == "overlays") return(if (is.null(s$overlays)) data.frame() else s$overlays)
  if (what == "nodes") {
    nodes <- s$nodes
    nodes$degrees <- (nodes$end - nodes$start) * 180 / pi
    nodes$midpoint <- (nodes$start + nodes$end) / 2
    return(nodes)
  }
  roles <- vapply(p$layers, function(layer) {
    if (is.null(layer$radsun_role)) "" else layer$radsun_role
  }, character(1L), USE.NAMES = FALSE)
  if (what == "layers") return(data.frame(index = which(nzchar(roles)), role = roles[nzchar(roles)]))
  i <- match("points", roles)
  if (is.na(i)) return(data.frame())
  points <- p$layers[[i]]$data
  if (built) points$colour <- x$data[[i]]$colour
  rownames(points) <- NULL
  points
}

#' @export
ggplot_add.radsun_rule <- function(object, plot, object_name = NULL, ...) {
  params <- attr(plot, "radsun_params")
  if (is.null(params)) stop("Add geom_radsun() before this modifier.", call. = FALSE)
  summary <- radsun_extract(plot)
  type <- object$type
  if (type %in% c("overlay", "overlay_manual")) {
    params$rules$overlays <- update_overlays(params$rules$overlays, object, summary$nodes)
    return(refresh_radsun(plot, params, summary))
  } else if (type == "radar") {
    if (summary$stat == "echofalse") return(plot)
    params$rules$radar <- object$value
  } else if (type == "nodes") {
    old <- params$rules$nodes
    params$rules$nodes <- if (is.null(old)) object$value else utils::modifyList(old, object$value)
  } else {
    key <- if (length(object$path)) path_id(object$path) else "ROOT"
    if (length(object$path) && !key %in% summary$nodes$parent_id) {
      stop("Unknown or terminal parent path: ", paste(object$path, collapse = " / "),
           ". Choose a node with children.", call. = FALSE)
    }
    params$rules[[type]][[key]] <- object$value
  }
  refresh_radsun(plot, params, if (type == "nodes") summary)
}

refresh_radsun <- function(plot, params, summary) {
  compiled <- radsun_components(params, summary)
  # Preserve neighbouring layers, scales, user themes and annotations.
  idx <- radsun_extract(plot, "layers")$index
  generated <- Filter(function(x) inherits(x, "Layer"), compiled$components)
  plot$layers <- append(plot$layers[-idx], generated, after = min(idx) - 1L)
  # Only refresh scales supplied by the component. Preserve external scales.
  for (component in compiled$components) {
    if (inherits(component, "Scale") && isTRUE(component$radsun_default)) {
      i <- which(plot$scales$find(component$aesthetics[1L]))
      if (!length(i)) {
        plot <- plot + component
        if (is.null(plot$labels$colour)) plot <- plot + ggplot2::labs(colour = "Series")
      } else if (isTRUE(plot$scales$scales[[i]]$radsun_default)) {
        plot$scales$scales[[i]] <- component
      }
    }
    if (inherits(component, "Coord") && isTRUE(plot$coordinates$radsun_default)) {
      plot$coordinates <- component
    }
  }
  attr(plot, "radsun_params") <- params
  attr(plot, "radar_sunburst_summary") <- compiled$summary
  plot
}
