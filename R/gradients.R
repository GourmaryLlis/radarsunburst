#' Map node summaries to fill, border colour or opacity
#'
#' Use with the corresponding sunburst aesthetics in [geom_radsun()].
#' Each node gets one value, aggregated directly from its contributing rows.
#' These scales do not interpolate across the interior of a polygon.
#' Fill uses the fill scale, opacity uses alpha, and borders have a separate
#' sunburst_colour scale so that radar series retain their discrete colour scale.
#' A fixed manual fill or border takes precedence for that path.
#'
#' @param ... Other scale arguments such as name, limits, breaks, labels,
#'   na.value and transform. For fill and border scales see
#'   [ggplot2::scale_fill_gradient()] for low, high, mid, midpoint, colours
#'   (or colors), values and space. Use named arguments.
#' @param low,mid,high Opacities between zero and one at the low, middle and high stops.
#' @param midpoint Numeric centre of a diverging opacity scale in transformed units.
#' @param alphas At least two finite opacity stops between zero and one.
#' @param values Increasing stop positions from zero to one. NULL spaces them evenly.
#' @param guide A guide object, "colourbar" or "none" for border gradients.
#' @returns A ggplot2 scale. Add with plus after the component.
#' @examples
#' d <- data.frame(k = LETTERS[1:4], x = 1:4, y = c(-1, 0, 1, 2))
#' p <- ggplot2::ggplot(d, ggplot2::aes(hierarchy = k, metrics = x,
#'   sunburst_fil = y, sunburst_col = x, sunburst_alpha = x)) + geom_radsun()
#' p + sunburst_fill_gradient2(midpoint = 0) +
#'   sunburst_color_gradient(low = "grey80", high = "black") +
#'   sunburst_alpha_gradientn(alphas = c(.4, .9, 1))
#' @export
sunburst_fill_gradient <- function(...) ggplot2::scale_fill_gradient(...)

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fill_gradient2 <- function(...) ggplot2::scale_fill_gradient2(...)

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fill_gradientn <- function(...) ggplot2::scale_fill_gradientn(...)

border_scale <- function(fun, ..., guide = "colourbar") {
  if (is.character(guide) && guide %in% c("colorbar", "colourbar")) {
    guide <- ggplot2::guide_colourbar(available_aes = "sunburst_colour")
  }
  fun(..., aesthetics = "sunburst_colour", guide = guide)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_color_gradient <- function(..., guide = "colourbar") {
  border_scale(ggplot2::scale_colour_gradient, ..., guide = guide)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_color_gradient2 <- function(..., guide = "colourbar") {
  border_scale(ggplot2::scale_colour_gradient2, ..., guide = guide)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_color_gradientn <- function(..., guide = "colourbar") {
  border_scale(ggplot2::scale_colour_gradientn, ..., guide = guide)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_alpha_gradient <- function(low = .25, high = 1, ...) {
  opacity_stops(low, high)
  sunburst_alpha_gradientn(c(low, high), ...)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_alpha_gradient2 <- function(low = .25, mid = .65, high = 1, midpoint = 0, ...) {
  opacity_stops(low, mid, high)
  if (!is.numeric(midpoint) || length(midpoint) != 1L || !is.finite(midpoint)) {
    stop("Use one finite midpoint.", call. = FALSE)
  }
  centre <- function(x, from, ...) {
    width <- max(abs(from - midpoint))
    if (width == 0) return(ifelse(is.na(x), NA_real_, .5))
    .5 + .5 * ((x - midpoint) / width)
  }
  sunburst_alpha_gradientn(c(low, mid, high), rescaler = centre, ...)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_alpha_gradientn <- function(alphas, values = NULL, ...) {
  if (!is.numeric(alphas) || length(alphas) < 2L || !is.null(dim(alphas)) ||
      any(!is.finite(alphas) | alphas < 0 | alphas > 1)) {
    stop("Use at least two finite alphas between zero and one.", call. = FALSE)
  }
  if (is.null(values)) values <- seq(0, 1, length.out = length(alphas))
  if (!is.numeric(values) || length(values) != length(alphas) || any(!is.finite(values)) ||
      values[1] != 0 || values[length(values)] != 1 || any(diff(values) <= 0)) {
    stop("Use one strictly increasing position per alpha, from 0 to 1.", call. = FALSE)
  }
  palette <- stats::approxfun(values, alphas)
  ggplot2::continuous_scale("alpha", palette = palette, ...)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fil_gradient <- sunburst_fill_gradient

#' @rdname sunburst_fill_gradient
#' @export
sunburst_col_gradient <- sunburst_color_gradient

#' @rdname sunburst_fill_gradient
#' @export
sunburst_colour_gradient <- sunburst_color_gradient

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fil_gradient2 <- sunburst_fill_gradient2

#' @rdname sunburst_fill_gradient
#' @export
sunburst_col_gradient2 <- sunburst_color_gradient2

#' @rdname sunburst_fill_gradient
#' @export
sunburst_colour_gradient2 <- sunburst_color_gradient2

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fil_gradientn <- sunburst_fill_gradientn

#' @rdname sunburst_fill_gradient
#' @export
sunburst_col_gradientn <- sunburst_color_gradientn

#' @rdname sunburst_fill_gradient
#' @export
sunburst_colour_gradientn <- sunburst_color_gradientn


opacity_stops <- function(...) {
  if (any(lengths(list(...)) != 1L)) stop("Supply one opacity per stop.", call. = FALSE)
}
