#' Map node summaries to fill, border colour or opacity
#'
#' Use with the corresponding sunburst aesthetics in [geom_radsun()].
#' Each node gets one value, aggregated directly from its contributing rows.
#' These scales do not interpolate across the interior of a polygon.
#' Fill uses the fill scale, opacity uses alpha, and borders have a separate
#' sunburst_colour scale so that radar series retain their discrete colour scale.
#' A fixed manual fill or border takes precedence for that path.
#'
#' @param ... Other ggplot2 scale arguments such as limits, breaks, labels,
#'   na.value and transform. For fill and border scales see
#'   [ggplot2::scale_fill_gradient()] for low, high, mid, midpoint, colours
#'   (or colors), values and space. Use named arguments.
#' @param name Optional legend title as in ggplot2.
#' @param low,mid,high Colours at the low, middle and high stops. For the alpha
#'   scales these are opacities between zero and one. The two-stop scale
#'   defaults to 0.1 and 1. The diverging scale uses 0.55 at its midpoint.
#'   The colour defaults
#'   match ggplot2's muted red, white and muted blue for gradient2.
#' @param colours,colors Two or more colour strings for gradientn. Use one spelling.
#' @param space,na.value,transform Colour interpolation space (Lab), colour or opacity for
#'   missing values, and scale transformation as in ggplot2.
#' @param midpoint Numeric centre of a diverging scale. For colours it is in data units,
#'   for opacity it is in transformed units.
#' @param alphas At least two finite opacity stops between zero and one.
#' @param values Increasing stop positions from zero to one. NULL spaces them evenly.
#' @param guide A guide object, "colourbar" or "none".
#' @returns A ggplot2 scale. Add with plus after the component.
#' @concept radarsunburst
#' @examples
#' d <- data.frame(k = LETTERS[1:4], x = 1:4, y = c(-1, 0, 1, 2))
#' p <- ggplot2::ggplot(d, ggplot2::aes(hierarchy = k, metrics = x,
#'   sunburst_fil = y, sunburst_col = x, sunburst_alpha = x)) + geom_radsun()
#' p + sunburst_fill_gradient2(midpoint = 0) +
#'   sunburst_color_gradient2(low = "navy", mid = "grey85", high = "brown", midpoint = 2) +
#'   sunburst_alpha_gradientn(alphas = c(.4, .9, 1))
#' @export
sunburst_fill_gradient <- function(name = ggplot2::waiver(), ...,
    low = "#132B43", high = "#56B1F7",
    space = "Lab", na.value = "grey50", guide = "colourbar") {
  check_colours(na.value, low = low, high = high)
  ggplot2::scale_fill_gradient(name = name, ..., low = low, high = high,
    space = space, na.value = na.value, guide = guide, aesthetics = "fill")
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fill_gradient2 <- function(name = ggplot2::waiver(), ...,
    low = "#832424", mid = "white", high = "#3A3A98", midpoint = 0,
    space = "Lab", na.value = "grey50", transform = "identity", guide = "colourbar") {
  check_colours(na.value, low = low, mid = mid, high = high)
  if (!is_number(midpoint)) stop("Use one finite midpoint.", call. = FALSE)
  ggplot2::scale_fill_gradient2(name = name, ..., low = low, mid = mid, high = high, midpoint = midpoint,
    transform = transform,
    space = space, na.value = na.value, guide = guide, aesthetics = "fill")
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_fill_gradientn <- function(name = ggplot2::waiver(), ...,
    colours, values = NULL, colors,
    space = "Lab", na.value = "grey50", guide = "colourbar") {
  if (missing(colours) == missing(colors)) stop("Supply either colours or colors.", call. = FALSE)
  if (missing(colours)) colours <- colors
  check_colours(na.value)
  validate_colors(colours, "colours")
  check_stops(colours, values)
  ggplot2::scale_fill_gradientn(name = name, ..., colours = colours, values = values,
    space = space, na.value = na.value, guide = guide, aesthetics = "fill")
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_color_gradient <- function(name = ggplot2::waiver(), ...,
    low = "#132B43", high = "#56B1F7",
    space = "Lab", na.value = "grey50", guide = "colourbar") {
  check_colours(na.value, low = low, high = high)
  ggplot2::scale_colour_gradient(name = name, ..., low = low, high = high,
    space = space, na.value = na.value, guide = border_guide(guide), aesthetics = "sunburst_colour")
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_color_gradient2 <- function(name = ggplot2::waiver(), ...,
    low = "#832424", mid = "white", high = "#3A3A98", midpoint = 0,
    space = "Lab", na.value = "grey50", transform = "identity", guide = "colourbar") {
  check_colours(na.value, low = low, mid = mid, high = high)
  if (!is_number(midpoint)) stop("Use one finite midpoint.", call. = FALSE)
  ggplot2::scale_colour_gradient2(name = name, ..., low = low, mid = mid, high = high, midpoint = midpoint,
    transform = transform,
    space = space, na.value = na.value, guide = border_guide(guide), aesthetics = "sunburst_colour")
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_color_gradientn <- function(name = ggplot2::waiver(), ...,
    colours, values = NULL, colors,
    space = "Lab", na.value = "grey50", guide = "colourbar") {
  if (missing(colours) == missing(colors)) stop("Supply either colours or colors.", call. = FALSE)
  if (missing(colours)) colours <- colors
  check_colours(na.value)
  validate_colors(colours, "colours")
  check_stops(colours, values)
  ggplot2::scale_colour_gradientn(name = name, ..., colours = colours, values = values,
    space = space, na.value = na.value, guide = border_guide(guide), aesthetics = "sunburst_colour")
}

border_guide <- function(guide) {
  if (rlang::is_string(guide) && guide %in% c("colorbar", "colourbar")) {
    return(ggplot2::guide_colourbar(available_aes = "sunburst_colour"))
  }
  if (inherits(guide, "GuideColourbar")) {
    return(ggplot2::ggproto(NULL, guide, available_aes = "sunburst_colour"))
  }
  guide
}

check_colours <- function(na.value, ...) {
  if (!identical(na.value, NA) && !identical(na.value, NA_character_)) {
    validate_colors(na.value, "na.value", scalar = TRUE)
  }
  stops <- list(...)
  for (key in names(stops)) validate_colors(stops[[key]], key, scalar = TRUE)
}

check_stops <- function(stops, values) {
  if (length(stops) < 2L) stop("Supply at least two gradient stops.", call. = FALSE)
  if (is.null(values)) return(invisible(NULL))
  if (!is.numeric(values) || !is.null(dim(values)) || length(values) != length(stops) ||
      any(!is.finite(values)) || values[1] != 0 || values[length(values)] != 1 ||
      any(diff(values) <= 0)) {
    stop("Use one strictly increasing position per stop, from 0 to 1.", call. = FALSE)
  }
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_alpha_gradient <- function(low = .1, high = 1, ...) {
  opacity_stops(low, high)
  sunburst_alpha_gradientn(c(low, high), ...)
}

#' @rdname sunburst_fill_gradient
#' @export
sunburst_alpha_gradient2 <- function(low = .1, mid = .55, high = 1, midpoint = 0, ...) {
  opacity_stops(low, mid, high)
  if (!is_number(midpoint)) {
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
sunburst_alpha_gradientn <- function(alphas, values = NULL, ..., na.value = NA_real_) {
  if (!identical(na.value, NA) && !identical(na.value, NA_real_) &&
      (!is_number(na.value) || na.value < 0 || na.value > 1)) {
    stop("Opacity na.value must be NA or a number between zero and one.", call. = FALSE)
  }
  if (!is.numeric(alphas) || length(alphas) < 2L || !is.null(dim(alphas)) ||
      any(!is.finite(alphas) | alphas < 0 | alphas > 1)) {
    stop("Use at least two finite alphas between zero and one.", call. = FALSE)
  }
  if (is.null(values)) values <- seq(0, 1, length.out = length(alphas))
  check_stops(alphas, values)
  palette <- stats::approxfun(values, alphas)
  ggplot2::continuous_scale("alpha", palette = palette, na.value = na.value, ...)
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
  if (!all(vapply(list(...), is_number, logical(1L)))) stop("Supply one opacity per stop.", call. = FALSE)
}
