#' A theme for radar-sunburst charts
#'
#' A void theme with a right-hand legend, modest margins and a white background.
#' Standard themes can replace this theme; axis/grid decorations reintroduced by
#' those themes are ordinary Cartesian decorations, not additional radar axes.
#'
#' @param base_size Base font size in points.
#' @param base_family Font family for theme text, such as titles and legends.
#' @param preset "classic" keeps the compact right legend. "paper" uses
#'   warm paper and a bottom legend. "night" uses a dark canvas. "report"
#'   uses a left-aligned title and a top legend. Layer colours and gap
#'   remain configurable in geom_radsun().
#' @returns A ggplot2 theme. Geometry labels are controlled by the label arguments
#'   of [radar_sunburst()], independently of the theme.
#' @export
#' @examples
#' theme_radar_sunburst(base_size = 12)
theme_radar_sunburst <- function(base_size = 11, base_family = "", preset = "classic") {
  positive_scalar(base_size, "base_size")
  if (!is.character(base_family) || length(base_family) != 1L || is.na(base_family)) {
    stop("`base_family` must be one non-missing character string.", call. = FALSE)
  }
  preset <- match.arg(preset, c("classic", "paper", "night", "report"))
  classic <- preset == "classic"
  bg <- switch(preset, night = "#142136", paper = "#FAF8F2", "white")
  ink <- if (preset == "night") "#F8F9FB" else "#192D42"
  position <- switch(preset, classic = "right", report = "top", "bottom")
  padding <- if (classic) 8 else 18
  ggplot2::theme_void(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = ink),
      legend.position = position, legend.title = ggplot2::element_text(face = "bold"),
      plot.title = ggplot2::element_text(hjust = if (classic) 0.5 else 0,
        face = if (classic) "plain" else "bold", size = base_size * 1.45),
      plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(5, 0, 8, 0)),
      plot.background = ggplot2::element_rect(fill = bg, colour = NA),
      plot.margin = ggplot2::margin(padding, padding, padding, padding))
}
