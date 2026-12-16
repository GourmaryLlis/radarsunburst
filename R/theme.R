#' Themes for radar profiles and hierarchy rings
#'
#' These ggplot2 themes style both the normal plot furniture and the generated
#' radar grid, spokes, series, rings and labels. Add them before or after
#' [geom_radsun()]. A new preset replaces the previous preset. Explicit
#' layer arguments, manual path overrides and user scales take priority.
#'
#' @param base_size Base font size in points.
#' @param base_family Font family for plot and geometry text.
#' @param preset "classic" uses NPG hues. "standard" uses circular guides
#'   with alternating light bands and filled round points. "paper" uses
#'   fine dotted guides and narrow outer rings. "night" uses high contrast on a
#'   dark background with concentric bands and diamond markers. "report" uses stronger boundaries and a polygon grid
#'   for full circles. Open plots always span both angular boundaries.
#' @param grid_colour,axis_colour Optional colours for radar rings and spokes.
#' @param grid_width,axis_width Optional non-negative line widths, in mm.
#' @param ... Additional arguments passed to theme_radar_sunburst().
#' @returns A ggplot2 theme. Add with `+` to apply the geometry settings.
#' @examples
#' d <- data.frame(key = c("A","B","C"), x = 1:3)
#' p <- radar_sunburst(d, "x", hierarchy = "key")
#' p + theme_radsun_classic()
#' p + theme_radsun_standard()
#' p + theme_radsun_paper()
#' p + theme_radsun_night(grid_colour = "#52738A")
#' p + theme_radsun_report() + ggplot2::theme(legend.position = "right")
#' @export
theme_radar_sunburst <- function(base_size = 11, base_family = "", preset = "classic",
                                 grid_colour = NULL, axis_colour = NULL,
                                 grid_width = NULL, axis_width = NULL) {
  positive_scalar(base_size, "base_size")
  if (!rlang::is_string(base_family)) stop("Use one font name for `base_family`.", call. = FALSE)
  preset <- choice(preset, c("classic", "standard", "paper", "night", "report"), "preset")
  style <- radsun_style(preset)
  for (key in c("grid_colour", "axis_colour", "grid_width", "axis_width")) {
    value <- get(key)
    if (is.null(value)) next
    if (endsWith(key, "colour")) validate_colors(value, key, scalar = TRUE) else
      positive_scalar(value, key, zero = TRUE)
    style[[key]] <- value
  }
  style$label_family <- base_family
  style$label_size <- style$label_size * base_size / 11
  style$tick_size <- style$tick_size * base_size / 11
  classic <- preset == "classic"
  bg <- style$border_colour
  ink <- style$metric_label_colour
  position <- switch(preset, report = "bottom", "right")
  pad <- if (classic) 8 else 14
  result <- ggplot2::theme_void(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = ink),
      legend.position = position, legend.box = "vertical",
      legend.title = ggplot2::element_text(face = "bold", colour = ink),
      legend.text = ggplot2::element_text(colour = ink),
      legend.key = ggplot2::element_rect(fill = bg, colour = NA),
      plot.title = ggplot2::element_text(hjust = if (classic) 0.5 else 0,
        face = if (classic) "plain" else "bold", size = base_size * 1.4),
      plot.subtitle = ggplot2::element_text(margin = ggplot2::margin(5, 0, 8, 0)),
      plot.background = ggplot2::element_rect(fill = bg, colour = NA),
      panel.background = ggplot2::element_rect(fill = bg, colour = NA),
      plot.margin = ggplot2::margin(pad, pad, pad, pad))
  if (preset == "paper") {
    result <- result + ggplot2::theme(
      plot.title = ggplot2::element_text(family = if (nzchar(base_family)) base_family else "serif",
                                        face = "plain", size = 1.75 * base_size),
      legend.title = ggplot2::element_text(face = "italic"),
      legend.key.height = grid::unit(1.2, "lines"))
  } else if (preset == "night") {
    result <- result + ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = .5, size = 1.6 * base_size),
      plot.subtitle = ggplot2::element_text(hjust = .5),
      legend.background = ggplot2::element_rect(fill = "#182B45", colour = NA),
      legend.margin = ggplot2::margin(10, 12, 10, 12))
  } else if (preset == "report") {
    result <- result + ggplot2::theme(
      panel.border = ggplot2::element_rect(fill = NA, colour = "#CFD9DF", inherit.blank = FALSE),
      legend.box = "vertical", legend.direction = "horizontal",
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.title = ggplot2::element_text(size = base_size * 1.55))
  }
  attr(result, "radsun_style") <- style
  class(result) <- c("radsun_theme", class(result))
  result
}

#' @rdname theme_radar_sunburst
#' @export
theme_radsun_classic <- function(...) theme_radar_sunburst(preset = "classic", ...)

#' @rdname theme_radar_sunburst
#' @export
theme_radsun_standard <- function(...) theme_radar_sunburst(preset = "standard", ...)

#' @rdname theme_radar_sunburst
#' @export
theme_radsun_paper <- function(...) theme_radar_sunburst(preset = "paper", ...)

#' @rdname theme_radar_sunburst
#' @export
theme_radsun_night <- function(...) theme_radar_sunburst(preset = "night", ...)

#' @rdname theme_radar_sunburst
#' @export
theme_radsun_report <- function(...) theme_radar_sunburst(preset = "report", ...)

radsun_style <- function(preset) {
  style <- switch(preset,
    classic = list(
      # NPG (nrc) colours as documented by ggsci::pal_npg(), no runtime dependency.
      blocks = c("#3C5488", "#00A087", "#E64B35", "#4DBBD5", "#8491B4",
                 "#F39B7F", "#7E6148", "#91D1C2", "#DC0000", "#B09C85"),
      series = c("#3C5488", "#E64B35", "#00A087", "#7E6148", "#4DBBD5"),
      border_colour = "white", label_size = 4, metric_label_colour = "#283142",
                   grid_colour = "#B6B7BC", axis_colour = "#CDCDD1"),
    standard = list(
      blocks = c("#85C9C2", "#EBB57D", "#9EBAE0", "#D7A6C0", "#A9CF94", "#E6CF8D"),
      series = c("#12529C", "#C33B1A", "#007669", "#714B94"),
      border_colour = "white", label_colour = "#112E43", metric_label_colour = "#223B55",
      grid_colour = "#BCCDDD", axis_colour = "#8DA4B9", polar_grid = "arc",
      ring = c(.62, .52, .48), band = "#E3EDF6", shape = 19L,
      label_size = 3.9, border_width = .64, line_width = .88, point_size = 2.8,
      fill_alpha = .045, gap = .055, fade = .2),
    paper = list(
      blocks = c("#8ECFC4", "#F5B693", "#ABC1EB", "#EFB2C4", "#A9CF9F", "#EAC879"),
      series = c("#0057A3", "#BD402B", "#007252", "#763BA6"),
      border_colour = "#FDFBF6", label_colour = "#162F44", metric_label_colour = "#263F52",
      grid_colour = "#BDC9D0", axis_colour = "#AFBEC9", polar_grid = "arc",
      ring = c(.52, .43, .37), grid_type = "dotted", shape = 1L,
      label_size = 3.8, border_width = .42, line_width = .68, point_size = 2.6,
      fill_alpha = .045, gap = .09, fade = .24),
    night = list(
      blocks = c("#166B70", "#894534", "#415D91", "#863F66", "#376C51", "#795D28"),
      series = c("#66EEE2", "#FFB582", "#E2BCFF", "#FCDF72"),
      border_colour = "#111D31", label_colour = "#F4FAFF", metric_label_colour = "#E6EEF9",
      grid_colour = "#425571", axis_colour = "#607894", polar_grid = "arc",
      ring = c(.46, .52, .62), band = "#1A304B", shape = 18L, radial = TRUE,
      label_size = 3.9, border_width = .76, line_width = 1.07, point_size = 3.8,
      fill_alpha = .12, gap = .085, fade = .15),
    report = list(
      blocks = c("#2A5674", "#28736E", "#674E87", "#934954", "#42613C", "#795724"),
      series = c("#164B9D", "#CB481B", "#167551", "#784D93"),
      border_colour = "white", label_colour = "white", metric_label_colour = "#152D43",
      grid_colour = "#A5B5C3", axis_colour = "#C4CCD3",
      ring = c(.72, .46, .46), shape = 15L, axis_type = "dashed",
      label_size = 3.65, border_width = 1.2, line_width = 1, point_size = 2.45,
      fill_alpha = 0, gap = .045, fade = .10))
  if (is.null(style$shape)) style$shape <- 19L
  if (is.null(style$grid_type)) style$grid_type <- "solid"
  if (is.null(style$axis_type)) style$axis_type <- "solid"
  style$tick_size <- if (preset == "report") 3 else 2.5
  style$grid_width <- if (preset == "report") .35 else .25
  style$axis_width <- .25
  style
}

theme_palette <- function(colors, keys) {
  if (length(keys) > length(colors)) {
    colors <- grDevices::colorRampPalette(colors)(length(keys))
  }
  stats::setNames(colors[seq_along(keys)], keys)
}

# Geometry settings are resolved from the original arguments every time.
# Never bake the previous theme into a replacement theme.
style_params <- function(params, s) {
  z <- params$style_defaults
  if (is.null(params$sunburst_radii) && !is.null(z$gap)) z$radar_gap <- z$gap * params$radar_radius
  keys <- setdiff(intersect(names(z), names(params)), params$explicit)
  params[keys] <- z[keys]
  if (is.null(params$blocks_colors)) {
    params$blocks_colors <- theme_palette(z$blocks, s$root_order)
  }
  if (is.null(params$group_colors) &&
      (s$layout == "group" || is.null(params$metric_colors)) && nrow(s$radar)) {
    params$group_colors <- theme_palette(z$series, s$group_order)
  }
  params
}

#' @export
ggplot_add.radsun_theme <- function(object, plot, object_name = NULL, ...) {
  style <- attr(object, "radsun_style")
  class(object) <- setdiff(class(object), "radsun_theme")
  attr(object, "radsun_style") <- NULL
  plot <- plot + object
  attr(plot, "radsun_style") <- style
  params <- attr(plot, "radsun_params")
  if (is.null(params)) return(plot)
  params$style_defaults <- style
  refresh_radsun(plot, params, radsun_extract(plot))
}
