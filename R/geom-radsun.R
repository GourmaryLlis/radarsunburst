#' Add a radar-sunburst composite to a ggplot
#'
#' A composite component made from standard ggplot2 layers. It adds radar
#' profiles, counted hierarchy sectors, labels, fill/colour/size scales, and
#' fixed Cartesian coordinates. It does not add a theme. Use
#' [radar_sunburst()] for the same chart with a default theme in one call.
#'
#' @inheritParams radar_sunburst_data
#' @param orientation Sector and optional metric-ring text. "auto" retains the
#'   theme's angles, "inward" follows the tangent with the bottom toward the
#'   centre (including upside-down text below it), "horizontal" keeps text
#'   upright on the page. A manual angle for a path takes precedence.
#' @param label_format "name" for names only, "none" for names and counts,
#'   "root", "parent" or "global" to add a count percentage. Defaults to
#'   "name" for aligned profiles and "root" for legacy groups.
#' @param percent,root_colors Compatibility aliases for label_format and blocks_colors.
#' @param metric_fill Optional series fill colours. NULL follows the discrete
#'   colour scale. FALSE hides all radar fills.
#' @param label_face,label_lineheight,label_hjust,label_vjust Label font face,
#'   line spacing, horizontal and vertical justification.
#' @param margin,border_colour Global sector edge preset (see [sunburst_color_manual()])
#'   and colour.
#' @param polar_grid "auto" uses the theme grid for circles and complete
#'   arcs for open styles. "arc" follows the entire angular domain, including
#'   both edges. "full" keeps 360-degree reference circles visible even when
#'   the data occupy only a semicircle or fan.
#' @param radar_gap Non-negative space after the aligned radar boundary.
#'   With an explicit `inner_radius`, the default gap is zero for all themes.
#' @param metric_labels Optional display names in metrics order for the series
#'   legend and hover. Legacy layout: axis labels.
#' @param show_metric_labels Legacy only. Show axis names on a metric ring.
#' @param blocks_colors,group_colors Optional colours in root or series order,
#'   or named for every root or series. The defaults use NPG hues.
#'   In the root layout prefer metric_colors for series.
#' @param metric_colors One colour per series, named by column or in series order.
#'   Defaults to a contrasting NPG pair.
#'   Do not combine with group_colors in the root layout. Legacy layout:
#'   one or more ring colours, default light grey.
#' @param inner_radius Optional first sunburst radius, also the space reserved
#'   for inner layers. With an aligned radar this sets its radius to
#'   `inner_radius - radar_gap`. An explicit, smaller `radar_radius` leaves
#'   extra space. The legacy grouped layout leaves 0.08 outside the radar
#'   by default unless a separate `metric_ring` is used. A hidden radar
#'   (`stat = NA` or `stat = "echofalse"`) allows zero.
#' @param radar_radius Positive radar radius. Defaults to 1 unless
#'   `inner_radius` determines the size.
#' @param metric_ring Legacy only. Two increasing radii outside the radar
#'   for a separate axis-name ring. The root layout already has an axis ring.
#' @param sunburst_radii Positive increasing boundaries, one more than the
#'   number of levels. Start at `inner_radius` if supplied. Otherwise the root
#'   layout starts at `radar_radius + radar_gap` or zero for "echofalse".
#'   The legacy layout starts outside the radar and optional metric ring.
#'   Zero is allowed for the first boundary with a hidden radar and
#'   `inner_radius = 0`, or with "echofalse". The classic ring width is 0.55.
#' @param label_size,metric_label_size Text sizes in millimetres for hierarchy and
#'   legacy metric labels. Long labels are reduced to fit, then hidden below `min_label_size`.
#' @param min_label_size Minimum readable label size in millimetres.
#' @param label_colour,metric_label_colour Colours of hierarchy labels and
#'   radar ticks (also legacy metric labels).
#' @param label_angle Counterclockwise text rotation in degrees, between -90 and 90.
#'   The default is horizontal, which also converts reliably with ggplotly.
#'   Use radar_sunburstly() for rotated sector labels in Plotly.
#' @param label_family Font family for labels and radar ticks. An empty string
#'   uses the device default. Theme text settings control titles and legends,
#'   not these geometry labels. Fonts must exist on the rendering machine.
#' @param line_width,point_size Radar line width and node size in millimetres.
#' @param fill_alpha Radar polygon opacity, between zero and one.
#' @param border_width Sector boundary width in millimetres.
#' @param ticks Optional finite numeric radar ticks within the radar limits.
#'   Defaults to the lower limit and pretty interior ticks. The actual lower
#'   bound is labelled at the centre, not an implicit zero. Automatic ticks too
#'   close together are omitted to keep the centre readable; explicit ticks are
#'   retained.
#' @param data A data frame, or NULL to use the data supplied to
#'   `ggplot2::ggplot()`. Explicit data take priority.
#' @param mapping A ggplot2 aes() mapping for metrics, hierarchy and stat.
#'   Map sunburst_alpha (numeric), sunburst_fill (fil) or sunburst_color
#'   (col, colour) to columns or row expressions, always with the sunburst_
#'   prefix. Numeric values use the mean per complete path. Discrete fill and
#'   border values use the most frequent label, first observed in a tie.
#'   Missing values are omitted, all-missing nodes use scale na.value.
#'   See [sunburst_fill_gradient()] for continuous scales.
#'   Map polar_value and polar_stack for [geom_flower()] or [geom_polarbar()]
#'   and related layers. A local layer mapping takes precedence.
#'   Use bare column names or strings, individually or inside c(). An external
#'   character vector can also be supplied. A local mapping overrides the
#'   corresponding plot mapping. Do not duplicate a local mapping as an argument.
#' @param metrics,hierarchy Use aes() for column mappings, or supply
#'   character vectors of column names directly. See [radar_sunburst_data()] for their roles.
#' @param stat An optional statistic as in [radar_sunburst_data()]. Defaults
#'   to the mapped statistic or "mean".
#' @details
#' The first hierarchy level also labels the radar axes. Each axis is on
#' the angular bisector of its sector. One or more numeric columns define lines.
#' The special mappings are consumed when the component is added.
#' Generated layers calculate their own positions and ignore parent x/y mappings.
#' Use literal statistic names such as `"median"` or a function.
#' For the legacy grouped layout pass the group column via `group`.
#'
#' Existing layers, plot data, titles and themes are preserved. The component
#' supplies fill, colour and size scales and fixed coordinates; add replacement
#' colour scales afterwards. Keep fixed linear coordinates to retain circles.
#' One radar-sunburst component per plot is supported. Faceting, transformed
#' axes and combining multiple radar-sunburst datasets in a panel are outside
#' this interface's scope. Additional annotations use the generated Cartesian
#' coordinates, not the original metric units.
#'
#' @returns An addable `radsun_layer` specification. Adding it to a ggplot
#'   returns a standard ggplot object with a `radar_sunburst_summary` attribute.
#'   When `inner_radius` is set or polar layers are added, [radsun_extract()]
#'   also reports the effective `inner_radius` and `sunburst_radii`.
#'   Both direct `plotly::ggplotly(p, tooltip = "text")` conversion and
#'   [radar_sunburstly()] are supported. No file or graphics device is opened.
#' @export
#' @examples
#' scores <- data.frame(subject = c("Art", "Art", "PE", "Music"),
#'                      A = c(70, 90, 60, 75), B = c(80, 60, 70, 95))
#' ggplot2::ggplot(scores, ggplot2::aes(metrics = c(A, B),
#'     hierarchy = subject, stat = "median")) +
#'   geom_radsun(inner_radius = 1.4, ylim = c(0, 100)) + theme_radar_sunburst()
#' d <- data.frame(g = c("A", "A", "B"), category = c("X", "Y", "X"),
#'                 a = c(2, 4, 6), b = c(3, 5, 7), c = c(4, 6, 8))
#' p <- ggplot2::ggplot(d, ggplot2::aes(metrics = c(a, b, c), hierarchy = category)) +
#'   geom_radsun(group = "g") +
#'   theme_radar_sunburst() + ggplot2::labs(title = "A composite component")
#' p
#' # Explicit component data also work on an empty ggplot.
#' ggplot2::ggplot() +
#'   geom_radsun(ggplot2::aes(metrics = c(a, b, c), hierarchy = category),
#'               data = d, group = "g") +
#'   theme_radar_sunburst()
geom_radsun <- function(mapping = NULL, metrics = NULL, group = NULL, hierarchy = NULL,
                        radius = "count", style = "circle", fan_angle = 120,
                        radar_limits = NULL, group_order = NULL,
                        root_order = NULL, branch_order = list(),
                        metric_labels = NULL, show_metric_labels = FALSE,
                        blocks_colors = NULL, group_colors = NULL, metric_fill = NULL,
                        metric_colors = NULL, radar_radius = 1,
                        metric_ring = NULL, sunburst_radii = NULL,
                        label_size = 4, metric_label_size = 3,
                        min_label_size = 1.5, label_colour = "white",
                        metric_label_colour = "#283142", label_angle = 0,
                        label_family = "", line_width = 0.65,
                        point_size = 2, fill_alpha = 0.04,
                        border_width = 0.55, ticks = NULL, data = NULL,
                        stat = NULL, radar_gap = 0, label_format = NULL,
                        label_face = "bold", label_lineheight = 1.2,
                        label_hjust = 0.5, label_vjust = 0.5,
                        margin = "all", border_colour = "white",
                        percent = NULL, root_colors = NULL, polar_grid = "auto",
                        orientation = "auto", rotation = 0, fandegree = NULL,
                        inner_radius = NULL, ylim = NULL, ymin = NULL, ymax = NULL) {
  if (!missing(fan_angle) && !is.null(fandegree)) stop("Use only one of fandegree and fan_angle.")
  # Preserve geom_radsun(d, metrics, group, hierarchy) from version 0.1.
  if (is.data.frame(mapping) && is.null(data)) {
    data <- mapping
    mapping <- NULL
  }
  if (!is.null(mapping) && !inherits(mapping, "uneval") &&
      !inherits(mapping, "ggplot2::mapping")) {
    stop("`mapping` must be created with ggplot2::aes().", call. = FALSE)
  }
  params <- mget(names(formals(geom_radsun)), envir = environment(), inherits = FALSE)
  params$explicit <- names(match.call())[-1L]
  structure(list(params = params), class = "radsun_layer")
}

# Register the ggplot2 3.5-compatible addition hook. ggplot2 4.x also dispatches
# legacy S3 additions through this hook, keeping the declared minimum supported.
#' @importFrom ggplot2 ggplot_add
#' @export
ggplot_add.radsun_layer <- function(object, plot, object_name = NULL, ...) {
  if (!is.null(attr(plot, "radar_sunburst_summary"))) {
    stop("Only one `geom_radsun()` component is supported per plot.", call. = FALSE)
  }
  params <- object$params
  if (is.null(params$data)) params$data <- plot$data
  check_data(params$data)
  if (!is.null(params$root_colors) && !is.null(params$blocks_colors)) {
    stop("Use only one of blocks_colors and root_colors.", call. = FALSE)
  }
  if (!is.null(params$percent) && !is.null(params$label_format)) {
    stop("Use only one of label_format and percent.", call. = FALSE)
  }
  params$channels <- params$channel_names <- list()
  params <- resolve_radsun_mapping(params, plot$mapping)
  # Consume only our mappings, leaving other layers free to inherit x/y.
  special <- intersect(names(plot$mapping), c("metrics", "hierarchy", "stat", unlist(channel_keys),
                                               polar_keys))
  if (length(special)) {
    plot$mapping <- plot$mapping[setdiff(names(plot$mapping), special)]
  }
  params$rules <- list()
  params$style_defaults <- attr(plot, "radsun_style")
  if (is.null(params$style_defaults)) params$style_defaults <- radsun_style("classic")
  compiled <- radsun_components(params)
  plot <- plot + compiled$components
  attr(plot, "radsun_params") <- params
  attr(plot, "radar_sunburst_summary") <- compiled$summary
  plot
}
