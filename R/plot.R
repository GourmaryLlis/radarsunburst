#' Draw a radar chart surrounded by a counted sunburst
#'
#' By default, each first-level sector supplies an axis at its angular
#' midpoint, and each metric column supplies a line and its translucent fill.
#' Root sectors touch the radar boundary. An explicit group selects the legacy
#' evenly spaced layout. This wrapper adds a default theme.
#'
#' @inheritParams radar_sunburst_data
#' @param ... Additional arguments passed to [geom_radsun()], including
#'   stat, radius, style, inner_radius, radar_limits, ylim, ymin, ymax,
#'   colours and label controls.
#' @param theme A ggplot2 theme. Defaults to [theme_radar_sunburst()]. Standard
#'   themes can also be added afterwards with `+`.
#'
#' @returns A standard ggplot object, with a `radar_sunburst_summary` attribute
#'   containing the result of [radar_sunburst_data()]. Creating the plot does not
#'   open a device or write files. Use `ggplot2::ggsave()` for static export,
#'   [radar_sunburstly()] for configured interaction, or
#'   `plotly::ggplotly(p, tooltip = "text")` for direct conversion.
#' @importFrom rlang .data
#' @export
#' @examples
#' scores <- data.frame(subject = c("Art", "Art", "PE", "Music"),
#'                      A = c(70, 90, 60, 75), B = c(80, 60, 70, 95))
#' radar_sunburst(scores, c("A", "B"), hierarchy = "subject", stat = "max",
#'                inner_radius = 1.4, ymin = 0, ymax = 100)
#' d <- data.frame(group = c("A", "A", "B"), category = c("X", "Y", "X"),
#'                 a = c(2, 4, 6), b = c(3, 5, 7), c = c(4, 6, 8))
#' p <- radar_sunburst(d, c("a", "b", "c"), "group", "category")
#' p + ggplot2::theme_minimal() + ggplot2::labs(title = "Counted categories")
radar_sunburst <- function(data, metrics = NULL, group = NULL, hierarchy, ...,
                           theme = theme_radar_sunburst()) {
  if (!inherits(theme, "theme")) stop("`theme` must be a ggplot2 theme.", call. = FALSE)
  ggplot2::ggplot() + theme + geom_radsun(data = data, metrics = metrics, group = group,
                                  hierarchy = hierarchy, ...)
}

# Parameter defaults live only in geom_radsun().
radsun_components <- function(params, summary = NULL) {
  if (is.null(summary)) {
    args <- c(names(formals(radar_sunburst_data)), "rules", "channels")
    summary <- do.call(compute_summary, params[args])
  }
  positive_scalar(params$radar_radius, "radar_radius")
  params <- style_params(params, summary)
  params$style_defaults$explicit <- params$explicit
  if (!is.null(params$percent)) params$label_format <- params$percent
  if (!is.null(params$root_colors)) params$blocks_colors <- params$root_colors
  args <- setdiff(names(formals(render_chart)), "s")
  do.call(render_chart, c(list(s = summary), params[args]))
}

render_chart <- function(s, metric_labels, show_metric_labels, blocks_colors, group_colors,
                         metric_fill, metric_colors, radar_radius, metric_ring, sunburst_radii,
                         label_size, metric_label_size, min_label_size, label_colour,
                         metric_label_colour, label_angle, label_family, line_width, point_size,
                         fill_alpha, border_width, ticks, radar_gap, label_format, label_face,
                         label_lineheight, label_hjust, label_vjust, margin, border_colour, rules,
                         polar_grid, style_defaults, channel_names, orientation, inner_radius,
                         data, polar_mapping) {
  orientation <- choice(orientation, c("auto", "inward", "horizontal"), "orientation")
  offset <- s$rotation * pi / 180
  z <- style_defaults
  polar_grid <- choice(polar_grid, c("auto", "arc", "full"), "polar_grid")
  metrics <- s$metrics
  hierarchy <- s$hierarchy
  aligned <- s$layout == "root"
  pure <- s$stat == "echofalse"
  if (is.null(label_format)) label_format <- if (aligned) "name" else "root"
  percent <- choice(label_format, c("name", "none", "root", "parent", "global"), "label_format")
  if (polar_grid == "auto" && !is.null(z$polar_grid)) polar_grid <- z$polar_grid
  positive_scalar(radar_gap, "radar_gap", zero = TRUE)
  positive_scalar(label_lineheight, "label_lineheight")
  check_just(label_hjust, "label_hjust")
  check_just(label_vjust, "label_vjust")
  label_face <- check_face(label_face, "label_face")
  validate_colors(border_colour, "border_colour", scalar = TRUE)
  if (!is.logical(show_metric_labels) || !is.null(dim(show_metric_labels)) || length(show_metric_labels) != 1L ||
      is.na(show_metric_labels)) {
    stop("`show_metric_labels` must be TRUE or FALSE.", call. = FALSE)
  }
  for (name in c("label_size", "metric_label_size", "min_label_size", "point_size")) {
    positive_scalar(get(name), name)
  }
  for (name in c("line_width", "border_width")) positive_scalar(get(name), name, zero = TRUE)
  if (!is_number(fill_alpha) || fill_alpha < 0 || fill_alpha > 1) {
    stop("`fill_alpha` must be a finite number between 0 and 1.", call. = FALSE)
  }
  if (!is_number(label_angle) || abs(label_angle) > 90) {
    stop("`label_angle` must be a finite number between -90 and 90.", call. = FALSE)
  }
  if (!is.character(label_family) || !is.null(dim(label_family)) || length(label_family) != 1L || is.na(label_family)) {
    stop("`label_family` must be one non-missing character string.", call. = FALSE)
  }
  if (aligned && (!is.null(metric_ring) || show_metric_labels)) {
    stop("Root sectors already label the radar axes. Omit `metric_ring` and ",
         "`show_metric_labels`.", call. = FALSE)
  }
  if (!is.null(inner_radius)) {
    positive_scalar(inner_radius, "inner_radius", zero = !nrow(s$radar))
    if (!"radar_gap" %in% z$explicit) radar_gap <- 0
    if (nrow(s$radar) && is.null(metric_ring)) {
      available <- inner_radius - if (aligned) radar_gap else 0.08
      if (!"radar_radius" %in% z$explicit) {
        if (available <= 0) {
          stop("`inner_radius` must exceed ", if (aligned) "`radar_gap`" else "0.08",
               " to leave room for the radar.", call. = FALSE)
        }
        radar_radius <- available
      } else if (aligned && radar_radius > available &&
                 !isTRUE(all.equal(unname(radar_radius), unname(available)))) {
        stop("`radar_radius` plus `radar_gap` must fit within `inner_radius`.", call. = FALSE)
      }
    }
  }
  ring_end <- radar_radius
  if (!is.null(metric_ring)) {
    increasing_radii(metric_ring, 2L, "metric_ring")
    if (metric_ring[1L] <= radar_radius) {
      stop("`metric_ring` must lie outside `radar_radius`.", call. = FALSE)
    }
    ring_end <- metric_ring[2L]
  } else if (show_metric_labels) {
    stop("`show_metric_labels = TRUE` requires a non-NULL `metric_ring`.", call. = FALSE)
  }
  start <- if (pure) 0 else if (aligned) radar_radius + radar_gap else ring_end + 0.08
  if (!is.null(inner_radius)) start <- inner_radius
  if (is.null(sunburst_radii)) {
    ring <- if (is.null(z$ring)) .55 else z$ring
    sunburst_radii <- start + c(0, cumsum(ring[pmin(seq_along(hierarchy), length(ring))]))
  }
  increasing_radii(sunburst_radii, length(hierarchy) + 1L, "sunburst_radii", zero = start == 0)
  if ((aligned || !is.null(inner_radius)) &&
      !isTRUE(all.equal(unname(sunburst_radii[1L]), unname(start)))) {
    stop("The first `sunburst_radii` boundary must equal ",
         if (!is.null(inner_radius)) "`inner_radius` = ", start, ".", call. = FALSE)
  }
  if (!aligned && sunburst_radii[1L] <= ring_end) {
    stop(if (is.null(inner_radius)) "`sunburst_radii`" else "`inner_radius`", " must lie outside ",
         if (is.null(metric_ring)) "`radar_radius`." else "`metric_ring`.", call. = FALSE)
  }
  if (!is.null(inner_radius) || length(rules$overlays)) {
    s$inner_radius <- unname(sunburst_radii[1L])
    s$sunburst_radii <- unname(sunburst_radii)
  }
  blocks_colors <- chart_colors(blocks_colors, s$root_order, "blocks_colors")
  panel_radius <- max(sunburst_radii)
  if (length(rules$overlays)) {
    s$overlays <- overlay_data(rules$overlays, s, data, polar_mapping, blocks_colors, z$series)
    if (nrow(s$overlays)) {
      outside <- s$overlays$position %in% c("outer_out", "rim")
      panel_radius <- max(panel_radius, (s$overlays$origin + s$overlays$height)[outside])
    }
  }
  if (nrow(s$radar)) {
    if (is.null(metric_labels)) metric_labels <- metrics
    if (!is.character(metric_labels) || !is.null(dim(metric_labels)) || length(metric_labels) != length(metrics) ||
        anyNA(metric_labels) || any(!nzchar(trimws(metric_labels)))) {
      stop("`metric_labels` must contain one non-empty label per metric.", call. = FALSE)
    }
    if (aligned) {
      if (!is.null(metric_colors) && !is.null(group_colors)) {
        stop("Use only one of `metric_colors` and `group_colors`.", call. = FALSE)
      }
      if (anyDuplicated(metric_labels)) stop("Series labels must be unique.", call. = FALSE)
      series_labels <- metric_labels[match(s$group_order, metrics)]
      if (!is.null(metric_colors)) {
        group_colors <- chart_colors(metric_colors, s$group_order, "metric_colors")
      } else {
        group_colors <- chart_colors(group_colors, s$group_order, "group_colors")
      }
    } else {
      series_labels <- s$group_order
      group_colors <- chart_colors(group_colors, s$group_order, "group_colors")
      if (is.null(metric_colors)) metric_colors <- "#E5E7EB"
      if (length(metric_colors) == 1L) metric_colors <- rep(metric_colors, length(metrics))
      if (length(metric_colors) != length(metrics)) {
        stop("`metric_colors` must have length one or the number of metrics.", call. = FALSE)
      }
      validate_colors(metric_colors, "metric_colors")
    }
  }
  if (nrow(s$radar) && !is.null(metric_fill) && !identical(metric_fill, FALSE)) {
    metric_fill <- chart_colors(metric_fill, s$group_order, "metric_fill")
  }
  validate_colors(label_colour, "label_colour", scalar = TRUE)
  validate_colors(metric_label_colour, "metric_label_colour", scalar = TRUE)
  lim <- s$radar_limits
  if (nrow(s$radar)) {
    if (is.null(ticks)) {
      ticks <- pretty(lim, n = 5L)
      ticks <- sort(unique(c(lim[1L], ticks[ticks > lim[1L] & ticks <= lim[2L]])))
      # Match the conservative 180 mm panel estimate used by sector labels.
      # Preserve the lower bound even when a nearby pretty tick is zero.
      minimum_gap <- 2.5 * 1.3 * 2 * panel_radius / 180
      chosen <- ticks[1L]
      for (tick in ticks[-1L]) {
        distance <- radar_radius * (tick - utils::tail(chosen, 1L)) / diff(lim)
        if (distance >= minimum_gap) chosen <- c(chosen, tick)
      }
      ticks <- chosen
    }
    if (!is.numeric(ticks) || !is.null(dim(ticks)) || !length(ticks) || any(!is.finite(ticks)) ||
        any(ticks < lim[1L] | ticks > lim[2L]) || anyDuplicated(ticks)) {
      stop("`ticks` must be distinct finite numbers within the radar limits (",
           lim[1L], " to ", lim[2L], ").", call. = FALSE)
    }
    ticks <- sort(unique(c(lim[1L], ticks)))
  }
  nodes <- s$nodes
  nodes$root <- factor(nodes$root, levels = s$root_order)
  nodes$tooltip <- node_tooltips(nodes, if (percent == "name") "global" else percent)
  nodes$display_label <- if (percent == "name") nodes$label else node_labels(nodes, percent)
  nodes <- data.frame(nodes, fill = NA_character_, border = border_colour,
                      linewidth = border_width, linetype = "solid", margin = margin_name(margin),
                      size = label_size, family = label_family, fontface = label_face,
                      hjust = label_hjust, vjust = label_vjust, angle = label_angle,
                      lineheight = label_lineheight, color = label_colour, alpha = 1)
  if (!is.null(z$fade)) {
    if (!"label_size" %in% z$explicit) nodes$size[nodes$level > 1] <- label_size * .92
    if (!"label_face" %in% z$explicit) {
      nodes$fontface[nodes$level > 1] <- "plain"
    }
  }
  if (orientation == "inward") {
    nodes$angle <- -(nodes$start + nodes$end) * 90 / pi
  } else if (orientation == "horizontal") {
    nodes$angle <- 0
  } else if (isTRUE(z$radial) && !"label_angle" %in% z$explicit) {
    leaf <- nodes$level == length(hierarchy) & nodes$level > 1L
    nodes$angle[leaf] <- (180 - (nodes$start[leaf] + nodes$end[leaf]) * 90 / pi) %% 180 - 90
  }
  nodes <- style_nodes(nodes, rules$nodes)
  p <- block_layers(nodes, sunburst_radii, blocks_colors, border_colour, border_width,
                    z, channel_names, rules$nodes)
  if (length(rules$overlays)) {
    extent <- range(s$nodes$start, s$nodes$end)
    p <- c(p, overlay_layers(s$overlays, extent))
  }
  labels <- sector_text_data(nodes, sunburst_radii, nodes$size, min_label_size,
                             nodes$angle, panel_radius)
  if (nrow(labels)) {
    fields <- c("color", "family", "fontface", "hjust", "vjust", "angle", "lineheight", "alpha")
    labels <- cbind(labels, nodes[labels$index, fields, drop = FALSE])
    p <- c(p, fixed_layers("labels", ggplot2::geom_text, labels,
      ggplot2::aes(label = .data$label, size = .data$size, family = .data$family,
                   fontface = .data$fontface, angle = .data$angle, hjust = .data$hjust,
                   vjust = .data$vjust, lineheight = .data$lineheight), c("color", "alpha")))
  }
  outer <- panel_radius * 1.07
  circle <- s$style == "circle"
  if (nrow(s$radar)) {
    angles <- unname(s$angles)
    if (!is.null(metric_ring)) {
      metric_nodes <- data.frame(start = angles - s$span / (2 * length(metrics)),
                                 end = angles + s$span / (2 * length(metrics)), level = 1L,
                                 display_label = metric_labels)
      for (i in seq_along(metrics)) {
        xy <- annular_sector(metric_nodes$start[i], metric_nodes$end[i],
                             metric_ring[1L], metric_ring[2L])
        xy$tooltip <- ""
        p <- c(p, list(radsun_geom("metric_ring", ggplot2::geom_polygon, xy, fill = metric_colors[i],
                                        colour = "white", linewidth = border_width,
                                        show.legend = FALSE)))
      }
      tilt <- if (orientation == 'inward') -angles * 180 / pi else rep(0, length(angles))
      metric_text <- sector_text_data(metric_nodes, metric_ring, metric_label_size,
                                       min_label_size, tilt, panel_radius)
      if (isTRUE(show_metric_labels) && nrow(metric_text)) {
        metric_text$angle <- tilt[metric_text$index]
        p <- c(p, list(radsun_geom("metric_labels", ggplot2::geom_text, metric_text,
          ggplot2::aes(label = .data$label, size = .data$size, angle = .data$angle),
          colour = metric_label_colour, family = label_family, fontface = "bold",
          show.legend = FALSE)))
      }
    }
    closed <- c(seq_along(angles), if (circle) 1L)
    radius <- function(x) radar_radius * (x - lim[1L]) / diff(lim)
    curved <- !circle || polar_grid != "auto"
    extent <- if (polar_grid == "full") pi else s$span / 2
    theta <- if (curved) offset + seq(-extent, extent, length.out = 241L) else angles[closed]
    grid_ticks <- if (curved) unique(c(ticks, lim[2L])) else ticks
    grid <- do.call(rbind, lapply(seq_along(grid_ticks), function(i) {
      data.frame(x = radius(grid_ticks[i]) * sin(theta), y = radius(grid_ticks[i]) * cos(theta),
                 id = i, tooltip = "")
    }))
    if (!is.null(z$band) && length(grid_ticks) > 1L) {
      bands <- lapply(seq(2L, length(grid_ticks), by = 2L), function(i) {
        ring <- annular_sector(offset - extent, offset + extent, radius(grid_ticks[i - 1L]), radius(grid_ticks[i]))
        ring$id <- i
        ring$tooltip <- ""
        ring
      })
      p <- c(p, list(radsun_geom("bands", ggplot2::geom_polygon, do.call(rbind, bands),
        ggplot2::aes(group = .data$id), fill = z$band, colour = NA, show.legend = FALSE)))
    }
    axes <- data.frame(x = 0, y = 0, xend = radar_radius * sin(angles),
                       yend = radar_radius * cos(angles), tooltip = "")
    p <- c(p, list(radsun_geom("grid", ggplot2::geom_path, grid, ggplot2::aes(group = .data$id),
                                colour = z$grid_colour, linewidth = z$grid_width, linetype = z$grid_type, show.legend = FALSE),
      radsun_geom("axes", ggplot2::geom_segment, axes,
        ggplot2::aes(xend = .data$xend, yend = .data$yend),
        colour = z$axis_colour, linewidth = z$axis_width, linetype = z$axis_type, show.legend = FALSE)))
    if (!circle) {
      edges <- offset + c(-1, 1) * s$span / 2
      frame <- data.frame(x = 0, y = 0, xend = radar_radius * sin(edges),
                          yend = radar_radius * cos(edges), tooltip = "")
      p <- c(p, list(radsun_geom("boundaries", ggplot2::geom_segment, frame,
        ggplot2::aes(xend = .data$xend, yend = .data$yend), colour = z$axis_colour,
        linewidth = z$axis_width, show.legend = FALSE)))
    }
    radar_points <- do.call(rbind, lapply(seq_along(s$group_order), function(i) {
      r <- radius(s$radar[i, ])
      data.frame(x = r * sin(angles), y = r * cos(angles),
                 series = s$group_order[i], axis = colnames(s$radar),
                 value = unname(s$radar[i, ]), angle = angles,
                 tooltip = if (aligned) {
                   paste0("Radar series: ", html_escape(series_labels[i]),
                          "<br>Root: ", html_escape(s$root_order),
                          "<br>Statistic: ", s$stat, "<br>Value: ", format_number(s$radar[i, ]))
                 } else {
                   paste0("Radar group: ", html_escape(s$group_order[i]),
                          "<br>Metric: ", html_escape(metric_labels),
                          "<br>Mean: ", format_number(s$radar[i, ]))
                 },
                 stringsAsFactors = FALSE)
    }))
    radar_points$series <- factor(radar_points$series, levels = s$group_order)
    radar_paths <- do.call(rbind, lapply(s$group_order, function(g) {
      rows <- radar_points[radar_points$series == g, , drop = FALSE]
      rows[closed, , drop = FALSE]
    }))
    # Use the line colour scale for fills as well, preserving a single group legend.
    if (circle && fill_alpha > 0 && !identical(metric_fill, FALSE)) {
      # Plotly splits polygons at changes in hover text. Only points and
      # line vertices need the per-axis scores.
      polygons <- radar_paths
      polygons$tooltip <- sub("<br>.*$", "", polygons$tooltip)
      area <- ggplot2::aes(group = .data$series, colour = .data$series)
      if (is.null(metric_fill)) {
        area$fill <- ggplot2::aes(fill = ggplot2::after_scale(.data$colour))$fill
        p <- c(p, list(radsun_geom("area", ggplot2::geom_polygon, polygons, area,
          linewidth = 0, alpha = fill_alpha, show.legend = FALSE)))
      } else {
        polygons$fill <- unname(metric_fill[as.character(polygons$series)])
        p <- c(p, fixed_layers("area", ggplot2::geom_polygon, polygons, area, "fill",
                              linewidth = 0, alpha = fill_alpha))
      }
    }
    p <- c(p, list(radsun_geom("lines", ggplot2::geom_path, radar_paths,
        ggplot2::aes(group = .data$series, colour = .data$series),
        linewidth = line_width),
      radsun_geom("points", ggplot2::geom_point, radar_points, ggplot2::aes(colour = .data$series),
                           size = point_size, shape = z$shape),
      ggplot2::scale_colour_manual(values = group_colors, breaks = s$group_order,
                                   labels = series_labels,
                                   name = ggplot2::waiver(), drop = FALSE)))
    tick_y <- radius(ticks)
    if (aligned && circle) {
      # The upper tick now touches a coloured sector. Inset the text only,
      # leaving grid vertices, spokes and observations at the exact radius.
      inset <- min(0.08 * radar_radius, 2.5 * 2 * outer / 180)
      tick_y <- pmin(tick_y, radar_radius - inset)
    }
    spoke <- if (circle) 0 else offset - s$span / 2
    tick_text <- data.frame(x = tick_y * sin(spoke) + radar_radius * 0.035, y = tick_y * cos(spoke),
                             label = format_number(ticks), tooltip = "")
    if (!circle) {
      tick_text$x <- tick_y * sin(spoke) - .047 * outer * cos(spoke)
      tick_text$y <- tick_y * cos(spoke) + .047 * outer * sin(spoke)
    }
    p <- c(p, list(radsun_geom("ticks", ggplot2::geom_text, tick_text, ggplot2::aes(label = .data$label),
                                 colour = metric_label_colour, family = label_family,
                                 size = z$tick_size, hjust = if (circle) 0 else .5, show.legend = FALSE)))
  }
  xlim <- ylim <- c(-outer, outer)
  if (!circle) {
    # Bounds occur at the centre, an arc endpoint or a cardinal direction.
    a <- offset + c(-1, 1) * s$span / 2
    cardinal <- (-2:6) * pi / 2
    arc <- c(a, cardinal[cardinal > a[1] & cardinal < a[2]])
    full <- if (polar_grid == "full" && nrow(s$radar)) c(-1, 1) * radar_radius else 0
    pad <- c(-1, 1) * .085 * outer
    xlim <- range(full, outer * sin(arc), 0) + pad
    ylim <- range(full, outer * cos(arc), 0) + pad
  }
  p <- c(p, list(ggplot2::scale_size_identity(),
    ggplot2::coord_fixed(xlim = xlim, ylim = ylim,
                         expand = FALSE, clip = "off"),
    ggplot2::labs(x = NULL, y = NULL, fill = if (is.null(channel_names$sunburst_fill)) "Categories" else channel_names$sunburst_fill)))
  if (nrow(s$radar)) {
    p <- c(p, list(ggplot2::labs(colour = if (aligned) "Series" else "Radar groups")))
  }
  for (component in p) {
    if (inherits(component, "Scale") || inherits(component, "Coord")) {
      component$radsun_default <- TRUE
    }
  }
  list(components = p, summary = s)
}

# Plotly retrains even identity-mapped colours. Pass fixed styles outside
# aes() so neither label nor border colours consume discrete palette slots.
fixed_layers <- function(role, geom, data, mapping, fields, ..., show.legend = FALSE) {
  keys <- lapply(data[fields], function(x) match(x, unique(x)))
  # Independent mapped styles can have thousands of theoretical combinations.
  # Split only on tuples actually present in the data.
  tuples <- do.call(paste, c(unname(keys), sep = ":"))
  groups <- split(data, match(tuples, unique(tuples)))
  unname(lapply(groups, function(rows) {
    style <- as.list(rows[1L, fields, drop = FALSE])
    do.call(radsun_geom, c(list(role, geom, rows, mapping, show.legend = show.legend, ...), style))
  }))
}

# Give every generated layer its own data and mappings. Parent plot aesthetics
# must not refer to columns that disappear during aggregation. Add hover text
# after construction because it is consumed by Plotly, not by static geoms.
radsun_geom <- function(role, geom, data, mapping = NULL, ...) {
  common <- ggplot2::aes(x = .data$x, y = .data$y)
  for (name in names(mapping)) common[[name]] <- mapping[[name]]
  layer <- geom(data = data, mapping = common, inherit.aes = FALSE, ...)
  layer$radsun_role <- role
  layer$mapping$text <- ggplot2::aes(text = .data$tooltip)$text
  layer
}

positive_scalar <- function(x, name, zero = FALSE) {
  if (!is_number(x) ||
      if (zero) x < 0 else x <= 0) {
    stop("`", name, "` must be a finite ", if (zero) "non-negative" else "positive",
         " number.", call. = FALSE)
  }
}

increasing_radii <- function(x, n, name, zero = FALSE) {
  if (!is.numeric(x) || !is.null(dim(x)) || length(x) != n || any(!is.finite(x)) ||
      (if (zero) any(x < 0) else any(x <= 0)) || any(diff(x) <= 0)) {
    stop("`", name, "` must contain ", n, " finite, ",
         if (zero) "non-negative" else "positive", ", increasing radii.",
         call. = FALSE)
  }
}

validate_colors <- function(x, name, scalar = FALSE) {
  if (!is.character(x) || !is.null(dim(x)) || !length(x) || anyNA(x) ||
      (scalar && length(x) != 1L)) {
    stop("`", name, "` must contain valid colour strings.", call. = FALSE)
  }
  tryCatch(grDevices::col2rgb(x), error = function(e) {
    stop("`", name, "` contains an invalid colour: ", conditionMessage(e), call. = FALSE)
  })
  invisible(NULL)
}

chart_colors <- function(colors, identifiers, name) {
  if (!is.null(names(colors))) {
    if (anyDuplicated(names(colors)) || !setequal(names(colors), identifiers)) {
      stop("`", name, "` names must match every identifier exactly once.", call. = FALSE)
    }
    colors <- colors[identifiers]
  }
  if (length(colors) != length(identifiers)) {
    stop("`", name, "` must provide one colour per identifier.", call. = FALSE)
  }
  validate_colors(colors, name)
  stats::setNames(colors, identifiers)
}

annular_sector <- function(a, b, r0, r1) {
  theta <- seq(a, b, length.out = max(24L, ceiling((b - a) * 60)))
  data.frame(x = c(r1 * sin(theta), r0 * sin(rev(theta))),
             y = c(r1 * cos(theta), r0 * cos(rev(theta))))
}

format_number <- function(x) format(signif(x, 5L), trim = TRUE, scientific = FALSE)

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

node_labels <- function(nodes, percent) {
  count <- paste0("n=", nodes$count)
  if (percent == "none") return(paste(nodes$label, count, sep = "\n"))
  prop <- nodes[[paste0(percent, "_proportion")]]
  paste(nodes$label, count, paste0(format_number(100 * prop), "%"), sep = "\n")
}

node_tooltips <- function(nodes, percent) {
  path <- html_escape(vapply(nodes$path, paste, "", collapse = " / "))
  text <- paste0("Category path: ", path, "<br>Root category: ",
                 html_escape(as.character(nodes$root)), "<br>Count: ", nodes$count)
  for (key in intersect(names(channel_keys), names(nodes))) {
    value <- nodes[[key]]
    if (is.numeric(value)) value <- format_number(value)
    text <- paste0(text, "<br>", key, ": ", html_escape(value))
  }
  if (percent == "none") return(text)
  denominator <- switch(percent, parent = nodes$parent_count, root = nodes$root_count,
                         global = nodes$total_count)
  paste0(text, "<br>Denominator (", percent, "): ", denominator,
         "<br>Proportion: ", format_number(100 * nodes[[paste0(percent, "_proportion")]]), "%")
}

sector_text_data <- function(nodes, radii, size, minimum, angle, panel_radius) {
  size <- rep_len(size, nrow(nodes))
  angle <- rep_len(angle, nrow(nodes))
  r0 <- radii[nodes$level]
  r1 <- radii[nodes$level + 1L]
  theta <- (nodes$start + nodes$end) / 2
  r <- (r0 + r1) / 2
  x <- r * sin(theta)
  y <- r * cos(theta)
  lines <- strsplit(nodes$display_label, "\n", fixed = TRUE)
  spacing <- if (is.null(nodes$lineheight)) 1.2 else nodes$lineheight
  w <- vapply(lines, function(v) max(0, nchar(v, type = "width")), 0) * .6
  h <- 1 + (lengths(lines) - 1) * spacing
  # Precompute rotated corners at unit size. Only shrink labels still too big.
  rot <- angle * pi / 180
  dx <- cbind(w, -w, w, -w) * panel_radius / 180
  dy <- cbind(h, h, -h, -h) * panel_radius / 180
  ux <- dx * cos(rot) - dy * sin(rot)
  uy <- dx * sin(rot) + dy * cos(rot)
  span <- (nodes$end - nodes$start) / 2 - .01
  pending <- which(nzchar(nodes$display_label) & size >= minimum)
  while (length(pending)) {
    i <- pending
    cx <- x[i] + ux[i, , drop = FALSE] * size[i]
    cy <- y[i] + uy[i, , drop = FALSE] * size[i]
    rho <- sqrt(cx^2 + cy^2)
    offsets <- (atan2(cx, cy) - theta[i] + pi) %% (2 * pi) - pi
    bad <- rho <= r0[i] + .015 | rho >= r1[i] - .015 | abs(offsets) >= span[i]
    i <- i[rowSums(bad) > 0]
    smaller <- size[i] * .9
    size[i] <- ifelse(smaller < size[i], smaller, 0)
    pending <- i[size[i] >= minimum]
  }
  i <- which(size >= minimum & nzchar(nodes$display_label))
  data.frame(index = i, x = x[i], y = y[i], label = nodes$display_label[i],
             size = size[i], tooltip = rep("", length(i)))
}
