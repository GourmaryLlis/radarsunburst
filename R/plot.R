#' Draw a radar chart surrounded by a counted sunburst
#'
#' By default, each first-level sector supplies an axis at its angular
#' midpoint, and each metric column supplies a line and its translucent fill.
#' Root sectors touch the radar boundary. An explicit group selects the legacy
#' evenly spaced layout. This wrapper adds a default theme.
#'
#' @inheritParams radar_sunburst_data
#' @param ... Additional arguments passed to [geom_radsun()], including
#'   stat, radius, style, radar_limits, colours and label controls.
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
#' radar_sunburst(scores, c("A", "B"), hierarchy = "subject", stat = "max")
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
    args <- c(names(formals(radar_sunburst_data)), "rules")
    summary <- do.call(compute_summary, params[args])
  }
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
                         polar_grid, style_defaults) {
  z <- style_defaults
  polar_grid <- match.arg(polar_grid, c("auto", "arc", "full"))
  metrics <- s$metrics
  hierarchy <- s$hierarchy
  aligned <- s$layout == "root"
  pure <- s$stat == "echofalse"
  if (is.null(label_format)) label_format <- if (aligned) "name" else "root"
  percent <- match.arg(label_format, c("name", "none", "root", "parent", "global"))
  if (polar_grid == "auto" && !is.null(z$polar_grid)) polar_grid <- z$polar_grid
  positive_scalar(radar_gap, "radar_gap", zero = TRUE)
  positive_scalar(label_lineheight, "label_lineheight")
  validate_colors(border_colour, "border_colour", scalar = TRUE)
  if (!is.logical(show_metric_labels) || length(show_metric_labels) != 1L ||
      is.na(show_metric_labels)) {
    stop("`show_metric_labels` must be TRUE or FALSE.", call. = FALSE)
  }
  positive_scalar(radar_radius, "radar_radius")
  for (name in c("label_size", "metric_label_size", "min_label_size", "point_size")) {
    positive_scalar(get(name), name)
  }
  for (name in c("line_width", "border_width")) positive_scalar(get(name), name, zero = TRUE)
  if (!is.numeric(fill_alpha) || length(fill_alpha) != 1L ||
      !is.finite(fill_alpha) || fill_alpha < 0 || fill_alpha > 1) {
    stop("`fill_alpha` must be a finite number between 0 and 1.", call. = FALSE)
  }
  if (!is.numeric(label_angle) || length(label_angle) != 1L ||
      !is.finite(label_angle) || abs(label_angle) > 90) {
    stop("`label_angle` must be a finite number between -90 and 90.", call. = FALSE)
  }
  if (!is.character(label_family) || length(label_family) != 1L || is.na(label_family)) {
    stop("`label_family` must be one non-missing character string.", call. = FALSE)
  }
  if (aligned && (!is.null(metric_ring) || show_metric_labels)) {
    stop("Root sectors already label the radar axes. Omit `metric_ring` and ",
         "`show_metric_labels`.", call. = FALSE)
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
  if (is.null(sunburst_radii)) {
    sunburst_radii <- start + seq.int(0, length(hierarchy)) * 0.55
  }
  increasing_radii(sunburst_radii, length(hierarchy) + 1L, "sunburst_radii", zero = pure)
  if (aligned && !isTRUE(all.equal(sunburst_radii[1L], start))) {
    stop("The first `sunburst_radii` boundary must equal ", start, ".", call. = FALSE)
  }
  if (!aligned && sunburst_radii[1L] <= ring_end) {
    stop("`sunburst_radii` must lie outside ",
         if (is.null(metric_ring)) "`radar_radius`." else "`metric_ring`.", call. = FALSE)
  }
  blocks_colors <- chart_colors(blocks_colors, s$root_order, "blocks_colors")
  if (nrow(s$radar)) {
    if (is.null(metric_labels)) metric_labels <- metrics
    if (!is.character(metric_labels) || length(metric_labels) != length(metrics) ||
        anyNA(metric_labels) || any(!nzchar(metric_labels))) {
      stop("`metric_labels` must contain one non-empty label per metric.", call. = FALSE)
    }
    if (aligned) {
      if (is.null(metric_colors) && is.null(group_colors)) {
        metric_colors <- grDevices::hcl.colors(length(metrics), "Dark 2")
      }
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
  validate_colors(label_colour, "label_colour", scalar = TRUE)
  validate_colors(metric_label_colour, "metric_label_colour", scalar = TRUE)
  lim <- s$radar_limits
  if (nrow(s$radar)) {
    if (is.null(ticks)) {
      ticks <- pretty(lim, n = 5L)
      ticks <- sort(unique(c(lim[1L], ticks[ticks > lim[1L] & ticks <= lim[2L]])))
      # Match the conservative 180 mm panel estimate used by sector labels.
      # Preserve the lower bound even when a nearby pretty tick is zero.
      minimum_gap <- 2.5 * 1.3 * 2 * max(sunburst_radii) / 180
      chosen <- ticks[1L]
      for (tick in ticks[-1L]) {
        distance <- radar_radius * (tick - utils::tail(chosen, 1L)) / diff(lim)
        if (distance >= minimum_gap) chosen <- c(chosen, tick)
      }
      ticks <- chosen
    }
    if (!is.numeric(ticks) || !length(ticks) || any(!is.finite(ticks)) ||
        any(ticks < lim[1L] | ticks > lim[2L]) || anyDuplicated(ticks)) {
      stop("`ticks` must be distinct finite numbers within `radar_limits`.", call. = FALSE)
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
  nodes <- style_nodes(nodes, rules$nodes)
  shapes <- lapply(seq_len(nrow(nodes)), function(i) {
    xy <- annular_sector(nodes$start[i], nodes$end[i],
                         sunburst_radii[nodes$level[i]],
                         sunburst_radii[nodes$level[i] + 1L])
    xy$id <- nodes$id[i]
    xy$root <- nodes$root[i]
    xy$tooltip <- nodes$tooltip[i]
    xy$fill <- nodes$fill[i]
    xy
  })
  plain <- all(nodes$margin == "all" & nodes$border == border_colour &
                 nodes$linewidth == border_width & nodes$linetype == "solid")
  p <- list()
  edge <- if (plain && border_width > 0) border_colour else NA
  fixed <- !is.na(nodes$fill)
  if (any(!fixed)) {
    depth <- if (is.null(z$fade)) rep(1L, nrow(nodes)) else nodes$level
    groups <- split(which(!fixed), depth[!fixed])
    p <- unname(lapply(groups, function(idx) {
      opacity <- if (is.null(z$fade)) 1 else max(.45, 1 - z$fade * (depth[idx[1]] - 1))
      radsun_geom("blocks", ggplot2::geom_polygon, do.call(rbind, shapes[idx]),
        ggplot2::aes(group = .data$id, fill = .data$root), colour = edge, linewidth = border_width,
        alpha = opacity, show.legend = if (depth[idx[1]] == min(depth[!fixed])) NA else FALSE)
    }))
  }
  if (any(fixed)) {
    p <- c(p, fixed_layers("blocks", ggplot2::geom_polygon, do.call(rbind, shapes[fixed]),
      ggplot2::aes(group = .data$id), "fill", colour = edge, linewidth = border_width))
  }
  p <- c(p, list(ggplot2::scale_fill_manual(values = blocks_colors, breaks = s$root_order,
                                            name = ggplot2::waiver(), drop = FALSE)))
  if (!plain && any(nodes$margin != "none")) {
    edges <- do.call(rbind, lapply(seq_along(shapes), function(i) {
      sector_border(shapes[[i]], nodes[i, ])
    }))
    if (NROW(edges)) {
      p <- c(p, fixed_layers("borders", ggplot2::geom_path, edges,
        ggplot2::aes(group = .data$id), c("colour", "linewidth", "linetype")))
    }
  }
  labels <- sector_text_data(nodes, sunburst_radii, nodes$size, min_label_size,
                             nodes$angle, max(sunburst_radii))
  if (nrow(labels)) {
    fields <- c("color", "family", "fontface", "hjust", "vjust", "angle", "lineheight", "alpha")
    labels <- cbind(labels, nodes[labels$index, fields, drop = FALSE])
    p <- c(p, fixed_layers("labels", ggplot2::geom_text, labels,
      ggplot2::aes(label = .data$label, size = .data$size, family = .data$family,
                   fontface = .data$fontface, angle = .data$angle, hjust = .data$hjust,
                   vjust = .data$vjust, lineheight = .data$lineheight), c("color", "alpha")))
  }
  outer <- utils::tail(sunburst_radii, 1L) * 1.07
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
      metric_text <- sector_text_data(metric_nodes, metric_ring, metric_label_size,
                                       min_label_size, 0, max(sunburst_radii))
      if (isTRUE(show_metric_labels) && nrow(metric_text)) {
        p <- c(p, list(radsun_geom("metric_labels", ggplot2::geom_text, metric_text,
          ggplot2::aes(label = .data$label, size = .data$size),
          colour = metric_label_colour, family = label_family, fontface = "bold",
          show.legend = FALSE)))
      }
    }
    closed <- c(seq_along(angles), if (circle) 1L)
    radius <- function(x) radar_radius * (x - lim[1L]) / diff(lim)
    curved <- !circle || polar_grid != "auto"
    extent <- if (polar_grid == "full") pi else s$span / 2
    theta <- if (curved) seq(-extent, extent, length.out = 241L) else angles[closed]
    grid_ticks <- if (curved) unique(c(ticks, lim[2L])) else ticks
    grid <- do.call(rbind, lapply(seq_along(grid_ticks), function(i) {
      data.frame(x = radius(grid_ticks[i]) * sin(theta), y = radius(grid_ticks[i]) * cos(theta),
                 id = i, tooltip = "")
    }))
    axes <- data.frame(x = 0, y = 0, xend = radar_radius * sin(angles),
                       yend = radar_radius * cos(angles), tooltip = "")
    p <- c(p, list(radsun_geom("grid", ggplot2::geom_path, grid, ggplot2::aes(group = .data$id),
                                colour = z$grid_colour, linewidth = z$grid_width, show.legend = FALSE),
      radsun_geom("axes", ggplot2::geom_segment, axes,
        ggplot2::aes(xend = .data$xend, yend = .data$yend),
        colour = z$axis_colour, linewidth = z$axis_width, show.legend = FALSE)))
    if (!circle) {
      edges <- c(-1, 1) * s$span / 2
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
        fills <- chart_colors(metric_fill, s$group_order, "metric_fill")
        polygons$fill <- unname(fills[as.character(polygons$series)])
        p <- c(p, fixed_layers("area", ggplot2::geom_polygon, polygons, area, "fill",
                              linewidth = 0, alpha = fill_alpha))
      }
    }
    p <- c(p, list(radsun_geom("lines", ggplot2::geom_path, radar_paths,
        ggplot2::aes(group = .data$series, colour = .data$series),
        linewidth = line_width),
      radsun_geom("points", ggplot2::geom_point, radar_points, ggplot2::aes(colour = .data$series),
                           size = point_size),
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
    spoke <- if (circle) 0 else -s$span / 2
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
  width <- if (circle) outer else outer * sin(s$span / 2)
  lower <- if (circle) -outer else -0.10 * outer
  if (polar_grid == "full" && nrow(s$radar)) {
    width <- max(width, radar_radius * 1.07)
    lower <- min(lower, -1.07 * radar_radius)
  }
  if (!circle) width <- width + .06 * outer
  p <- c(p, list(ggplot2::scale_size_identity(),
    ggplot2::coord_fixed(xlim = c(-width, width),
                         ylim = c(lower, outer),
                         expand = FALSE, clip = "off"),
    ggplot2::labs(x = NULL, y = NULL, fill = "Categories")))
  if (nrow(s$radar)) {
    p <- c(p, list(ggplot2::labs(colour = if (aligned) "Series" else "Radar groups")))
  }
  for (component in p) {
    if (inherits(component, "ScaleDiscrete") || inherits(component, "Coord")) {
      component$radsun_default <- TRUE
    }
  }
  list(components = p, summary = s)
}

# Plotly retrains even identity-mapped colours. Pass fixed styles outside
# aes() so neither label nor border colours consume discrete palette slots.
fixed_layers <- function(role, geom, data, mapping, fields, ...) {
  keys <- lapply(data[fields], function(x) match(x, unique(x)))
  groups <- split(data, interaction(keys, drop = TRUE))
  unname(lapply(groups, function(rows) {
    style <- as.list(rows[1L, fields, drop = FALSE])
    do.call(radsun_geom, c(list(role, geom, rows, mapping, show.legend = FALSE, ...), style))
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
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      if (zero) x < 0 else x <= 0) {
    stop("`", name, "` must be a finite ", if (zero) "non-negative" else "positive",
         " number.", call. = FALSE)
  }
}

increasing_radii <- function(x, n, name, zero = FALSE) {
  if (!is.numeric(x) || length(x) != n || any(!is.finite(x)) ||
      (if (zero) any(x < 0) else any(x <= 0)) || any(diff(x) <= 0)) {
    stop("`", name, "` must contain ", n, " finite, positive, increasing radii.",
         call. = FALSE)
  }
}

validate_colors <- function(x, name, scalar = FALSE) {
  if (!is.character(x) || !length(x) || anyNA(x) ||
      (scalar && length(x) != 1L)) {
    stop("`", name, "` must contain valid colour strings.", call. = FALSE)
  }
  tryCatch(grDevices::col2rgb(x), error = function(e) {
    stop("`", name, "` contains an invalid colour: ", conditionMessage(e), call. = FALSE)
  })
  invisible(NULL)
}

chart_colors <- function(colors, identifiers, name) {
  if (is.null(colors)) colors <- grDevices::hcl.colors(length(identifiers), "Dark 3")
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
  path <- vapply(nodes$path, function(x) paste(html_escape(x), collapse = " / "), character(1L))
  text <- paste0("Category path: ", path, "<br>Root category: ",
                 html_escape(as.character(nodes$root)), "<br>Count: ", nodes$count)
  if (percent == "none") return(text)
  denominator <- switch(percent, parent = nodes$parent_count, root = nodes$root_count,
                         global = nodes$total_count)
  paste0(text, "<br>Denominator (", percent, "): ", denominator,
         "<br>Proportion: ", format_number(100 * nodes[[paste0(percent, "_proportion")]]), "%")
}

sector_text_data <- function(nodes, radii, size, minimum, angle, panel_radius) {
  size <- rep_len(size, nrow(nodes))
  angle <- rep_len(angle, nrow(nodes))
  output <- lapply(seq_len(nrow(nodes)), function(i) {
    r0 <- radii[nodes$level[i]]
    r1 <- radii[nodes$level[i] + 1L]
    theta <- (nodes$start[i] + nodes$end[i]) / 2
    r <- (r0 + r1) / 2
    x <- r * sin(theta)
    y <- r * cos(theta)
    if (!nzchar(nodes$display_label[i])) return(NULL)
    lines <- strsplit(nodes$display_label[i], "\n", fixed = TRUE)[[1L]]
    # Device-independent, conservative text bounds at a 180 mm panel diameter.
    # Actual font metrics vary; crowded charts should be inspected at export size.
    units_per_mm <- 2 * panel_radius / 180
    fitted <- size[i]
    fits <- function(text_size) {
      half_width <- max(nchar(lines, type = "width")) * text_size * 0.60 * units_per_mm / 2
      spacing <- if (is.null(nodes$lineheight)) 1.2 else nodes$lineheight[i]
      half_height <- (1 + (length(lines) - 1) * spacing) * text_size * units_per_mm / 2
      corners <- expand.grid(x = c(-half_width, half_width), y = c(-half_height, half_height))
      rotation <- angle[i] * pi / 180
      cx <- x + corners$x * cos(rotation) - corners$y * sin(rotation)
      cy <- y + corners$x * sin(rotation) + corners$y * cos(rotation)
      rho <- sqrt(cx^2 + cy^2)
      offsets <- (atan2(cx, cy) - theta + pi) %% (2 * pi) - pi
      all(rho > r0 + 0.015 & rho < r1 - 0.015) &&
        all(abs(offsets) < (nodes$end[i] - nodes$start[i]) / 2 - 0.01)
    }
    while (fitted >= minimum && !fits(fitted)) fitted <- fitted * 0.9
    if (fitted < minimum) return(NULL)
    data.frame(index = i, x = x, y = y, label = nodes$display_label[i], size = fitted, tooltip = "")
  })
  result <- do.call(rbind, output)
  if (is.null(result)) data.frame() else result
}
