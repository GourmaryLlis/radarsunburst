overlay_tooltip <- function(mark) {
  path <- html_escape(paste(mark$path[[1L]], collapse = " / "))
  title <- paste0(mark$geom, ": ", path, "<br>Position: ", mark$position)
  if (mark$geom == "polarboxplot") {
    return(paste0(title, "<br>Median: ", format_number(mark$middle),
                  "<br>Q1: ", format_number(mark$lower), "<br>Q3: ", format_number(mark$upper),
                  "<br>Whiskers: ", format_number(mark$whisker_min), " to ",
                  format_number(mark$whisker_max)))
  }
  if (!is.na(mark$stack)) title <- paste0(title, "<br>Stack: ", html_escape(mark$stack))
  paste0(title, "<br>Value: ", format_number(mark$value))
}

# Two cubic sides leave opposite ends of the sector arc and meet at the
# tip. Trace the base back along the ring with the same sampling as blocks.
petal_vertices <- function(m) {
  t <- seq(0, 1, length.out = 65L)
  cubic <- function(a, b) 3 * t * (1 - t) * ((1 - t) * a + t * b) + t^3
  progress <- cubic((1 - m$curvature) / 3, (2 + m$curvature) / 3)
  radial <- cubic(2 * m$bend / 3, (1 + 2 * m$bend) / 3)
  left <- m$tip * progress
  right <- 1 - (1 - m$tip) * progress
  span <- m$end - m$start
  base <- seq(m$end, m$start, length.out = max(24L, ceiling(span * 60)))[-1L]
  theta <- c(m$start + span * c(left, rev(right)[-1L]), base)
  side <- m$r0 + (m$r1 - m$r0) * radial
  r <- c(side, rev(side)[-1L], rep(m$r0, length(base)))
  data.frame(x = r * sin(theta), y = r * cos(theta))
}

overlay_arc <- function(a, b, r) {
  theta <- seq(a, b, length.out = max(12L, ceiling((b - a) * 60)))
  data.frame(x = r * sin(theta), y = r * cos(theta))
}

# Construct grouped polygons, paths and dots separately so fixed aesthetics
# do not consume the scales for either the radar or the sunburst.
overlay_vertices <- function(m, index) {
  tooltip <- overlay_tooltip(m)
  angle <- (m$start + m$end) / 2
  vertex <- function(xy, part, suffix = 1L) {
    xy$id <- paste(index, suffix)
    xy$tooltip <- tooltip
    xy$part <- part
    xy$shape <- match(m$shape, c("circle", "square", "diamond", "triangle")) + 20L
    for (field in c("fill", "color", "linewidth", "linetype", "alpha", "size")) {
      xy[[field]] <- m[[field]]
    }
    if (part == "dot") {
      xy$color <- m$point_color
      xy$fill <- m$point_fill
      xy$alpha <- m$point_alpha
      xy$linewidth <- m$point_stroke
      xy$linetype <- "solid"
    }
    xy
  }
  shaft <- function(r) vertex(data.frame(x = sin(angle) * r, y = cos(angle) * r), "line")
  dots <- function(r) vertex(data.frame(x = sin(angle) * r, y = cos(angle) * r), "dot")
  if (m$geom == "flower") return(vertex(petal_vertices(m), "face"))
  if (m$geom == "polarlollipop") return(rbind(shaft(c(m$r0, m$r1)), dots(m$r1)))
  body <- vertex(annular_sector(m$start, m$end, m$r0, m$r1), "face")
  if (m$geom != "polarboxplot") return(body)
  w <- overlay_radius(m, c(m$whisker_min, m$whisker_max))
  half <- (m$end - m$start) / 4
  cap <- function(i) vertex(overlay_arc(angle - half, angle + half, w[i]), "line", i + 2L)
  median <- vertex(overlay_arc(m$start, m$end, overlay_radius(m, m$middle)), "line", 5L)
  low <- shaft(c(w[1L], m$r0))
  high <- shaft(c(m$r1, w[2L]))
  high$id <- paste(index, 2L)
  parts <- rbind(body, low, high, cap(1L), cap(2L), median)
  outliers <- m$outliers[[1L]]
  if (length(outliers)) {
    points <- dots(overlay_radius(m, outliers))
    points$tooltip <- paste0(tooltip, "<br>Outlier: ", format_number(outliers))
    parts <- rbind(parts, points)
  }
  parts
}

# ggplot2 applies polygon alpha to the fill alone, while ggplotly also
# applies it to the outline. Encode it once in the colours for both.
overlay_colour <- function(colour, alpha) {
  rgba <- grDevices::col2rgb(colour, alpha = TRUE)
  grDevices::rgb(rgba[1L, ], rgba[2L, ], rgba[3L, ], round(rgba[4L, ] * alpha),
                 maxColorValue = 255)
}

overlay_layers <- function(marks, extent) {
  layers <- list()
  for (i in unique(marks$layer)) {
    idx <- which(marks$layer == i)
    role <- marks$geom[idx[1L]]
    xy <- do.call(rbind, lapply(idx, function(j) overlay_vertices(marks[j, , drop = FALSE], j)))
    xy$colour <- overlay_colour(xy$color, xy$alpha)
    xy$fill <- overlay_colour(xy$fill, xy$alpha)
    xy$linewidth[xy$linetype == "blank"] <- 0
    stroke <- c("colour", "linewidth", "linetype")
    mapping <- ggplot2::aes(group = .data$id)
    for (part in unique(xy$part)) {
      d <- xy[xy$part == part, , drop = FALSE]
      component <- switch(part,
        face = fixed_layers(role, ggplot2::geom_polygon, d, mapping, c("fill", stroke)),
        line = fixed_layers(role, ggplot2::geom_path, d, mapping, stroke),
        dot = {
          d$stroke <- d$linewidth
          fixed_layers(role, ggplot2::geom_point, d, NULL,
                       c("fill", "colour", "size", "stroke", "shape"))
        })
      layers <- c(layers, component)
    }
    if (any(marks$zero_line[idx])) layers <- c(layers, zero_layer(marks[idx, , drop = FALSE], extent))
  }
  layers
}

# Join touching arcs at a common radius so dashed lines have no seams
# between neighbouring sectors. Aligned scales use the full chart span.
zero_layer <- function(marks, extent) {
  d <- marks[!duplicated(marks$id), , drop = FALSE]
  if (d$align_zero[1L] || (d$position[1L] == "inner_out" && length(unique(d$baseline)) == 1L)) {
    d <- d[1L, , drop = FALSE]
    d$raw_start <- extent[1L]
    d$raw_end <- extent[2L]
  }
  d <- d[order(d$raw_start), , drop = FALSE]
  separate <- abs(diff(d$baseline)) > 1e-10 |
    abs(d$raw_start[-1L] - d$raw_end[-nrow(d)]) > 1e-10
  pieces <- split(seq_len(nrow(d)), cumsum(c(TRUE, separate)))
  xy <- do.call(rbind, lapply(pieces, function(i) {
    vertices <- overlay_arc(d$raw_start[min(i)], d$raw_end[max(i)], d$baseline[i[1L]])
    vertices$id <- i[1L]
    vertices$tooltip <- ""
    vertices
  }))
  list(radsun_geom("zero_line", ggplot2::geom_path, xy, ggplot2::aes(group = .data$id),
                   colour = overlay_colour(d$zero_color[1L], d$zero_alpha[1L]),
                   linewidth = d$zero_linewidth[1L], linetype = d$zero_linetype[1L],
                   show.legend = FALSE))
}
