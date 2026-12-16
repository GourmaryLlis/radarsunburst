# One vertex table for the entire chart, outer arc then reversed inner arc.
block_vertices <- function(nodes, radii) {
  count <- pmax(24L, ceiling((nodes$end - nodes$start) * 60))
  i <- rep(seq_len(nrow(nodes)), 2 * count)
  j <- sequence(2 * count) - 1
  outside <- j < count[i]
  fraction <- ifelse(outside, j, 2 * count[i] - 1 - j) / (count[i] - 1)
  theta <- nodes$start[i] + fraction * (nodes$end[i] - nodes$start[i])
  r <- radii[nodes$level[i] + outside]
  data.frame(x = r * sin(theta), y = r * cos(theta), index = i, id = nodes$id[i],
             root = nodes$root[i], tooltip = nodes$tooltip[i])
}

# Register the extra colour channel after geom construction. The border is
# resolved after scales, independently of the discrete radar colour legend.
map_border <- function(layer) {
  # Guide matching also checks the geom's declared aesthetics. Extend this
  # layer only, leaving ordinary ggplot2 polygons and paths unchanged.
  geom <- layer$geom
  layer$geom <- ggplot2::ggproto(NULL, geom,
    default_aes = c(geom$default_aes, ggplot2::aes(sunburst_colour = NA)))
  layer$show.legend <- c(colour = FALSE)
  layer$mapping$sunburst_colour <- ggplot2::aes(x = .data$sunburst_colour)$x
  layer$mapping$colour <- ggplot2::aes(colour = ggplot2::after_scale(
    if (exists("sunburst_colour", inherits = TRUE)) .data$sunburst_colour else NA_character_
  ))$colour
  layer
}

block_layers <- function(nodes, radii, palette, border, width, z, titles, updates) {
  xy <- block_vertices(nodes, radii)
  for (key in names(titles)) xy[[key]] <- nodes[[key]][xy$index]
  fill <- !is.null(titles$sunburst_fill)
  alpha <- !is.null(titles$sunburst_alpha)
  colour <- !is.null(titles$sunburst_colour)
  fixed_border <- names(Filter(function(x) is.list(x) && !is.null(x$border), updates))
  plain <- all(nodes$margin == "all" & nodes$border == border &
               nodes$linewidth == width & nodes$linetype == "solid") && !length(fixed_border)
  depth <- if (!alpha && !is.null(z$fade)) nodes$level else rep(1L, nrow(nodes))
  groups <- split(seq_len(nrow(nodes)), list(depth, match(nodes$fill, unique(nodes$fill))),
                  drop = TRUE)
  layers <- list()
  for (idx in groups) {
    i <- idx[1L]
    fixed <- !is.na(nodes$fill[i])
    mapping <- ggplot2::aes(group = .data$id)
    args <- list(linewidth = width)
    if (!plain || width == 0) args$colour <- NA else if (!colour) args$colour <- border
    if (fixed) args$fill <- nodes$fill[i] else {
      mapping$fill <- if (fill) ggplot2::aes(fill = .data$sunburst_fill)$fill else
        ggplot2::aes(fill = .data$root)$fill
    }
    if (alpha) mapping$alpha <- ggplot2::aes(alpha = .data$sunburst_alpha)$alpha else {
      args$alpha <- if (is.null(z$fade)) 1 else max(.45, 1 - z$fade * (depth[i] - 1))
    }
    data <- if (length(groups) == 1L) xy else xy[xy$index %in% idx, , drop = FALSE]
    args$show.legend <- if (depth[i] == min(depth) || fill || alpha || colour) NA else FALSE
    layer <- do.call(radsun_geom, c(list("blocks", ggplot2::geom_polygon, data, mapping), args))
    if (plain && colour && width > 0) layer <- map_border(layer)
    layers <- c(layers, list(layer))
  }
  if (!fill) {
    layers <- c(layers, list(ggplot2::scale_fill_manual(values = palette, breaks = levels(nodes$root),
                                                       name = ggplot2::waiver(), drop = FALSE)))
  }
  if (alpha) layers <- c(layers, list(ggplot2::labs(alpha = titles$sunburst_alpha)))
  if (colour && any(nodes$margin != "none" & nodes$linewidth > 0 & !nodes$id %in% fixed_border)) {
    scale <- if (is.numeric(nodes$sunburst_colour)) sunburst_color_gradient() else
      ggplot2::scale_colour_hue(aesthetics = "sunburst_colour")
    layers <- c(layers, list(scale, ggplot2::labs(sunburst_colour = titles$sunburst_colour)))
  }
  if (!plain && any(nodes$margin != "none")) {
    parts <- split(xy, factor(xy$index, levels = seq_len(nrow(nodes))))
    edges <- do.call(rbind, lapply(seq_along(parts), function(i) {
      sector_border(parts[[i]], nodes[i, ])
    }))
    if (NROW(edges)) {
      mapped <- colour & !edges$node %in% fixed_border
      for (use in unique(mapped)) {
        rows <- edges[mapped == use, ]
        fields <- c("linewidth", "linetype")
        if (use) rows$sunburst_colour <- nodes$sunburst_colour[match(rows$node, nodes$id)] else
          fields <- c(fields, "colour")
        paths <- fixed_layers("borders", ggplot2::geom_path, rows,
                              ggplot2::aes(group = .data$id), fields,
                              show.legend = if (use) NA else FALSE)
        if (use) paths <- lapply(paths, map_border)
        layers <- c(layers, paths)
      }
    }
  }
  layers
}
