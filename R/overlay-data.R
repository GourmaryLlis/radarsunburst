# Resolve each input row once at each occupied level. Matching on the parent
# index keeps identically named siblings in different branches independent.
overlay_groups <- function(s, data) {
  nodes <- s$nodes
  parent <- match(nodes$parent_id, nodes$id, nomatch = 0L)
  last <- integer(nrow(data))
  rows <- vector("list", nrow(nodes))
  depth <- nodes$level
  for (level in seq_len(max(depth))) {
    field <- s$hierarchy[level]
    labels <- identifiers(data[[field]], field)
    at <- which(!is.na(labels) & nzchar(labels))
    idx <- which(nodes$level == level)
    key <- paste(parent[idx], nodes$label[idx], sep = ":")
    node <- match(paste(last[at], labels[at], sep = ":"), key)
    rows[idx] <- unname(split(at, factor(node, levels = seq_along(idx))))
    last[at] <- idx[node]
  }
  end <- nodes$end
  for (i in order(nodes$level, decreasing = TRUE)) {
    j <- parent[i]
    if (j) {
      depth[j] <- max(depth[j], depth[i])
      end[j] <- min(end[j], nodes$start[i])
    }
  }
  list(all = rows, terminal = split(seq_len(nrow(data)), factor(last, levels = seq_len(nrow(nodes)))),
       end = end, depth = depth)
}

polar_column <- function(mapping, key, data) {
  expr <- rlang::get_expr(mapping)
  val <- tryCatch({
    if (rlang::is_string(expr)) {
      if (!expr %in% names(data)) stop("Unknown column ", expr, ".")
      data[[expr]]
    } else rlang::eval_tidy(mapping, data = data)
  }, error = function(e) {
    stop("Cannot evaluate ", key, " (", rlang::as_label(expr), "): ", conditionMessage(e),
         call. = FALSE)
  })
  if (!is.null(dim(val)) || length(val) != nrow(data)) {
    stop("`", key, "` needs one value per input row.", call. = FALSE)
  }
  if (key == "polar_stack") {
    val <- identifiers(val, key)
    bad <- is.na(val) | !nzchar(val)
    if (any(bad)) stop("Missing or blank stack at rows: ", invalid_rows(bad), ".", call. = FALSE)
  } else {
    if (!is.numeric(val) || is.complex(val)) stop("`polar_value` must be numeric.", call. = FALSE)
    if (any(!is.finite(val))) {
      stop("Non-finite polar_value at rows: ", invalid_rows(!is.finite(val)), ".", call. = FALSE)
    }
  }
  val
}

polar_inputs <- function(layer, inherited, data, s, series) {
  mapping <- inherited
  mapping[names(layer$mapping)] <- layer$mapping
  field <- mapping$polar_value
  if (is.null(field) && length(s$metrics) && s$metrics[1L] %in% names(data)) field <- s$metrics[1L]
  if (is.null(field) && layer$kind == "polarboxplot") {
    stop("geom_polarboxplot() needs aes(value = ...) or a numeric metric.", call. = FALSE)
  }
  if (is.null(field)) {
    value <- rep(1, nrow(data))
    metric <- "count"
  } else {
    value <- polar_column(field, "polar_value", data)
    expr <- rlang::get_expr(field)
    metric <- if (rlang::is_string(expr)) expr else rlang::as_label(expr)
  }
  stacks <- fills <- NULL
  stacked <- layer$kind == "polarstackbar"
  if (stacked) {
    if (is.null(mapping$polar_stack)) {
      stop("geom_polarstackbar() needs aes(stack = ...) or aes(polar_stack = ...).", call. = FALSE)
    }
    stacks <- polar_column(mapping$polar_stack, "polar_stack", data)
    groups <- unique(stacks)
    fills <- layer$options$stack_fills
    fills <- if (is.null(fills)) theme_palette(series, groups) else
      chart_colors(fills, groups, "stack_fills")
  }
  list(data = data, value = value, metric = metric, stack = stacks, fills = fills,
       default = if (is.null(field)) "n" else if (stacked) "sum" else "mean")
}

polar_stat <- function(input, rows, path, stat) {
  method <- axis_statistic(if (is.null(stat)) input$default else stat)
  x <- input$value[rows]
  value <- tryCatch({
    if (method$name == "custom") {
      context <- names(formals(method$fun))[-1L]
      extra <- list(path = path, root = path[1L], metric = input$metric)
      if ("data" %in% context) extra$data <- input$data[rows, , drop = FALSE]
      do.call(method$fun, c(list(x), extra[intersect(names(extra), context)]))
    } else method$fun(x)
  }, error = function(e) {
    stop("Statistic failed for path ", paste(path, collapse = " / "), ", metric ",
         input$metric, ": ", conditionMessage(e), call. = FALSE)
  })
  if (!is_number(value)) {
    stop("`stat` must return one finite number for path ", paste(path, collapse = " / "),
         ", metric ", input$metric, ". Check sample size and statistic domain.", call. = FALSE)
  }
  unname(value)
}

polar_measure <- function(kind, input, rows, path, style) {
  lower <- middle <- upper <- whisker_min <- whisker_max <- NA_real_
  outliers <- numeric()
  stack <- NA_character_
  from <- 0
  if (kind == "polarboxplot") {
    x <- input$value[rows]
    q <- stats::quantile(x, c(.25, .5, .75), names = FALSE)
    lower <- from <- q[1L]
    middle <- value <- q[2L]
    upper <- to <- q[3L]
    fence <- style$coef * (upper - lower)
    outside <- x < lower - fence | x > upper + fence
    # With a tiny coefficient all observations can lie outside the hinges.
    whisker_min <- min(lower, x[!outside])
    whisker_max <- max(upper, x[!outside])
    if (style$outliers) outliers <- x[outside]
  } else if (kind == "polarstackbar") {
    groups <- split(rows, factor(input$stack[rows], levels = names(input$fills)), drop = TRUE)
    stack <- names(groups)
    value <- vapply(groups, polar_stat, numeric(1L), input = input, path = path,
                    stat = style$stat, USE.NAMES = FALSE)
    to <- ifelse(value < 0, cumsum(pmin(value, 0)), cumsum(pmax(value, 0)))
    from <- to - value
  } else {
    value <- to <- if (is.null(style$value)) polar_stat(input, rows, path, style$stat) else style$value
  }
  result <- data.frame(value, from, to, stack, lower, middle, upper, whisker_min, whisker_max)
  result$outliers <- rep(list(outliers), nrow(result))
  result
}

polar_positions <- function(kind, options, nodes, groups) {
  if (kind == "flower") {
    levels <- options$levels
    if (identical(levels, "all")) levels <- unique(nodes$level)
    if (!all(levels %in% nodes$level)) {
      stop("Flower `levels` must refer to occupied rings. Available: ",
           paste(sort(unique(nodes$level)), collapse = ", "), ".", call. = FALSE)
    }
    return(stats::setNames(list(which(nodes$level %in% levels)), options$origin))
  }
  positions <- list()
  roots <- which(nodes$level == 1L)
  if (options$inner_in) positions$inner_in <- roots
  if (options$inner_out) positions$inner_out <- roots
  if (options$outer_out) positions$outer_out <- which(lengths(groups$terminal) > 0L)
  positions
}

polar_span <- function(position, style, node, s, depth) {
  hole <- s$inner_radius
  edge <- function(level) s$sunburst_radii[level + 1L]
  start <- switch(position,
    center = 0, inner_out = 0, inner_in = hole,
    rim = edge(if (style$allow_overlap) node$level else depth),
    outer_out = edge(if (style$align_zero) max(s$nodes$level) else node$level))
  height <- style$height
  if (position == "center") {
    if (is.null(height)) height <- if (style$allow_overlap) edge(node$level) else hole
    if (!style$allow_overlap) height <- min(height, hole)
  } else if (position %in% c("inner_in", "inner_out")) {
    if (is.null(height)) height <- hole
    if (height > hole) stop("Inner `height` must fit inside `inner_radius`.", call. = FALSE)
  } else if (is.null(height)) height <- .55
  if (height <= 0) {
    stop("Reserve a positive `inner_radius` for centre marks or choose an outside position.",
         call. = FALSE)
  }
  if (!is.finite(start + height)) stop("Radial extent overflows. Reduce `height`.", call. = FALSE)
  list(start = start, height = height)
}

overlay_marks <- function(layer, index, input, groups, s, palette) {
  kind <- layer$kind
  opts <- layer$options
  positions <- polar_positions(kind, opts, s$nodes, groups)
  results <- list()
  for (position in names(positions)) {
    terminal <- position == "outer_out"
    for (i in positions[[position]]) {
      node <- s$nodes[i, , drop = FALSE]
      style <- opts
      custom <- layer$paths[[node$id]]
      style[names(custom)] <- custom
      if (!style$show) next
      rows <- if (terminal) groups$terminal[[i]] else groups$all[[i]]
      path <- node$path[[1L]]
      m <- polar_measure(kind, input, rows, path, style)
      span <- polar_span(position, style, node, s, groups$depth[i])
      end <- if (terminal) groups$end[i] else node$end
      trim <- (1 - style$width) * (end - node$start) / 2
      fill <- style$fill
      if (is.null(fill)) {
        fill <- if (kind == "polarstackbar") unname(input$fills[m$stack]) else palette[[node$root]]
      }
      mark <- data.frame(layer = index, geom = kind, position = position, id = node$id,
                         level = node$level, n = length(rows), start = node$start + trim,
                         end = end - trim, origin = span$start, height = span$height,
                         fill = rep_len(fill, nrow(m)), color = style$color, linewidth = style$linewidth,
                         linetype = style$linetype, alpha = style$alpha, width = style$width,
                         stringsAsFactors = FALSE)
      for (key in c("curvature", "tip", "bend", "size")) {
        mark[[key]] <- if (is.null(style[[key]])) NA_real_ else style[[key]]
      }
      mark$path <- rep(list(path), nrow(mark))
      results[[length(results) + 1L]] <- cbind(mark, m)
    }
  }
  d <- do.call(rbind, results)
  values <- if (kind == "polarboxplot") {
    c(d$whisker_min, d$whisker_max, unlist(d$outliers))
  } else if (kind == "polarstackbar" && NROW(d)) c(0, d$from, d$to) else d$value
  limits <- radial_limits(values, opts$ylim, opts$ymin, opts$ymax, include_zero = TRUE)
  if (!NROW(d)) return(NULL)
  d$ymin <- limits[1L]
  d$ymax <- limits[2L]
  zero <- max(limits[1L], min(0, limits[2L]))
  if (kind == "flower") zero <- limits[1L]
  if (!kind %in% c("polarboxplot", "polarstackbar")) d$from <- zero
  # Reserve room for the negative part of the tallest outer mark. A shorter
  # custom height must still place zero on the same circle.
  outer <- d$position == "outer_out"
  if (any(outer) && opts$align_zero) {
    fraction <- (zero - limits[1L]) / diff(limits)
    d$origin[outer] <- d$origin[outer] + fraction * (max(d$height[outer]) - d$height[outer])
  }
  d$baseline <- overlay_radius(d, zero)
  d$r0 <- overlay_radius(d, d$from)
  d$r1 <- overlay_radius(d, d$to)
  fraction <- if (kind == "flower") d$tip else .5
  angle <- d$start + (d$end - d$start) * fraction
  r <- if (kind == "polarboxplot") overlay_radius(d, d$middle) else d$r1
  d$x <- r * sin(angle)
  d$y <- r * cos(angle)
  d
}

overlay_radius <- function(mark, value) {
  distance <- (value - mark$ymin) / (mark$ymax - mark$ymin) * mark$height
  mark$origin + ifelse(mark$position == "inner_in", -1, 1) * distance
}

overlay_data <- function(layers, s, data, mapping, palette, series) {
  groups <- overlay_groups(s, data)
  marks <- lapply(seq_along(layers), function(i) {
    layer <- layers[[i]]
    input <- polar_inputs(layer, mapping, data, s, series)
    overlay_marks(layer, i, input, groups, s, palette)
  })
  result <- do.call(rbind, marks)
  if (is.null(result)) return(data.frame())
  rownames(result) <- NULL
  result
}
