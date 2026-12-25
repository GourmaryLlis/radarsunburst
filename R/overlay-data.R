# Resolve each input row once at each occupied level. Matching on the parent
# index keeps identically named siblings in different branches independent.
overlay_groups <- function(s, data, fields = s$hierarchy) {
  nodes <- s$nodes
  parent <- match(nodes$parent_id, nodes$id, nomatch = 0L)
  last <- integer(nrow(data))
  rows <- vector("list", nrow(nodes))
  for (level in seq_along(fields)) {
    field <- fields[level]
    labels <- identifiers(data[[field]], field)
    at <- which(!is.na(labels) & nzchar(labels))
    if (level == 1L && length(at) != nrow(data)) {
      stop("Missing root in hierarchy column `", field, "` at rows: ",
           invalid_rows(is.na(labels) | !nzchar(labels)), ".", call. = FALSE)
    }
    if (level > 1L && any(nodes$level[last[at]] != level - 1L)) {
      stop("Skipped hierarchy level before `", field, "` in layer df.", call. = FALSE)
    }
    if (!length(at)) next
    idx <- which(nodes$level == level)
    key <- paste(parent[idx], nodes$label[idx], sep = ":")
    node <- match(paste(last[at], labels[at], sep = ":"), key)
    if (anyNA(node)) {
      row <- at[which(is.na(node))[1L]]
      stop("Unknown path in layer df at row ", row, ", column ", field, ": ",
           labels[row], ". Match the complete hierarchy from the root.", call. = FALSE)
    }
    rows[idx] <- unname(split(at, factor(node, levels = seq_along(idx))))
    last[at] <- idx[node]
  }
  end <- nodes$end
  for (i in which(parent > 0L)) end[parent[i]] <- min(end[parent[i]], nodes$start[i])
  list(all = rows, terminal = split(seq_len(nrow(data)), factor(last, levels = seq_len(nrow(nodes)))),
       end = end)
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
  if (is.factor(val)) val <- as.character(val)
  if (key == "polar_stack") {
    val <- identifiers(val, key)
    bad <- is.na(val) | !nzchar(val)
    if (any(bad)) stop("Missing or blank stack at rows: ", invalid_rows(bad), ".", call. = FALSE)
  } else {
    if (!is.numeric(val) && !is.character(val) && !is.logical(val) || is.complex(val) || anyNA(val)) {
      stop("Invalid or missing `", key, "` values. Use finite numbers, text or logicals.", call. = FALSE)
    }
    if (key %in% c("polar_value", box_fields) && !is.numeric(val)) {
      stop("`", key, "` must be numeric.", call. = FALSE)
    }
    if (!is.numeric(val)) return(val)
    if (any(!is.finite(val))) {
      stop("Non-finite ", key, " at rows: ", invalid_rows(!is.finite(val)), ".", call. = FALSE)
    }
  }
  val
}

layer_groups <- function(layer, s, original) {
  if (is.null(layer$df)) return(original)
  data <- layer$df
  fields <- if (!is.null(layer$mapping$hierarchy)) {
    mapped_columns(layer$mapping$hierarchy, names(data))
  } else {
    present <- s$hierarchy %in% names(data)
    if (!present[1L] || any(diff(as.integer(present)) > 0L)) {
      stop("Layer df needs hierarchy columns starting at ", s$hierarchy[1L],
           " without gaps. Use aes(hierarchy = ...) to rename them.", call. = FALSE)
    }
    s$hierarchy[present]
  }
  check_columns(fields, "hierarchy", 1L, length(s$hierarchy))
  if (!all(fields %in% names(data))) {
    stop("Missing hierarchy columns in df: ", paste(setdiff(fields, names(data)), collapse = ", "),
         ".", call. = FALSE)
  }
  groups <- overlay_groups(s, data, fields)
  terminal <- if (layer$kind == "flower") !layer$options$allow_overlap else
    isTRUE(layer$options$base_radius <= -1)
  if (terminal) {
    bad <- which(lengths(groups$terminal) > 0L & !lengths(original$terminal))
    if (length(bad)) {
      stop("Layer df must end at an exposed terminal path. Check: ",
           paste(s$nodes$path[[bad[1L]]], collapse = " / "), ".", call. = FALSE)
    }
  }
  groups$end <- original$end
  groups
}

polar_inputs <- function(layer, inherited, data, s, series) {
  mapping <- layer$mapping
  stacked <- layer$kind == "polarstackbar"
  box <- layer$kind == "polarboxplot"
  field <- mapping$value
  part <- mapping$stack
  wide <- summary <- stacks <- fills <- NULL
  if (is.null(layer$df) && is.null(mapping$metrics)) {
    if (is.null(field)) field <- inherited$polar_value
    if (is.null(part)) part <- inherited$polar_stack
    if (is.null(field) && !stacked && length(s$metrics) && s$metrics[1L] %in% names(data)) {
      field <- s$metrics[1L]
    }
  }
  if (box && layer$options$stat == "identity") {
    field <- NULL
    summary <- lapply(box_fields, function(key) polar_column(mapping[[key]], key, data))
    summary <- do.call(cbind, summary)
    bad <- apply(summary, 1L, is.unsorted)
    if (any(bad)) {
      stop("Box fields must be ordered ymin <= lower <= middle <= upper <= ymax at rows: ",
           invalid_rows(bad), ".", call. = FALSE)
    }
  } else if (is.null(field) && box) {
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
  if (stacked) {
    if (!is.null(mapping$metrics)) {
      groups <- mapped_columns(mapping$metrics, names(data))
      check_columns(groups, "metrics", 1L)
      check_metrics(data, groups, "layer df")
      wide <- data[groups]
    } else {
      if (is.null(part)) {
        stop("geom_polarstackbar() needs aes(stack = ...) or aes(metrics = c(...)).", call. = FALSE)
      }
      stacks <- polar_column(part, "polar_stack", data)
      groups <- unique(stacks)
    }
    fills <- layer$options$stack_fills
    fills <- if (is.null(fills)) theme_palette(series, groups) else
      chart_colors(fills, groups, "stack_fills")
  }
  keys <- intersect(overlay_fields(layer$kind), names(mapping))
  styles <- lapply(keys, function(k) polar_column(mapping[[k]], k, data))
  list(data = data, value = value, metric = metric, stack = stacks, fills = fills,
       default = if (is.null(field) && is.null(wide)) "n" else "mean",
       wide = wide, box = summary, styles = stats::setNames(styles, keys))
}

polar_stat <- function(input, rows, path, stat, style = FALSE) {
  x <- input$value[rows]
  if (identical(stat, "identity")) {
    if (length(x) != 1L) {
      stop("stat = 'identity' requires one row per path or segment. Check ",
           paste(path, collapse = " / "), ", metric ", input$metric, ".", call. = FALSE)
    }
    return(unname(x))
  }
  method <- axis_statistic(if (is.null(stat)) input$default else stat)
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
  if (style && (rlang::is_string(value) || rlang::is_bool(value))) return(unname(value))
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
  if (!is.null(input$box)) {
    if (length(rows) != 1L) {
      stop("Box stat = 'identity' needs one row per path. Check ",
           paste(path, collapse = " / "), ".", call. = FALSE)
    }
    five <- input$box[rows, ]
    whisker_min <- five[1L]
    lower <- from <- five[2L]
    middle <- value <- five[3L]
    upper <- to <- five[4L]
    whisker_max <- five[5L]
  } else if (kind == "polarboxplot") {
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
    if (is.null(input$wide)) {
      groups <- split(rows, factor(input$stack[rows], levels = names(input$fills)), drop = TRUE)
      stack <- names(groups)
      value <- vapply(groups, polar_stat, numeric(1L), input = input, path = path,
                      stat = style$stat, USE.NAMES = FALSE)
    } else {
      stack <- names(input$wide)
      value <- vapply(stack, function(key) {
        input$value <- input$wide[[key]]
        input$metric <- key
        polar_stat(input, rows, path, style$stat)
      }, numeric(1L), USE.NAMES = FALSE)
    }
    to <- cumsum(value)
    from <- c(0, to[-length(to)])
  } else {
    value <- to <- if (is.null(style$value)) polar_stat(input, rows, path, style$stat) else style$value
  }
  if (kind %in% c("polarbar", "polarstackbar", "polarlollipop") && any(value < 0)) {
    stop("Outward geom_", kind, "() needs non-negative values at path ",
         paste(path, collapse = " / "), ".", call. = FALSE)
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
    selected <- nodes$level %in% levels
    if (!options$allow_overlap) selected <- selected & lengths(groups$terminal) > 0L
    return(list(rim = which(selected)))
  }
  if (options$base_radius >= 0) return(list(inner_out = which(nodes$level == 1L)))
  list(outer_out = which(lengths(groups$terminal) > 0L))
}

polar_span <- function(position, style, node, s) {
  height <- style$height
  if (position == "inner_out") {
    start <- style$base_radius
    available <- s$inner_radius - start
    if (is.null(height)) height <- available
    if (height > available && !isTRUE(all.equal(height, available))) {
      stop("Inner `base_radius` plus `height` must fit inside `inner_radius`.", call. = FALSE)
    }
  } else {
    level <- if (position == "outer_out" && style$align_zero) max(s$nodes$level) else node$level
    start <- s$sunburst_radii[level + 1L]
    if (position == "outer_out") start <- start + (-style$base_radius - 1)
    if (is.null(height)) height <- if (position == "rim") .9 else .55
  }
  if (!is.finite(start + height)) stop("Radial extent overflows. Reduce `height`.", call. = FALSE)
  list(start = start, height = height)
}

overlay_marks <- function(layer, index, input, groups, s, palette) {
  kind <- layer$kind
  opts <- layer$options
  if (kind == "polarstackbar" && is.null(opts$base_radius)) opts$base_radius <- .25 * s$inner_radius
  if (kind != "flower" && opts$base_radius >= 0) {
    if (opts$base_radius >= s$inner_radius) {
      stop("Supply a positive `inner_radius` greater than `base_radius` for geom_",
           kind, "().", call. = FALSE)
    }
  }
  positions <- polar_positions(kind, opts, s$nodes, groups)
  results <- list()
  for (position in names(positions)) {
    terminal <- position == "outer_out" || (position == "rim" && !opts$allow_overlap)
    records <- if (terminal) groups$terminal else groups$all
    indices <- positions[[position]]
    indices <- indices[lengths(records[indices]) > 0L]
    styles <- overlay_styles(layer, opts, input, s$nodes[indices, , drop = FALSE], records[indices])
    for (j in seq_along(indices)) {
      i <- indices[j]
      node <- s$nodes[i, , drop = FALSE]
      style <- styles[[j]]
      if (!style$show) next
      rows <- records[[i]]
      path <- node$path[[1L]]
      m <- polar_measure(kind, input, rows, path, style)
      span <- polar_span(position, style, node, s)
      end <- if (terminal) groups$end[i] else node$end
      trim <- (1 - style$width) * (end - node$start) / 2
      fill <- style$fill
      if (is.null(fill)) {
        fill <- if (kind == "polarstackbar") unname(input$fills[m$stack]) else palette[[node$root]]
      }
      mark <- data.frame(layer = index, geom = kind, position = position, id = node$id,
                         level = node$level, n = length(rows), start = node$start + trim,
                         end = end - trim, raw_start = node$start, raw_end = end,
                         origin = span$start, height = span$height,
                         fill = rep_len(fill, nrow(m)), color = style$color, linewidth = style$linewidth,
                         linetype = style$linetype, alpha = style$alpha, width = style$width,
                         stringsAsFactors = FALSE)
      for (key in c("curvature", "tip", "bend", "size")) {
        mark[[key]] <- if (is.null(style[[key]])) NA_real_ else style[[key]]
      }
      for (key in c("color", "fill", "alpha", "stroke")) {
        field <- paste0("point_", key)
        fallback <- if (key == "stroke") "linewidth" else key
        mark[[field]] <- if (is.null(style[[field]])) mark[[fallback]] else style[[field]]
      }
      mark$shape <- if (is.null(style$shape)) "circle" else style$shape
      mark$base_radius <- if (kind == "flower") NA_real_ else opts$base_radius
      mark$align_zero <- position == "outer_out" && isTRUE(opts$align_zero)
      mark$zero_line <- isTRUE(opts$zero_line)
      for (field in c("zero_color", "zero_linewidth", "zero_linetype", "zero_alpha")) {
        mark[[field]] <- if (kind == "flower") NA else opts[[field]]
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
  if (kind %in% c("polarbar", "polarstackbar", "polarlollipop") && limits[1L] < 0) {
    stop("Outward geom_", kind, "() needs a non-negative lower bound in `ylim` or `ymin`.",
         call. = FALSE)
  }
  if (kind == "polarstackbar" && limits[1L] != 0) {
    stop("Stacked bars must start at zero. Check `ylim` or `ymin`.", call. = FALSE)
  }
  if (!NROW(d)) return(NULL)
  d$ymin <- limits[1L]
  d$ymax <- limits[2L]
  zero <- max(limits[1L], min(0, limits[2L]))
  if (kind == "flower") zero <- limits[1L]
  if (!kind %in% c("polarboxplot", "polarstackbar")) d$from <- zero
  # For signed boxes, reserve the same space below zero even when paths
  # use different heights.
  outer <- d$position == "outer_out"
  if (any(outer) && opts$align_zero) {
    fraction <- (zero - limits[1L]) / diff(limits)
    d$origin[outer] <- d$origin[outer] + fraction * (max(d$height[outer]) - d$height[outer])
  }
  d$baseline <- overlay_radius(d, zero)
  if (limits[1L] > 0 || limits[2L] < 0) d$zero_line <- FALSE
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
  mark$origin + distance
}

overlay_data <- function(layers, s, data, mapping, palette, series) {
  groups <- overlay_groups(s, data)
  marks <- lapply(seq_along(layers), function(i) {
    layer <- layers[[i]]
    records <- layer_groups(layer, s, groups)
    source <- if (is.null(layer$df)) data else layer$df
    input <- polar_inputs(layer, mapping, source, s, series)
    overlay_marks(layer, i, input, records, s, palette)
  })
  result <- do.call(rbind, marks)
  if (is.null(result)) return(data.frame())
  rownames(result) <- NULL
  result
}
