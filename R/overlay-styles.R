# Resolve styles once per selected node, before splitting stacks into parts.
# Use the same row groups as the mark, so a partially exposed parent never
# inherits the colours or sizes of the child occupying the rest of its arc.
overlay_styles <- function(layer, opts, input, nodes, records) {
  paths <- vapply(nodes$path, paste, "", collapse = "/", USE.NAMES = FALSE)
  styles <- rep(list(opts), length(paths))
  for (key in names(input$styles)) {
    input$value <- input$styles[[key]]
    input$metric <- key
    stat <- layer$style_stat[[key]]
    if (is.null(stat)) stat <- if (is.numeric(input$value)) "mean" else "mode"
    values <- lapply(seq_along(paths), function(i) {
      polar_stat(input, records[[i]], nodes$path[[i]], stat, style = TRUE)
    })
    if (length(values) && key %in% c("color", "fill", "point_color", "point_fill") &&
        all(vapply(values, is_number, logical(1L)))) {
      values <- overlay_gradient(unlist(values, use.names = FALSE))
    }
    for (i in seq_along(paths)) {
      styles[[i]][[key]] <- check_overlay_options(stats::setNames(list(values[[i]]), key))[[key]]
    }
  }
  for (key in names(layer$lists)) {
    values <- layer$lists[[key]]
    if (is.null(names(values))) {
      if (length(values) != length(paths)) {
        stop("The `", key, "` list needs one entry per matching path (", length(paths),
             "), or use a named list.", call. = FALSE)
      }
      idx <- seq_along(paths)
    } else {
      idx <- match(names(values), paths)
      bad <- is.na(idx) | names(values) %in% paths[duplicated(paths)]
      if (any(bad)) {
        stop("Unknown or ambiguous path in `", key, "` list: ",
             paste(names(values)[bad], collapse = ", "), ". Use a matching path or a manual modifier.",
             call. = FALSE)
      }
    }
    for (j in seq_along(idx)) styles[[idx[j]]][[key]] <- values[[j]]
  }
  for (i in seq_along(paths)) {
    custom <- layer$paths[[nodes$id[i]]]
    styles[[i]][names(custom)] <- custom
  }
  styles
}

overlay_gradient <- function(x) {
  span <- range(x)
  fraction <- if (diff(span) == 0) rep(.5, length(x)) else (x - span[1L]) / diff(span)
  rgb <- grDevices::col2rgb(c("#D8EAF3", "#17476B"))
  channels <- round(rgb[, 1L] + outer(rgb[, 2L] - rgb[, 1L], fraction))
  grDevices::rgb(channels[1L, ], channels[2L, ], channels[3L, ], maxColorValue = 255)
}
