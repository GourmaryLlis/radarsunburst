#' Convert a radar-sunburst plot to an interactive widget
#'
#' Configure hover information, equal-axis scaling and linked radar-group traces.
#' Plotly is optional: it is never installed automatically. Standard ggplot themes
#' are translated by Plotly, whose support for custom fonts, rotated geometry text
#' and third-party extensions can differ from static rendering.
#' Sector guides use the trained ggplot2 breaks as labelled swatches,
#' including opacity and border colours. Hide a guide with guide = "none".
#'
#' @param p A ggplot object produced by [radar_sunburst()] or containing
#'   [geom_radsun()], optionally modified with a theme, labels or scales.
#' @param width,height Optional widget width and height in pixels; finite positive
#'   numbers. When omitted, the containing page controls sizing.
#' @param text Optional function accepting the vector of hover strings for
#'   each data trace and returning a character vector of the same length.
#' @param ... Additional arguments passed to `plotly::ggplotly()`. The `tooltip`
#'   argument is managed by this function and must not be supplied here.
#' @returns A Plotly HTML widget. Hover shows counted paths and radar statistics;
#'   clicking a radar-group legend toggles its line, points and fill together.
#'   Category legend entries are explanatory and do not toggle isolated traces.
#'   No browser is opened and no file is written. Save explicitly with
#'   `htmlwidgets::saveWidget()`. Branch drill-down is not implemented.
#' @export
#' @examples
#' if (requireNamespace("plotly", quietly = TRUE)) {
#'   d <- data.frame(g = c("A", "B"), category = c("X", "Y"),
#'                   a = c(1, 3), b = c(2, 4), c = c(3, 5))
#'   p <- radar_sunburst(d, c("a", "b", "c"), "g", "category")
#'   w <- radar_sunburstly(p)
#'   inherits(w, "plotly")
#' }
radar_sunburstly <- function(p, width = NULL, height = NULL, ..., text = NULL) {
  if (!inherits(p, "ggplot")) stop("`p` must be a ggplot object.", call. = FALSE)
  for (name in c("width", "height")) {
    if (!is.null(get(name))) positive_scalar(get(name), name)
  }
  formatter <- text
  if (!is.null(formatter) && !is.function(formatter)) stop("Use a function for `text`.")
  dots <- list(...)
  if ("tooltip" %in% names(dots)) {
    stop("`tooltip` is managed by radar_sunburstly(); do not supply it in `...`.",
         call. = FALSE)
  }
  if (!requireNamespace("plotly", quietly = TRUE)) {
    stop("Interactive conversion requires the optional 'plotly' package. ",
         "Install it in your R session before calling radar_sunburstly().", call. = FALSE)
  }
  w <- plotly::ggplotly(p, tooltip = "text", width = width, height = height, ...)
  w <- plotly::plotly_build(w)
  built <- ggplot2::ggplot_build(p)
  guides <- built$plot$guides$params
  if (identical(built$plot$theme$legend.position, "none")) guides <- list()
  radar <- Filter(function(g) "colour" %in% g$aesthetic, guides)
  if (length(radar)) radar <- radar[[1]]
  shown <- character()
  labels <- rotated_labels(built)
  params <- attr(p, "radsun_params")
  summary <- attr(p, "radar_sunburst_summary")
  series <- summary$group_order
  displayed <- if (!is.null(params$metric_labels) && summary$layout == "root") {
    params$metric_labels[match(series, summary$metrics)]
  } else series
  display_key <- html_escape(displayed)
  for (i in seq_along(w$x$data)) {
    trace <- w$x$data[[i]]
    text <- as.character(trace$text)
    useful <- text[!is.na(text) & nzchar(text)]
    if (!length(useful) || identical(trace$mode, "text")) {
      trace$hoverinfo <- "skip"
      trace$showlegend <- FALSE
    } else if (any(grepl("^Radar (group|series): ", useful))) {
      group <- sub("<br>.*$", "", sub("^Radar (group|series): ", "", useful[1L]))
      id <- series[match(group, display_key)]
      index <- match(id, radar$key$.value)
      if (!is.na(index)) group <- as.character(radar$key$.label[index])
      trace$legendgroup <- paste0("radar:", group)
      trace$name <- group
      # Plotly can combine the point and line layers into lines+markers.
      trace$showlegend <- !is.na(index) && !group %in% shown &&
        any(grepl("markers", trace$mode, fixed = TRUE))
      if (trace$showlegend && !length(shown)) {
        trace$legendgrouptitle <- list(text = radar$title)
      }
      if (trace$showlegend) shown <- c(shown, group)
    } else if (any(startsWith(useful, "Category path: "))) {
      root <- sub(".*<br>Root category: ([^<]*)<br>.*", "\\1", useful[1L])
      trace$name <- root
      trace$legendgroup <- paste0("category:", root)
      trace$hoveron <- "fills"
      trace$showlegend <- FALSE
    }
    if (length(useful) && !identical(trace$mode, "text") && !is.null(formatter)) {
      trace$text <- formatter(text)
      if (!is.character(trace$text) || length(trace$text) != length(text)) {
        stop("The text function must return one string per hover label.", call. = FALSE)
      }
    }
    if (identical(trace$mode, "text") && nrow(labels)) {
      # Plotly scatter text has no per-point angle. Use annotations only for
      # matching rotated labels. Leave ticks and unrelated text untouched.
      at <- match(paste(trace$x, trace$y), paste(labels$x, labels$y))
      for (j in which(!is.na(at))) {
        font <- lapply(trace$textfont, function(x) if (length(x) > 1L) x[j] else x)
        a <- list(x = trace$x[j], y = trace$y[j], xref = "x", yref = "y",
                  text = gsub("\n", "<br>", trace$text[j]), font = font,
                  textangle = -labels$angle[at[j]], showarrow = FALSE)
        w$x$layout$annotations <- c(w$x$layout$annotations, list(a))
        trace$text[j] <- ""
      }
    }
    w$x$data[[i]] <- trace
  }
  # Replace automatic colour bars for sector maps with non-overlapping
  # keys. No dummy point enters the panel or changes the coordinate range.
  if (!is.null(params)) {
    bars <- vapply(w$x$data, function(t) !is.null(t$marker$colorbar) && !length(t$text), logical(1))
    if (any(bars)) {
      w$x$data <- w$x$data[!bars]
      w$x$layout$legend$y <- 1
    }
    for (g in guides) w$x$data <- c(w$x$data, sector_keys(g))
  }
  w$x$layout$showlegend <- any(vapply(w$x$data, function(t) isTRUE(t$showlegend), logical(1)))
  w$x$layout$legend$title <- NULL
  w$x$layout$legend$groupclick <- "togglegroup"
  w$x$layout$yaxis$scaleanchor <- "x"
  w$x$layout$yaxis$scaleratio <- 1
  # Prevent category legend clicks while retaining radar toggling. No network
  # callbacks or persistent state are used; this hook runs only in the widget.
  if (!requireNamespace("htmlwidgets", quietly = TRUE)) {
    stop("Interactive conversion requires 'htmlwidgets'.", call. = FALSE)
  }
  htmlwidgets::onRender(w, "function(el, x) {
    el.on('plotly_legendclick', function(e) {
      var trace = el.data[e.curveNumber];
      if (trace && trace.legendgroup && trace.legendgroup.indexOf('category:') === 0) return false;
    });
    el.on('plotly_legenddoubleclick', function(e) {
      var trace = el.data[e.curveNumber];
      if (trace && trace.legendgroup && trace.legendgroup.indexOf('category:') === 0) return false;
    });
  }")
}

# Use the actual guide, including custom labels, transformed values and merged
# aesthetics. A transparent centre distinguishes a border from a solid fill.
sector_keys <- function(g) {
  key <- g$key
  if (!any(c("fill", "alpha", "sunburst_colour") %in% names(key))) return(list())
  lapply(seq_len(nrow(key)), function(i) {
    colour <- if ("fill" %in% names(key)) key$fill[i] else if ("alpha" %in% names(key))
      "#284B67" else "transparent"
    marker <- list(symbol = "square", size = 14, color = colour)
    if ("alpha" %in% names(key)) marker$opacity <- key$alpha[i]
    if ("fill" %in% names(key)) marker$line <- list(color = "#B7C3CE", width = .5)
    if ("sunburst_colour" %in% names(key)) {
      marker$line <- list(color = key$sunburst_colour[i], width = 3)
    }
    list(type = "scatter", x = c(NA_real_, NA_real_), y = c(NA_real_, NA_real_),
         mode = "markers", marker = marker, showlegend = TRUE, hoverinfo = "skip",
         name = as.character(key$.label[i]), legendgroup = paste0("category:", g$aesthetic[1]),
         legendgrouptitle = list(text = g$title))
  })
}

rotated_labels <- function(built) {
  ids <- vapply(built$plot$layers, function(l) {
    isTRUE(l$radsun_role %in% c("labels", "metric_labels"))
  }, logical(1))
  rows <- lapply(built$data[ids], function(d) d[d$angle %% 360 != 0, c("x", "y", "angle")])
  if (!length(rows)) return(data.frame())
  do.call(rbind, rows)
}
