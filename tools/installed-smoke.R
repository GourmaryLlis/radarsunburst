# Run in a clean R session, from outside the checkout, after source installation.
library(radarsunburst)
stopifnot(all(
                  c("radar_sunburst_data", "radar_sunburst", "radar_sunburstly",
                    "theme_radar_sunburst", "geom_radsun", "radsun_extract",
                    "scale_radar_manual") %in% getNamespaceExports("radarsunburst")))
requireNamespace("plotly", quietly = TRUE)
local({
  data("radar_sunburst_demo", package = "radarsunburst", envir = environment())
  d <- radar_sunburst_demo
  metrics <- c("score_stability", "score_efficiency", "score_innovation",
               "score_quality", "score_collaboration")
  hierarchy <- c("main_category", "sub_category", "leaf_category")
  before <- list(wd = getwd(), locale = Sys.getlocale(), options = options(),
                 globals = ls(envir = .GlobalEnv, all.names = TRUE))
  s <- radar_sunburst_data(d, metrics, "series", hierarchy)
  stopifnot(nrow(s$nodes) == 21L, all(s$nodes$count[s$nodes$level == 1L] == 8L),
            identical(unname(s$radar[1L, ]), c(90, 60, 70, 40, 65)))
  p <- radar_sunburst(d, metrics, "series", hierarchy)
  component <- ggplot2::ggplot(d) +
    geom_radsun(metrics = metrics, group = "series", hierarchy = hierarchy) +
    theme_radar_sunburst()
  stopifnot(identical(attr(p, "radar_sunburst_summary"),
                      attr(component, "radar_sunburst_summary")))
  ggplot2::ggplot_build(component)
  ggplot2::ggplot_build(p)
  w <- radar_sunburstly(p)
  stopifnot(inherits(w, "plotly"), identical(before$wd, getwd()),
            identical(before$locale, Sys.getlocale()), identical(before$options, options()),
            identical(before$globals, ls(envir = .GlobalEnv, all.names = TRUE)))
  cat("Clean installed-package session: OK; core exports; both interfaces; 21 nodes; means verified; session unchanged.\n")
})

local({
  items <- data.frame(subject = c("Art", "Art", "PE", "Music"),
                      A = c(70, 90, 60, 75), B = c(80, 60, 70, 95))
  p <- ggplot2::ggplot(items, ggplot2::aes(metrics = c(A, B),
    hierarchy = subject, stat = "median")) + geom_radsun()
  s <- attr(p, "radar_sunburst_summary")
  stopifnot(s$radar["A", "Art"] == 80,
            isTRUE(all.equal(unname(s$angles) * 180 / pi, c(0, 135, 225))))
  invisible(ggplot2::ggplot_build(p))
  cat("Aligned layout, median and unequal sector midpoints: OK.\n")
})
