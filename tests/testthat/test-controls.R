controls_data <- function() {
  data.frame(k = rep(c("A", "B", "C"), each = 3),
             v = rep(c("u", "u", "v"), 3), w = "w",
             leaf = rep(c("one", "two", NA), 3), x = 1:9, y = 9:1)
}

test_that("statistics and score overrides retain original data and order", {
  d <- controls_data()
  for (st in c(names(radar_stats), "p95", "variance", "std", "sem", "count")) {
    s <- radar_sunburst_data(d, "x", hierarchy = "k", stat = st)
    expect_true(all(is.finite(s$radar)))
  }
  expect_equal(radar_sunburst_data(d, "x", hierarchy = "k", stat = "p95")$radar[1,1], 2.9)
  expect_error(radar_sunburst_data(d[1:7, ], "x", hierarchy = "k", stat = "sd"), "root .C")
  p <- ggplot2::ggplot(d, ggplot2::aes(metrics = x, hierarchy = k, stat = "variance")) +
    geom_radsun()
  expect_equal(radsun_extract(p, "points")$value, rep(1, 3))
  f <- function(x, root, metric, data) {
    stopifnot(all(data$k == root), metric == "x")
    sum(x * data$y)
  }
  q <- p + scale_radar_manual(c(B = 3, C = 2, A = 4)) + algorithm_radar_manual(f)
  expect_equal(radsun_extract(q, "points")$value, c(46, 73, 46))
  expect_equal(radsun_extract(q + scale_radar_manual(c(B = 3, C = 2, A = 4)),
                              "points")$value, c(4, 3, 2))
  expect_error(p + scale_radar_manual(c(A = 1, C = 2)), "exactly once")
  expect_error(p + algorithm_radar_manual(function(x) x), "one finite")
  expect_error(ggplot2::ggplot() + order_root_manual("A"), "before")
})

test_that("NA leaves the centre available and echofalse fills it", {
  d <- controls_data()
  p <- ggplot2::ggplot(d, ggplot2::aes(hierarchy = k, stat = NA)) + geom_radsun()
  q <- radar_sunburst(d, hierarchy = "k", stat = "echofalse")
  radial_min <- function(p) {
    z <- ggplot2::ggplot_build(p)$data[[1]]
    min(sqrt(z$x^2 + z$y^2))
  }
  expect_equal(radial_min(p), 1)
  expect_equal(radial_min(q), 0)
  rule <- scale_radar_manual(c(A = 1, B = 2, C = 3))
  expect_identical(radsun_extract(q + rule + algorithm_radar_manual(sum)), radsun_extract(q))
  expect_equal(radsun_extract(ggplot2::ggplot_build(p + rule), "points")$value, 1:3)
  expect_equal(nrow(radsun_extract(p, "points")), 0L)
  expect_no_warning(ggplot2::ggplot_build(radar_sunburst(d[1, ], hierarchy = "k", stat = NA)))
  two <- radar_sunburst(d[1:6, ], hierarchy = "k", style = "fan", stat = NA)
  expect_equal(radsun_extract(two + scale_radar_manual(c(A = 1, B = 20)), "points")$value,
               c(1, 20))
})

test_that("arbitrary-depth local rules keep sibling paths and counts separate", {
  d <- controls_data()
  p <- radar_sunburst(d[-9, ], "x", hierarchy = c("k", "v", "w", "leaf"),
                      radius = "uniform")
  root <- function(p) {
    n <- radsun_extract(p, "nodes")
    n$degrees[n$level == 1]
  }
  expect_equal(root(p), rep(120, 3))
  q <- p + order_root_manual("B") + radius_root_manual(c(A = 180)) +
    order_layer1_manual("A", "v") + radius_layer1_manual("A", c(v = 50)) +
    order_layer2_manual(c("A", "u"), "w") +
    radius_layer2_manual(c("A", "u"), c(w = 130)) +
    order_layer_manual(c("A", "u", "w"), "two") +
    radius_layer_manual(c("A", "u", "w"), c(two = 1, one = 0.5), "radius")
  n <- radsun_extract(ggplot2::ggplot_build(q), "nodes")
  expect_equal(root(q), c(90, 180, 90))
  expect_equal(n$label[n$root == "A"], c("A", "v", "w", "u", "w", "two", "one"))
  expect_equal(n$degrees[n$level == 4 & n$root == "A"], 130 * c(2, 1) / 3)
  expect_equal(n$degrees[n$level == 4 & n$root == "B"], c(30, 30))
  expect_equal(n$count[n$level == 1], c(3, 3, 2))
  expect_equal(n$midpoint[n$level == 1], unname(radsun_extract(q)$angles))
  expect_equal(root(p + radius_root_manual(c(A = 120, B = 60, C = 180))), c(120, 60, 180))
  expect_error(p + radius_root_manual(c(A = 360)), "available")
  expect_error(p + radius_root_manual(c(A = -1)), "positive")
  expect_error(p + order_layer_manual(c("B", "z"), "u"), "terminal")
  expect_error(p + order_layer1_manual("A", "z"), "siblings")
})

test_that("open paths, discrete scales, additional layers and build extraction agree", {
  for (style in c("circle", "fan", "semicircle")) {
    p <- ggplot2::ggplot(controls_data()) + ggplot2::annotate("point", x = 0, y = 0) +
      geom_radsun(metrics = "x", hierarchy = "k", style = style, metric_fill = "gold") +
      ggplot2::scale_colour_manual(values = c(x = "red")) +
      ggplot2::annotate("point", x = 0, y = 1) + order_root_manual("C")
    b <- ggplot2::ggplot_build(p)
    roles <- radsun_extract(b, "layers")
    pts <- radsun_extract(b, "points")
    expect_equal(range(roles$index), c(2, length(b$data) - 1))
    expect_equal(pts$colour, rep("red", 3))
    expect_equal(pts$axis, c("C", "A", "B"))
    expect_equal(pts$x, b$data[[roles$index[roles$role == "points"]]]$x)
    expect_equal("area" %in% roles$role, style == "circle")
    if (style == "circle") {
      expect_equal(unique(as.character(b$data[[roles$index[roles$role == "area"]]]$fill)), "gold")
    }
    expect_equal(nrow(b$data[[roles$index[roles$role == "lines"]]]), if (style == "circle") 4 else 3)
    expect_equal(sum(radsun_extract(b, "nodes")$degrees),
                 switch(style, circle = 360, fan = 120, semicircle = 180))
  }
})

test_that("node aliases, margin presets and first-party themes render", {
  p <- radar_sunburst(controls_data(), "x", hierarchy = c("k", "v")) +
    sunburst_color_manual(path1 = "A", col1 = "red", margin1 = 2, path2 = "B",
                          colour2 = "black", path3 = "C", color3 = "gold", margin = "none") +
    sunburst_fill_manual(path1 = c("A", "u"), fil1 = "#123456", path2 = "B", fill2 = "blue") +
    sunburst_font_manual(path = "A", face = "italic", colour = "navy") +
    sunburst_label_manual(path = "A", text = "Art") + sunburst_size_manual(path = "A", size = 3)
  b <- ggplot2::ggplot_build(p)
  roles <- radsun_extract(b, "layers")
  z <- do.call(rbind, b$data[roles$index[roles$role == "labels"]])
  expect_equal(z$fontface[z$label == "Art"], "italic")
  expect_equal(z$size[z$label == "Art"], 3)
  expect_true("#123456" %in% unlist(lapply(b$data, function(x) x$fill)))
  expect_error(p + sunburst_fill_manual(path = "wrong", fill = "red"), "Unknown")
  expect_error(sunburst_color_manual(margin = 17), "margin")
  for (i in 0:6) expect_no_warning(ggplot2::ggplot_build(p + sunburst_color_manual(margin = i)))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (i in c("classic", "report", "paper", "night")) {
    expect_no_warning(ggplot2::ggplotGrob(p + theme_radar_sunburst(preset = i)))
  }
  skip_if_not_installed("plotly")
  p <- p + ggplot2::scale_colour_manual(values = "navy")
  w <- radar_sunburstly(p, text = function(x) sub("Count:", "Items:", x))
  expect_true(any(grepl("Items:", unlist(lapply(w$x$data, function(z) z$text)))))
})
