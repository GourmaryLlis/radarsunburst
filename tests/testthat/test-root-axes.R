axis_example <- function() {
  data.frame(subject = rep(c("Art", "PE", "Music", "Science"), c(4, 3, 2, 1)),
             topic = c("Draw", "Draw", "Craft", "Craft", "Track", "Track",
                       "Ball", "Voice", "Piano", NA_character_),
             A = c(90, 90, 70, 30, 50, 60, 55, 85, 95, 65),
             B = c(60, 60, 50, 50, 80, 95, 95, 60, 70, 85))
}

axis_summary <- function(d = axis_example(), ...) {
  radar_sunburst_data(d, c("A", "B"), hierarchy = c("subject", "topic"), ...)
}

test_that("root counts determine actual spokes, grid, series points and ring radii", {
  d <- axis_example()
  p <- ggplot2::ggplot(d, ggplot2::aes(metrics = c(A, B),
    hierarchy = c(subject, topic), stat = "mean")) +
    geom_radsun(radar_radius = 2, radar_limits = c(0, 100), ticks = c(50, 100))
  s <- attr(p, "radar_sunburst_summary")
  expect_equal(s$radar, rbind(A = c(Art = 70, PE = 55, Music = 90, Science = 65),
                              B = c(Art = 55, PE = 90, Music = 65, Science = 85)))
  a <- c(0, 126, 216, 270) * pi / 180
  expect_equal(unname(s$angles), a)
  expect_identical(names(s$angles), s$root_order)
  expect_equal(s$nodes$count[s$nodes$level == 1], 4:1)
  expect_equal(sum(s$nodes$count[s$nodes$level == 2]), 9)
  layers <- p$layers
  get_data <- function(type) Filter(function(l) inherits(l$geom, type), layers)[[1L]]$data
  axes <- get_data("GeomSegment")
  expect_equal(axes$xend, 2 * sin(a))
  expect_equal(axes$yend, 2 * cos(a))
  ticks <- Filter(function(l) identical(l$aes_params$hjust, 0), layers)[[1L]]$data
  expect_lt(max(ticks$y), 2)
  expect_equal(ticks$y[1:2], c(0, 1))
  grid <- get_data("GeomPath")
  expect_equal(grid$x[grid$id == 3], 2 * sin(a[c(1:4, 1)]))
  point <- get_data("GeomPoint")
  expect_equal(point$x[1:4], 2 * sin(a) * unname(s$radar["A", ]) / 100)
  expect_equal(point$y[5:8], 2 * cos(a) * unname(s$radar["B", ]) / 100)
  polygons <- get_data("GeomPolygon")
  expect_equal(min(sqrt(polygons$x^2 + polygons$y^2)), 2)
  expect_no_warning(ggplot2::ggplot_build(p))
})

test_that("statistics and reordering are independent of counts", {
  expected <- c(mean = 70, median = 80, mode = 90, min = 30,
                max = 90, first = 90, last = 30)
  s <- axis_summary()
  for (key in names(expected)) {
    z <- axis_summary(stat = key)
    expect_equal(z$radar["A", "Art"], expected[[key]])
    expect_identical(z$nodes, s$nodes)
    expect_identical(z$angles, s$angles)
  }
  expect_equal(axis_summary(stat = "mode")$radar["B", "Art"], 60)
  expect_equal(axis_summary(stat = function(x) diff(range(x)))$radar["A", "Art"], 60)
  expect_equal(axis_summary(stat = "first", d = axis_example()[10:1, ])$radar["A","Art"], 30)
  z <- axis_summary(root_order = rev(s$root_order), group_order = c("B", "A"))
  expect_equal(z$radar, s$radar[2:1, 4:1])
  expect_equal(z$angles[[1L]], 0)
  expect_equal(s$radar_limits, c(53.25, 91.75))
  expect_equal(axis_summary(radar_limits = c(55, 90))$radar, s$radar)
  expect_error(axis_summary(radar_limits = c(60, 90)), "outside")
  expect_error(axis_summary(stat = "average"), "stat")
  expect_error(axis_summary(stat = range), "one finite")
  expect_error(axis_summary(stat = function(x) Inf), "one finite")
})

test_that("manual scores are matched by root and series, with counts from the original", {
  m <- data.frame(subject = c("PE", "Music", "Science", "Art"), B = 1:4, A = 5:8)
  d <- axis_example()[1:2]
  s <- axis_summary(d, stat = "manual", manual = m)
  expect_equal(s$radar["A", "Art"], 8)
  expect_equal(s$radar["B", "PE"], 1)
  expect_identical(s$nodes, axis_summary()$nodes)
  p <- ggplot2::ggplot(d) + geom_radsun(ggplot2::aes(metrics = c(A, B),
    hierarchy = c(subject, topic), stat = "manual"), manual = m)
  expect_equal(attr(p, "radar_sunburst_summary"), s)
  expect_error(axis_summary(d, stat = "manual"), "manual")
  expect_error(axis_summary(d, stat = "manual", manual = m[-1, ]), "exactly once")
  expect_error(axis_summary(d, stat = "manual", manual = m[c(1:3, 1), ]), "exactly once")
  expect_error(axis_summary(d, stat = "manual", manual = m[1:2]), "missing columns")
  expect_error(axis_summary(manual = m), "only with")
  m$B[2] <- NA
  expect_error(axis_summary(d, stat = "manual", manual = m), "rows: 2")
})

test_that("global and local aes, explicit arguments and a reusable spec agree", {
  d <- axis_example()
  cols <- c("A", "B")
  levels_in <- c("subject", "topic")
  spec <- geom_radsun(ggplot2::aes(metrics = cols, hierarchy = levels_in, stat = median))
  base <- ggplot2::ggplot(d, ggplot2::aes(metrics = c(A, B),
    hierarchy = c(subject, topic), stat = "median"))
  p <- base + geom_radsun()
  q <- ggplot2::ggplot(d) + spec
  z <- radar_sunburst(d, cols, hierarchy = levels_in, stat = "median")
  expect_identical(attr(q, "radar_sunburst_summary"), axis_summary(stat = "median"))
  expect_equal(ggplot2::ggplot_build(p)$data, ggplot2::ggplot_build(z)$data)
  expect_equal(ggplot2::ggplot_build(q)$data, ggplot2::ggplot_build(z)$data)
  expect_equal(attr(base + geom_radsun(ggplot2::aes(stat = "max")),
                    "radar_sunburst_summary")$stat, "max")
  one <- ggplot2::ggplot() + geom_radsun(ggplot2::aes(metrics = A, hierarchy = subject), data = d)
  expect_equal(dim(attr(one, "radar_sunburst_summary")$radar), c(1L, 4L))
  expect_no_warning(ggplot2::ggplot_build(one))
  expect_error(base + geom_radsun(ggplot2::aes(stat = "mean"), stat = "min"), "not both")
  expect_error(base + geom_radsun(ggplot2::aes(x = A)), "Unsupported")
  expect_error(base + geom_radsun(metric_ring = c(1.05, 2)), "already")
  expect_error(base + geom_radsun(sunburst_radii = c(1.1, 1.6, 2)), "must equal")
  expect_error(base + geom_radsun(metric_colors = "red"), "one colour")
  expect_error(axis_summary(d[1:6, ]), "at least 3")
  expect_error(axis_summary(transform(d, A = as.character(A))), "numeric")
  d$A[3] <- NA
  expect_error(axis_summary(d), "rows: 3")
})

test_that("series colours carry through fills and interactive labels", {
  p <- ggplot2::ggplot(axis_example(), ggplot2::aes(metrics = c(A, B),
       hierarchy = subject, stat = "median")) +
    geom_radsun(metric_colors = c(A = "red", B = "blue"),
                metric_labels = c("Alpha", "Beta"), group_order = c("B", "A"))
  b <- ggplot2::ggplot_build(p)
  expect_equal(b$plot$scales$get_scales("colour")$get_labels(), c("Beta", "Alpha"))
  fill <- Filter(function(l) identical(l$aes_params$alpha, 0.04), p$layers)[[1L]]
  idx <- which(vapply(p$layers, identical, logical(1), fill))
  expect_setequal(unique(b$data[[idx]]$fill), c("red", "blue"))
  skip_if_not_installed("plotly")
  w <- radar_sunburstly(p)
  text <- unlist(lapply(w$x$data, function(trace) trace$text))
  expect_true(any(grepl("Radar series: Alpha<br>Root: Art<br>Statistic: median<br>Value: 80", text)))
  shown <- Filter(function(t) isTRUE(t$showlegend), w$x$data)
  expect_true(all(c("Alpha", "Beta") %in% vapply(shown, function(t) t$name, "")))
})
