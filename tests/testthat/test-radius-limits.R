test_that("inner_radius sets the first boundary and scales a visible radar", {
  d <- data.frame(k = LETTERS[1:3], x = 1:3)
  base <- ggplot2::ggplot(d, ggplot2::aes(hierarchy = k, metrics = x))
  p <- base + geom_radsun(inner_radius = 1.6, radar_gap = .1, ylim = c(0, 3))
  b <- ggplot2::ggplot_build(p)
  expect_equal(radsun_extract(b)$sunburst_radii, c(1.6, 2.15))
  roles <- radsun_extract(b, "layers")
  blocks <- b$data[[roles$index[roles$role == "blocks"]]]
  expect_equal(range(sqrt(blocks$x^2 + blocks$y^2)), c(1.6, 2.15))
  radii <- function(plot) with(radsun_extract(plot, "points"), sqrt(x^2 + y^2))
  expect_equal(radii(b), c(.5, 1, 1.5))
  expect_equal(radii(p + theme_radsun_paper()), radii(b))
  q <- base + geom_radsun(inner_radius = .6, ymin = 0, ymax = 3) + theme_radsun_night()
  expect_equal(radii(q), c(.2, .4, .6))
  r <- base + geom_radsun(inner_radius = 2, radar_radius = .9,
                          sunburst_radii = c(2, 3), ymax = 3)
  expect_equal(max(radii(r)), .9)
})

test_that("hidden radars allow either a zero radius or a reserved centre", {
  d <- data.frame(k = LETTERS[1:3])
  for (stat in list(NA, "echofalse")) {
    for (r in c(0, .8)) {
      p <- radar_sunburst(d, hierarchy = "k", stat = stat, inner_radius = r)
      b <- ggplot2::ggplot_build(p)
      expect_equal(radsun_extract(b)$inner_radius, r)
      expect_equal(nrow(radsun_extract(b, "points")), 0L)
      expect_equal(min(with(b$data[[1L]], sqrt(x^2 + y^2))), r)
    }
  }
  q <- radar_sunburst(d, hierarchy = "k", stat = NA, inner_radius = 1.4, ymin = 5)
  expect_equal(radsun_extract(q)$radar_limits, c(5, 6))
  q <- q + scale_radar_manual(c(A = 6, B = 7, C = 8))
  expect_equal(radsun_extract(q)$radar_limits, c(5, 8.1))
  expect_equal(radsun_extract(q)$inner_radius, 1.4)
})

test_that("grouped charts fit within the requested inner boundary", {
  p <- plot_small(inner_radius = .8, ylim = c(-5, 15))
  m <- radsun_extract(p, "layers")
  axes <- p$layers[[m$index[m$role == "axes"]]]$data
  expect_equal(with(axes, sqrt(xend^2 + yend^2)), rep(.72, 3))
  expect_equal(radsun_extract(p)$inner_radius, .8)
  expect_error(plot_small(inner_radius = .06), "inner_radius")
  expect_error(plot_small(inner_radius = 1, radar_radius = 1), "radar_radius")
  expect_error(plot_small(inner_radius = 1.1, metric_ring = c(1.05, 1.3)), "metric_ring")
  expect_error(plot_small(inner_radius = 2, sunburst_radii = c(1.5, 2, 3, 4)), "inner_radius")
})

test_that("inconsistent radii fail before building geometry", {
  d <- data.frame(k = LETTERS[1:3], x = 1:3)
  p <- function(...) radar_sunburst(d, "x", hierarchy = "k", ...)
  for (bad in list(NA, Inf, NaN, 1:2, matrix(1), "oops", 0, -1)) {
    expect_error(p(inner_radius = bad), "inner_radius")
  }
  expect_error(p(inner_radius = .2, radar_gap = .2), "radar_gap")
  expect_error(p(inner_radius = .6, radar_radius = .5, radar_gap = .2), "radar_radius")
  expect_error(p(inner_radius = .6, sunburst_radii = c(1, 2)), "inner_radius")
})

test_that("radar limits can be set as a pair or one bound at a time", {
  d <- data.frame(k = LETTERS[1:3], x = 1:3)
  f <- function(...) radar_sunburst_data(d, "x", hierarchy = "k", ...)
  expect_identical(f(ylim = c(0, 4)), f(radar_limits = c(0, 4)))
  expect_identical(f(ymin = 0, ymax = 4), f(ylim = c(0, 4)))
  expect_equal(f(ymin = 0)$radar_limits, c(0, 3.1))
  expect_equal(f(ymax = 4)$radar_limits, c(.9, 4))
  expect_equal(f(stat = NA, ymax = -2)$radar_limits, c(-3, -2))
  expect_equal(f(ylim = c(-2147483647L, 2147483647L))$radar_limits,
               c(-2147483647, 2147483647))
  expect_error(f(ylim = c(0, 5), radar_limits = c(0, 5)), "radar_limits")
  expect_error(f(ymin = 0, radar_limits = c(0, 5)), "ymin")
  expect_error(f(ymax = 5, ylim = c(0, 5)), "ymax")
  expect_error(f(ymin = 2), "root .A.*outside.*ymin")
  expect_error(summarise_small(ymax = 8), "outside.*ymax.*rows")
  for (bad in list(NA, Inf, NaN, 1:2, matrix(1), "oops")) {
    expect_error(f(ymax = bad), "ymax")
    expect_error(f(ymin = bad), "ymin")
  }
  for (bad in list(0, c(1, NA), matrix(c(0, 5)), c(1, 1), c(5, 1), c(-1e308, 1e308))) {
    expect_error(f(ylim = bad), "ylim")
  }
  expect_error(f(ymin = 3, ymax = 3), "increasing")
})
