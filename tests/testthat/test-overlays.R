# The two "same" branches have different depths. One A record stops
# immediately, and C has no children at all.
polar_records <- function() {
  data.frame(root = c("A", "A", "A", "B", "B", "C"),
             child = c("same", "same", NA, "same", "same", NA),
             leaf = c("x", "x", NA, NA, NA, NA),
             score = c(2, 6, 1, 7, 9, 10), flag = c("z", "a", "a", "z", "a", "a"))
}

polar_example <- function(...) {
  radar_sunburst(polar_records(), hierarchy = c("root", "child", "leaf"),
                 stat = NA, inner_radius = 2, sunburst_radii = c(2, 2.4, 2.9, 3.8), ...)
}

marks <- function(p) radsun_extract(p, "overlays")
path_labels <- function(x) vapply(x$path, paste, "", collapse = "/", USE.NAMES = FALSE)

test_that("flowers attach to exposed arcs or to the full selected sector", {
  p <- polar_example(metrics = "score")
  expect_equal(nrow(marks(p)), 0L)
  x <- marks(p + geom_flower())
  paths <- c("A", "A/same/x", "B/same", "C")
  expect_setequal(path_labels(x), paths)
  i <- match(paths, path_labels(x))
  expect_equal(x$n[i], c(1, 2, 2, 1))
  expect_equal(x$value[i], c(1, 4, 8, 10))
  expect_equal(x$r0[i], c(2.4, 3.8, 2.9, 2.4))
  expect_equal(x$r1 - x$r0, .9 * x$value / 10)
  expect_equal(unique(x$position), "rim")
  expect_equal((x$end - x$start)[i] * 180 / pi, c(60, 120, 120, 60))
  expect_equal(x$end[i[1L]], x$start[i[2L]])
  x <- marks(p + geom_flower(levels = c(2, 3), stat = "max"))
  expect_setequal(x$level, 2:3)
  expect_equal(x$value[match(c("A/same/x", "B/same"), path_labels(x))], c(6, 9))
  x <- marks(p + geom_flower(levels = "all", allow_overlap = TRUE))
  expect_setequal(path_labels(x), c("A", "A/same", "A/same/x", "B", "B/same", "C"))
  expect_equal(x$value[match(c("A", "A/same", "B/same"), path_labels(x))], c(3, 4, 8))
  nodes <- radsun_extract(p, "nodes")
  j <- match(x$id, nodes$id)
  expect_equal(x$start, nodes$start[j])
  expect_equal(x$end, nodes$end[j])
  expect_equal(x$r0, c(2.4, 2.9, 3.8)[x$level])
})

test_that("petal sides meet at the chosen tip and close along the curved sector base", {
  p <- polar_example(style = "fan", fandegree = 240, rotation = 128) +
    geom_flower(ggplot2::aes(value = score), show = FALSE, height = .8, ylim = c(0, 10)) +
    flower_manual(path = c("B", "same"), show = TRUE, tip = .3)
  b <- ggplot2::ggplot_build(p)
  roles <- radsun_extract(b, "layers")
  xy <- b$data[[roles$index[roles$role == "flower"]]]
  m <- marks(b)
  sector <- subset(radsun_extract(b, "nodes"), id == m$id)
  expect_equal(m$start, sector$start)
  expect_equal(m$end, sector$end)
  expect_equal(m$r0, 2.9)
  expect_equal(m$r1, 2.9 + .8 * .8)
  r <- with(xy, sqrt(x^2 + y^2))
  tip <- which.max(r)
  expect_equal(r[tip], m$r1)
  expect_equal(sum(abs(r - m$r1) < 1e-10), 1)
  theta <- sector$start + .3 * (sector$end - sector$start)
  expect_equal(c(xy$x[tip], xy$y[tip]), m$r1 * c(sin(theta), cos(theta)))
  expect_equal(c(xy$x[1L], xy$y[1L]), m$r0 * c(sin(sector$start), cos(sector$start)))
  # A straight chord between end and start would leave the base inside the block.
  end <- min(which(seq_along(r) > tip & abs(r - m$r0) < 1e-10))
  expect_true(all(diff(r[seq_len(tip)]) > 0))
  expect_true(all(diff(r[tip:end]) < 0))
  base <- end:length(r)
  expect_gte(length(base), 24L)
  arc <- seq(sector$end, sector$start, length.out = length(base))
  expect_equal(xy$x[base], m$r0 * sin(arc))
  expect_equal(xy$y[base], m$r0 * cos(arc))
})

test_that("flower paths override defaults and shape controls change the curve", {
  p <- polar_example(metrics = "score") +
    geom_flower(levels = 2, show = FALSE, allow_overlap = TRUE) +
    flower_manual(path1 = c("B", "same"), show1 = TRUE, value1 = 5,
                  path2 = c("A", "same"), show2 = TRUE, alpha2 = .2) +
    flower_fill_manual(fil = "gold", alpha = .6, path1 = c("B", "same"), fill1 = "red") +
    flower_color_manual(path = c("A", "same"), col = "navy", linewidth = .5,
                        linetype = "dotted")
  rows <- marks(p)
  a <- rows[path_labels(rows) == "A/same", ]
  b <- rows[path_labels(rows) == "B/same", ]
  expect_equal(c(a$value, b$value), c(4, 5))
  expect_equal(c(a$alpha, b$alpha), c(.2, .6))
  expect_equal(c(a$fill, b$fill), c("gold", "red"))
  expect_equal(a$color, "navy")
  expect_equal(a$linewidth, .5)
  expect_equal(a$linetype, "dotted")
  q <- p + flower_shape_manual(path = c("B", "same"), curvature = .9, bend = .2, tip = .8)
  curve <- function(plot) {
    roles <- radsun_extract(plot, "layers")
    layers <- plot$layers[roles$index[roles$role == "flower"]]
    unlist(lapply(layers, function(layer) layer$data$x), use.names = FALSE)
  }
  expect_false(identical(curve(p), curve(q)))
  expect_equal(marks(q)$r1, marks(p)$r1)
  expect_no_warning(ggplot2::ggplotGrob(q))
  x <- marks(q + geom_flower(levels = 1, fill = "tomato") + flower_manual(fill = "limegreen"))
  expect_setequal(x$fill[x$level == 2], c("red", "gold"))
  expect_equal(unique(x$fill[x$level == 1]), "limegreen")
  named <- marks(polar_example() + geom_flower(levels = 1, allow_overlap = TRUE) +
                   scale_flower_manual(c(B = 42, C = 24)))
  expect_equal(named$value[match(c("A", "B", "C"), path_labels(named))], c(3, 42, 24))
  expect_error(scale_flower_manual(1:2), "named")
  expect_error(scale_flower_manual(c(A = 1, A = 2)), "distinct")
})

test_that("a common zero survives per-path heights on boxes with signed observations", {
  p <- polar_example() + geom_polarboxplot(ggplot2::aes(value = score - 5),
                                         height = 1, ylim = c(-5, 5)) +
    polarboxplot_manual(path = "C", height = .5)
  x <- marks(p)
  expect_equal(x$baseline, rep(4.3, nrow(x)))
  expect_equal(x$r1[path_labels(x) == "C"], 4.55)
  expect_true(all(x$r1 >= 3.8))
  petals <- marks(polar_example() +
                    geom_flower(ggplot2::aes(value = score - 5), ylim = c(-5, 5)))
  expect_equal(petals$r1 - petals$r0, (petals$value + 5) * .09)
})

test_that("mapped expressions and callbacks operate on the original rows", {
  d <- polar_records()
  p <- ggplot2::ggplot(d, ggplot2::aes(hierarchy = root, polar_value = score * 2,
                                       polar_stack = flag)) +
    geom_radsun(stat = "echofalse", inner_radius = 1.5)
  expect_false(any(c("polar_value", "polar_stack") %in% names(p$mapping)))
  x <- marks(p + geom_flower(stat = "p75"))
  expect_equal(x$value[match(LETTERS[1:3], path_labels(x))], c(8, 17, 20))
  x <- marks(p + geom_polarstackbar(stat = "sum"))
  expect_equal(sum(x$value), sum(d$score) * 2)
  f <- function(x, data, path, root, metric) {
    stopifnot(all(x == data$score), all(data$root == root), path[1] == root, metric == "score")
    max(x) - min(x) + 1
  }
  q <- p + geom_flower(ggplot2::aes(value = score)) + algorithm_flower_manual(f)
  x <- marks(q)
  expect_equal(x$value[match(LETTERS[1:3], path_labels(x))], c(6, 3, 1))
  x <- marks(p + geom_polarbar(ggplot2::aes(polar_value = "score")))
  expect_equal(x$value[match(LETTERS[1:3], path_labels(x))], c(3, 8, 10))
  expect_identical(p$data, d)
})

test_that("outer marks occupy only terminal intervals and follow reordered paths", {
  p <- polar_example(style = "fan", fandegree = 150, rotation = 35)
  bars <- function(align) geom_polarbar(ggplot2::aes(value = score), width = 1,
                                        align_zero = align, height = 1, ylim = c(0, 10))
  x <- marks(p + bars(TRUE))
  expect_equal(unique(x$baseline), 3.8)
  q <- p + bars(FALSE) + order_root_manual("C") + radius_root_manual(c(A = 90))
  b <- ggplot2::ggplot_build(q)
  expect_identical(marks(b), marks(q))
  x <- marks(b)
  idx <- match(c("A", "A/same/x", "B/same", "C"), path_labels(x))
  expect_equal(x$value[idx], c(1, 4, 8, 10))
  expect_equal(x$baseline[idx], c(2.4, 3.8, 2.9, 2.4))
  expect_equal(x$r1[idx], c(2.5, 4.2, 3.7, 3.4))
  expect_equal((x$end - x$start)[idx[1:2]] * 180 / pi, c(30, 60))
  expect_equal(x$end[idx[1]], x$start[idx[2]])
  expect_equal(sum(x$end - x$start) * 180 / pi, 150)
  expect_equal(min(x$start) * 180 / pi, 35 - 75)
})

test_that("bars grow outward from the centre, an inner circle or terminal sectors", {
  p <- polar_example()
  center <- marks(p + geom_polarbar(base_radius = 0, ymax = 4))
  expect_equal(unique(center$position), "inner_out")
  expect_equal(center$r0, rep(0, 3))
  expect_equal(center$r1, center$value / 2)
  expect_false(any(center$zero_line))
  ring <- marks(p + geom_polarbar(base_radius = .8, ymax = 4))
  expect_equal(unique(ring$position), "inner_out")
  expect_equal(ring$r0, rep(.8, 3))
  expect_equal(ring$r1, .8 + .3 * ring$value)
  q <- p + geom_polarbar(base_radius = 0, ymax = 4) +
    polarbar_manual(path = "C", value = 2, width = .4) +
    geom_polarbar(base_radius = -1, ymax = 4) +
    polarbar_manual(path = "C", value = 2, width = .4)
  x <- marks(q)
  expect_setequal(x$position, c("inner_out", "outer_out"))
  a <- x[path_labels(x) == "A", ]
  idx <- match(c("inner_out", "outer_out"), a$position)
  expect_equal(a$value[idx], c(3, 1))
  expect_equal(a$r0[idx], c(0, 3.8))
  expect_equal(a$r1[idx], c(1.5, 3.8 + .55 / 4))
  expect_equal(unique(x$value[path_labels(x) == "C"]), 2)
  expect_equal(marks(q + polarbar_manual(show = FALSE))$position, rep("inner_out", 3))
  d <- data.frame(k = "X", v = 5)
  z <- radar_sunburst(d, "v", hierarchy = "k", stat = NA)
  x <- marks(z + geom_polarbar(ymin = 2, ymax = 8, height = 1))
  expect_equal(x$r1 - x$r0, .5)
})

test_that("stacks start on a positive inner circle and accumulate outwards", {
  d <- data.frame(k = "A", v = c(2, 3, 4, 1, 1), g = c("z", "a", "b", "m", "z"))
  p <- radar_sunburst(d, hierarchy = "k", stat = NA, inner_radius = 1)
  palette <- c(a = "red", b = "green", m = "gold", z = "navy")
  means <- marks(p + geom_polarstackbar(ggplot2::aes(value = v, stack = g)))
  expect_equal(means$value, c(1.5, 3, 4, 1))
  expect_equal(means$to, c(1.5, 4.5, 8.5, 9.5))
  q <- p + geom_polarstackbar(ggplot2::aes(value = v, stack = g), stat = "sum",
                              base_radius = .45, stack_fills = palette)
  x <- marks(q)
  expect_equal(unique(x$position), "inner_out")
  expect_equal(unique(x$baseline), .45)
  expect_equal(x$stack, c("z", "a", "b", "m"))
  expect_equal(x$value, c(3, 3, 4, 1))
  expect_equal(x$fill, unname(palette[x$stack]))
  expect_equal(unique(x$ymin), 0)
  expect_equal(unique(x$ymax), 11)
  expect_equal(x$r0, c(.45, .6, .75, .95))
  expect_equal(x$r1, c(.6, .75, .95, 1))
  expect_equal(unique(marks(q + polarstackbar_manual(path = "A", alpha = .4))$alpha), .4)
  counts <- marks(p + geom_polarstackbar(ggplot2::aes(polar_stack = g)))
  expect_equal(counts$value, c(2, 1, 1, 1))
  expect_equal(unique(counts$baseline), .25)
  expect_equal(max(counts$r1), 1)
  expect_error(p + geom_polarstackbar(ggplot2::aes(value = v, stack = g), stat = "sum",
                                      ylim = c(0, 10)), "outside|limits|ylim")
})

test_that("boxes use a positive inner circle or the outer rim and lollipops use the rim", {
  p <- polar_example(metrics = "score")
  x <- marks(p + geom_polarboxplot(base_radius = .5, ylim = c(0, 10)))
  expect_equal(unique(x$position), "inner_out")
  expect_equal(x$origin, rep(.5, 3))
  expect_equal(x$r0, .5 + x$lower * .15)
  expect_equal(x$r1, .5 + x$upper * .15)
  x <- marks(p + geom_polarboxplot(base_radius = 1.2, ylim = c(0, 10)) +
               geom_polarboxplot(base_radius = -1, align_zero = FALSE, ylim = c(0, 10)))
  expect_setequal(x$position, c("inner_out", "outer_out"))
  inside <- x[x$position == "inner_out", ]
  expect_equal(inside$origin, rep(1.2, 3))
  expect_equal(inside$r1, 1.2 + inside$upper * .08)
  outside <- x[x$position == "outer_out", ]
  expect_equal(outside$origin, c(2.4, 2.9, 3.8)[outside$level])
  lollipops <- marks(p + geom_polarlollipop(align_zero = FALSE))
  expect_equal(unique(lollipops$position), "outer_out")
  expect_equal(lollipops$origin, c(2.4, 2.9, 3.8)[lollipops$level])
  expect_true(all(lollipops$r1 >= lollipops$r0))
})

test_that("unsupported origins and placements cannot be requested by layer or manual", {
  p <- polar_example(metrics = "score")
  expect_error(p + geom_flower(origin = "center"), "origin|rim")
  stack <- ggplot2::aes(stack = flag)
  for (geom in list(geom_polarbar, geom_polarboxplot, geom_polarlollipop, geom_polarstackbar)) {
    expect_error(p + geom(inner_in = TRUE), "inner_in")
    expect_error(p + geom(inner_out = TRUE), "inner_out")
    expect_error(p + geom(outer_out = TRUE), "outer_out")
    for (r in c(-.9999, -.5, -.0001)) {
      expect_error(p + geom(ggplot2::aes(value = score), base_radius = r), "base_radius")
    }
  }
  for (geom in list(geom_polarbar, geom_polarboxplot)) {
    for (r in list(-.1, 2, 2.1, NA_real_, Inf, matrix(.5), c(.5, .8))) {
      expect_error(p + geom(base_radius = r), "base_radius|inner_radius")
    }
    expect_error(p + geom(base_radius = .75, height = 1.5), "height")
  }
  expect_error(p + geom_polarstackbar(stack, align_zero = TRUE), "align_zero")
  expect_error(p + geom_polarstackbar(stack, base_radius = 0), "base_radius")
  expect_error(p + geom_polarstackbar(stack, base_radius = -1), "base_radius")
  expect_error(p + geom_polarboxplot(base_radius = 0), "base_radius")
  expect_error(p + geom_polarlollipop(base_radius = 0), "base_radius")
  expect_error(p + geom_polarlollipop(base_radius = .5), "base_radius")
  expect_error(flower_manual(path = "A", origin = "center"), "origin")
  expect_error(flower_manual(path = "A", allow_overlap = TRUE), "allow_overlap")
  expect_error(p + geom_flower(ggplot2::aes(allow_overlap = TRUE)), "allow_overlap")
  expect_error(p + geom_flower(allow_overlap = list(A = TRUE)), "allow_overlap")
  expect_error(polarstackbar_manual(path = "A", outer_out = TRUE), "outer_out")
  expect_error(polarlollipop_manual(path = "A", inner_out = TRUE), "inner_out")
  expect_error(polarboxplot_manual(path = "A", base_radius = 0), "base_radius")
  expect_error(polarbar_manual(path = "A", inner_in = TRUE), "inner_in")
})

test_that("outward bars, stacks and lollipops reject negative lengths", {
  p <- polar_example(metrics = "score")
  for (geom in list(geom_polarbar, geom_polarlollipop)) {
    expect_error(p + geom(ggplot2::aes(value = -score)), "non-negative|negative|outward")
    expect_error(p + geom(ymin = -1), "ymin|non-negative")
  }
  expect_error(p + geom_polarbar() + polarbar_manual(path = "C", value = -1),
               "non-negative|negative|outward")
  expect_error(p + geom_polarstackbar(ggplot2::aes(stack = flag, value = -score)),
               "non-negative|negative|outward")
  expect_error(p + geom_polarstackbar(ggplot2::aes(stack = flag), ylim = c(-1, 40)),
               "ylim|non-negative")
  expect_error(p + geom_polarstackbar(ggplot2::aes(stack = flag), ymin = 1),
               "ymin|outside|zero")
  expect_error(p + geom_polarstackbar(ggplot2::aes(stack = flag), ymin = 1, show = FALSE),
               "ymin|zero")
})

test_that("lollipop endpoints, box hinges, whiskers and outliers are in data units", {
  d <- data.frame(k = c(rep("A", 5), "B"), v = c(1, 2, 3, 4, 100, 5))
  p <- radar_sunburst(d, "v", hierarchy = "k", stat = NA, inner_radius = 1)
  q <- p + geom_polarlollipop(stat = "median", height = 1, ylim = c(0, 10)) +
    polarlollipop_manual(path = "A", size = 3) + geom_polarboxplot()
  x <- marks(q)
  a <- x[path_labels(x) == "A" & x$geom == "polarlollipop", ]
  expect_equal(a$value, 3)
  expect_equal(a$size, 3)
  expect_equal(sqrt(a$x^2 + a$y^2), a$baseline + .3)
  a <- x[path_labels(x) == "A" & x$geom == "polarboxplot", ]
  expect_equal(c(a$whisker_min, a$lower, a$middle, a$upper, a$whisker_max), c(1, 2, 3, 4, 4))
  expect_equal(a$outliers[[1]], 100)
  expect_equal(a$ymax, 100)
  boxes <- marks(p + geom_polarboxplot() + polarboxplot_manual(outliers = FALSE))
  expect_equal(unique(boxes$ymax), 5)
  b <- boxes[path_labels(boxes) == "B", ]
  expect_equal(c(b$lower, b$value, b$upper), rep(5, 3))
  expect_no_warning(ggplot2::ggplotGrob(q))
})

test_that("all overlay roles survive composition, themes and interactive conversion", {
  d <- polar_records()
  p <- radar_sunburst(d, "score", hierarchy = "root", ylim = c(0, 12)) +
    geom_flower() + geom_polarbar() + geom_polarstackbar(ggplot2::aes(stack = flag)) +
    geom_polarlollipop() + geom_polarboxplot() +
    ggplot2::annotate("point", x = 0, y = 0) + theme_radsun_paper()
  expect_no_warning(b <- ggplot2::ggplot_build(p))
  roles <- radsun_extract(b, "layers")
  kinds <- c("flower", "polarbar", "polarstackbar", "polarlollipop", "polarboxplot")
  expect_setequal(marks(b)$geom, kinds)
  expect_true(all(c(kinds, "zero_line") %in% roles$role))
  expect_equal(max(roles$index), length(b$data) - 1L)
  expect_equal(nrow(radsun_extract(b, "points")), 3L)
  skip_if_not_installed("plotly")
  expect_no_warning(w <- radar_sunburstly(p))
  hover <- unlist(lapply(w$x$data, function(trace) trace$text))
  for (kind in kinds) {
    layers <- p$layers[roles$index[roles$role == kind]]
    labels <- unlist(lapply(layers, function(layer) layer$data$tooltip))
    expect_true(any(nzchar(labels) & labels %in% hover), info = kind)
  }
  expect_equal(w$x$layout$yaxis$scaleanchor, "x")
})

test_that("overlay errors name the bad input, mapping or path", {
  p <- polar_example()
  expect_error(ggplot2::ggplot() + geom_flower(), "geom_radsun")
  expect_error(p + flower_manual(fill = "red"), "geom_flower")
  expect_error(p + geom_flower() + flower_manual(path = "same", show = FALSE), "path")
  expect_error(flower_manual(path1 = "A", alpha2 = .5), "path")
  expect_error(flower_manual(path = "A", col = "red", colour = "navy"), "distinct")
  expect_error(polarboxplot_manual(value = 5), "value")
  expect_error(algorithm_flower_manual(3), "fun")
  expect_error(geom_flower(mapping = list()), "aes")
  expect_error(geom_flower(ggplot2::aes(value = score, polar_value = score)), "value")
  expect_error(geom_polarbar(ggplot2::aes(stack = flag)), "stack")
  expect_error(geom_flower(stat = "echofalse"), "show")
  expect_error(geom_flower(stat = "unknown"), "stat")
  for (bad in list(0, 1.5, c(1, 1), NA, "leaf")) expect_error(geom_flower(levels = bad), "levels")
  expect_error(geom_flower(allow_overlap = 1), "allow_overlap")
  expect_error(geom_polarbar(align_zero = matrix(TRUE)), "align_zero")
  expect_error(geom_flower(col = "black", color = "blue"), "color")
  expect_error(geom_flower(curvature = 0), "curvature")
  expect_error(flower_shape_manual(tip = 1.1), "tip")
  expect_error(flower_manual(bend = -.2), "bend")
  expect_error(geom_polarbar(width = 0), "width")
  expect_error(geom_polarbar(align_zero = NA), "align_zero")
  expect_error(geom_polarbar(outer_out = 1), "outer_out")
  expect_error(geom_polarlollipop(size = -1), "size")
  expect_error(geom_polarboxplot(coef = -1), "coef")
  expect_error(p + geom_polarboxplot(), "value|metric")
  expect_error(p + geom_polarstackbar(), "stack")
  expect_error(p + geom_polarbar(ggplot2::aes(value = root)), "value|numeric")
  expect_error(p + geom_flower(ggplot2::aes(value = score / 0)), "finite|value")
  expect_error(p + geom_flower(ggplot2::aes(value = score), stat = range), "finite|stat")
  expect_error(p + geom_polarbar(ylim = c(0, 5), ymax = 6), "ylim")
  expect_error(p + geom_polarbar(ylim = c(0, 1)), "outside|ylim")
  z <- radar_sunburst(polar_records(), hierarchy = "root", stat = "echofalse")
  expect_error(z + geom_polarbar(base_radius = 0), "inner_radius|radius")
})

test_that("opacity is applied once to polygon faces and outlines", {
  p <- polar_example() + geom_flower(color = "red", fill = "transparent", alpha = .5) +
    flower_manual(path = "A", alpha = 0)
  b <- ggplot2::ggplot_build(p)
  roles <- radsun_extract(b, "layers")
  polygons <- b$data[roles$index[roles$role == "flower"]]
  fills <- unlist(lapply(polygons, function(x) x$fill))
  edges <- unlist(lapply(polygons, function(x) x$colour))
  expect_true(all(grDevices::col2rgb(fills, alpha = TRUE)[4L, ] == 0))
  expect_setequal(grDevices::col2rgb(edges, alpha = TRUE)[4L, ], c(0, 128))
  expect_no_warning(ggplot2::ggplotGrob(p))
})
