# The A branch has both a terminal interval and a child, while B has
# no room for a terminal mark. Both children have the same label.
input_plot <- function() {
  d <- data.frame(root = c("A", "A", "A", "B", "B", "C"),
                  child = c("same", "same", NA, "same", "same", NA),
                  score = c(2, 6, 1, 7, 9, 10))
  ggplot2::ggplot(d, ggplot2::aes(hierarchy = c(root, child), metrics = score)) +
    geom_radsun(stat = "echofalse", inner_radius = 2, sunburst_radii = c(2, 2.4, 3.8),
                style = "fan", fandegree = 150, rotation = 35)
}

input_marks <- function(p) {
  x <- radsun_extract(p, "overlays")
  x$key <- vapply(x$path, paste, "", collapse = "/", USE.NAMES = FALSE)
  x
}

input_layers <- function(p, role) {
  b <- ggplot2::ggplot_build(p)
  roles <- radsun_extract(b, "layers")
  b$data[roles$index[roles$role == role]]
}

test_that("a separate table matches paths without re-counting the hierarchy", {
  p <- input_plot()
  d <- data.frame(root = c("B", "A", "A", "A", "A"),
                  child = c("same", NA, "same", NA, NA),
                  score = c(20, 1, 8, 6, 5))
  x <- input_marks(p + geom_polarbar(df = d))
  expect_equal(x$key, c("A", "A/same", "B/same"))
  # A column with the same name as a base metric is not an implicit mapping.
  expect_equal(x$value, c(3, 1, 1))
  original <- input_marks(p + geom_polarbar(width = 1))
  expect_equal(original$value, c(1, 4, 8, 10))
  names(d) <- c("region", "site", "amount")
  mapping <- ggplot2::aes(hierarchy = c(region, site), value = amount * 2)
  for (geom in list(geom_flower, geom_polarbar, geom_polarlollipop)) {
    q <- p + geom(mapping, df = d, width = 1)
    x <- input_marks(q)
    expect_equal(x$key, original$key[1:3])
    expect_equal(x$n, c(3, 1, 1))
    expect_equal(x$value, c(8, 16, 40))
    expect_equal(x$start, original$start[1:3])
    expect_equal(x$end, original$end[1:3])
    expect_identical(radsun_extract(q, "nodes"), radsun_extract(p, "nodes"))
    expect_identical(q$data, p$data)
  }
  q <- p + geom_polarboxplot(mapping, stat = "boxplot", df = d)
  x <- input_marks(q)
  expect_equal(x$middle, c(10, 16, 40))
  expect_equal(x$lower, c(6, 16, 40))
  expect_equal(x$upper, c(11, 16, 40))
})

test_that("prefix tables can summarise roots and cover selected parent sectors", {
  p <- input_plot()
  d <- data.frame(root = c("B", "A", "B"), amount = c(2, 4, 10))
  mapping <- ggplot2::aes(value = amount)
  q <- p + geom_flower(mapping, df = d, levels = 1, allow_overlap = TRUE) +
    geom_polarbar(mapping, df = d, base_radius = 0) +
    geom_polarboxplot(mapping, df = d, base_radius = .2)
  x <- input_marks(q)
  expect_equal(x$key, rep(c("A", "B"), 3))
  expect_equal(x$value, rep(c(4, 6), 3))
  expect_equal(x$n, rep(c(1, 2), 3))
  expect_equal((x$end[1:2] - x$start[1:2]) * 180 / pi, c(75, 50))
  expect_no_warning(ggplot2::ggplotGrob(q))
  expect_error(p + geom_polarbar(mapping, df = d), "terminal|exposed|path|B")
  expect_error(p + geom_flower(mapping, df = d), "terminal|exposed|path|B")
})

test_that("invalid external paths and columns point to the layer input", {
  p <- input_plot()
  expect_error(p + geom_polarbar(df = list(root = "A")), "df|data.frame")
  expect_error(p + geom_polarbar(df = data.frame(child = "same")), "root|hierarchy")
  expect_error(p + geom_polarbar(df = data.frame(root = NA_character_, child = "same")),
               "root|hierarchy|missing|path")
  expect_error(p + geom_polarbar(df = data.frame(root = "C", child = "same")),
               "same|path|unknown")
  expect_error(p + geom_polarbar(df = data.frame(root = "UNKNOWN")), "UNKNOWN|path|unknown")
  deep <- radar_sunburst(data.frame(root = "A", child = "same", leaf = "x"),
                         hierarchy = c("root", "child", "leaf"), stat = NA)
  gap <- data.frame(root = "A", child = NA_character_, leaf = "x")
  expect_error(deep + geom_polarbar(df = gap), "hierarchy|child|missing|path|gap")
  expect_error(deep + geom_polarbar(df = gap[c("root", "leaf")]), "hierarchy|child|missing|path|gap")
  expect_error(p + geom_polarlollipop(ggplot2::aes(length = score), df = data.frame(root = "C")),
               "score|value|length")
  expect_error(p + geom_polarboxplot(df = data.frame(root = "C", score = 1)), "value|metric")
})

test_that("identity accepts one value per displayed path or stack segment", {
  p <- input_plot()
  d <- data.frame(root = c("A", "C"), v = c(12, 14), group = "a")
  for (geom in list(geom_flower, geom_polarbar, geom_polarlollipop)) {
    q <- p + geom(ggplot2::aes(value = v), df = d, stat = "identity")
    expect_equal(input_marks(q)$value, c(12, 14))
    expect_error(p + geom(stat = "identity"), "identity|one value|one row")
  }
  d <- rbind(d, data.frame(root = "A", v = 2, group = "b"))
  mapping <- ggplot2::aes(stack = group, value = v)
  x <- input_marks(p + geom_polarstackbar(mapping, df = d, stat = "identity"))
  expect_equal(x$key, c("A", "A", "C"))
  expect_equal(x$stack, c("a", "b", "a"))
  expect_equal(x$value, c(12, 2, 14))
  expect_equal(x$to, c(12, 14, 14))
  expect_error(p + geom_polarstackbar(mapping, df = rbind(d, d[1, ]), stat = "identity"),
               "identity|one value|one row")
})

test_that("wide and long stacks reduce each segment independently", {
  p <- input_plot()
  d <- data.frame(root = c("A", "A", "B"), early = c(3, 5, 6), late = c(9, 1, 2))
  long <- data.frame(root = rep(d$root, 2), part = rep(c("early", "late"), each = 3),
                     amount = c(d$early, d$late))
  wide <- ggplot2::aes(metrics = c(early, late))
  x <- input_marks(p + geom_polarstackbar(wide, df = d))
  y <- input_marks(p + geom_polarstackbar(ggplot2::aes(stack = part, value = amount), df = long))
  expect_equal(x$key, c("A", "A", "B", "B"))
  expect_equal(x$stack, c("early", "late", "early", "late"))
  expect_equal(x$value, c(4, 5, 6, 2))
  expect_equal(x$to, c(4, 9, 6, 8))
  for (field in c("key", "stack", "value", "from", "to", "r0", "r1", "fill")) {
    expect_equal(x[[field]], y[[field]], info = field)
  }
  expect_equal(input_marks(p + geom_polarstackbar(wide, df = d, stat = "sum"))$value,
               c(8, 10, 6, 2))
  expect_error(p + geom_polarstackbar(wide, df = d, stat = "identity"), "identity|one")
  expect_error(p + geom_polarstackbar(ggplot2::aes(stack = root, metrics = c(early, late)),
                                       df = d), "stack|metrics")
  # A radar metric alone must not replace counts on a stack-only mapping.
  z <- input_marks(p + geom_polarstackbar(ggplot2::aes(stack = root, width = score / 10)))
  expect_equal(z$value, c(3, 2, 1))
  expect_equal(z$width, c(.3, .8, 1))
})

test_that("precomputed boxes require complete, ordered five-number summaries", {
  p <- input_plot()
  d <- data.frame(root = c("C", "A"), lo = c(-5, 1), q1 = c(-3, 2), med = c(0, 3),
                  q3 = c(2, 3), hi = c(6, 3))
  five <- ggplot2::aes(ymin = lo, lower = q1, middle = med, upper = q3, ymax = hi)
  box <- function(data) p + geom_polarboxplot(five, df = data, stat = "identity",
                                             ylim = c(-6, 6))
  x <- input_marks(box(d))
  expect_equal(x$key, c("A", "C"))
  expect_equal(x$whisker_min, c(1, -5))
  expect_equal(x$lower, c(2, -3))
  expect_equal(x$middle, c(3, 0))
  expect_equal(x$upper, c(3, 2))
  expect_equal(x$whisker_max, c(3, 6))
  expect_equal(lengths(x$outliers), c(0, 0))
  expect_equal(unique(x$ymin), -6)
  expect_no_warning(ggplot2::ggplotGrob(box(d)))
  expect_error(box(rbind(d, d[1, ])), "identity|one")
  expect_error(box(transform(d, med = 4)), "order|lower|middle|upper|whisker")
  expect_error(box(transform(d, med = NA_real_)), "finite|middle|missing")
  expect_error(p + geom_polarboxplot(ggplot2::aes(ymin = lo, ymax = hi), df = d,
                                      stat = "identity"), "identity|lower|five")
  expect_error(p + geom_polarboxplot(five, df = d), "identity|five")
  expect_error(p + geom_polarboxplot(stat = "mean"), "stat")
})

test_that("mapped box styles use the observations of each path", {
  p <- input_plot()
  d <- data.frame(root = rep(c("A", "C"), each = 5), score = rep(c(1:4, 20), 2),
                  fence = rep(c(1.5, 10), each = 5), visible = TRUE)
  mapping <- ggplot2::aes(value = score, coef = fence, outliers = visible, size = score)
  x <- input_marks(p + geom_polarboxplot(mapping, df = d, style_stat = list(size = "median")))
  expect_equal(x$whisker_max, c(4, 20))
  expect_equal(x$outliers[[1]], 20)
  expect_length(x$outliers[[2]], 0)
  expect_equal(x$size, c(3, 3))
  d$visible[1:3] <- FALSE
  x <- input_marks(p + geom_polarboxplot(mapping, df = d))
  expect_length(x$outliers[[1]], 0)
})

test_that("zero line defaults depend on alignment, lift and scale limits", {
  p <- input_plot()
  for (geom in list(geom_polarbar, geom_polarlollipop, geom_polarboxplot)) {
    x <- input_marks(p + geom())
    expect_true(all(x$zero_line))
    expect_equal(unique(x$baseline), 3.8)
    expect_equal(unique(x$zero_color), "#B3B3B3")
    expect_equal(unique(x$zero_alpha), 1)
    expect_equal(unique(x$zero_linewidth), .4)
    expect_equal(unique(x$zero_linetype), "dashed")
    direct <- input_marks(p + geom(base_radius = -1, zero_align = FALSE))
    expect_false(any(direct$zero_line))
    expect_equal(direct$baseline, c(2.4, 3.8, 3.8, 2.4))
    raised <- input_marks(p + geom(base_radius = -1.25, align_zero = FALSE))
    expect_true(all(raised$zero_line))
    expect_equal(raised$baseline, direct$baseline + .25)
    expect_equal(raised$r1, direct$r1 + .25)
    expect_equal(unique(input_marks(p + geom(base_radius = -1.25))$baseline), 4.05)
    expect_length(input_layers(p + geom(align_zero = FALSE), "zero_line"), 0)
    expect_length(input_layers(p + geom(base_radius = -1.5, zero_line = FALSE), "zero_line"), 0)
    expect_length(input_layers(p + geom(ylim = c(1, 11), zero_line = TRUE), "zero_line"), 0)
  }
  q <- p + geom_polarbar(base_radius = .2) + geom_polarboxplot(base_radius = .3) +
    geom_polarstackbar(ggplot2::aes(stack = root))
  expect_length(input_layers(q, "zero_line"), 0)
})

test_that("zero lines cover the exposed arcs even when marks are narrow", {
  p <- input_plot()
  q <- p + geom_polarbar(width = .3, zero_color = "red", zero_alpha = .5,
                         zero_linewidth = 1.2, zero_linetype = "dotted")
  layers <- input_layers(q, "zero_line")
  expect_length(layers, 1)
  d <- layers[[1L]]
  expect_length(unique(d$group), 1)
  expect_equal(range(sqrt(d$x^2 + d$y^2)), rep(3.8, 2))
  expect_equal(range(atan2(d$x, d$y)) * 180 / pi, c(-40, 110))
  expect_equal(unique(d$linetype), "dotted")
  expect_equal(unique(d$linewidth), 1.2)
  expect_equal(as.vector(grDevices::col2rgb(unique(d$colour), alpha = TRUE)), c(255, 0, 0, 128))
  q <- p + geom_polarlollipop(align_zero = FALSE, width = .25, zero_line = TRUE)
  d <- do.call(rbind, input_layers(q, "zero_line"))
  r <- sqrt(d$x^2 + d$y^2)
  theta <- atan2(d$x, d$y) * 180 / pi
  # A and C stop on the first ring. The middle two arcs fill the second.
  expect_equal(range(theta[abs(r - 3.8) < 1e-8]), c(-15, 85))
  near <- theta[abs(r - 2.4) < 1e-8]
  expect_equal(range(near[near < 0]), c(-40, -15))
  expect_equal(range(near[near > 0]), c(85, 110))
  q <- p + geom_polarboxplot(ggplot2::aes(value = score - 5), height = 1,
                             ylim = c(-5, 5), base_radius = -1.2)
  d <- input_layers(q, "zero_line")[[1L]]
  expect_equal(range(sqrt(d$x^2 + d$y^2)), rep(4.5, 2))
})

test_that("invalid zero settings are diagnosed by name", {
  p <- input_plot()
  expect_error(p + geom_polarbar(align_zero = TRUE, zero_align = FALSE), "align_zero|zero_align")
  expect_error(p + geom_polarbar(zero_line = 1), "zero_line")
  expect_error(p + geom_polarbar(zero_alpha = 1.1), "zero_alpha")
  expect_error(p + geom_polarbar(zero_linewidth = -1), "zero_linewidth")
  expect_error(p + geom_polarbar(zero_color = "not-a-colour"), "zero_color")
  expect_error(p + geom_polarbar(zero_linetype = "bad!"), "linetype")
})

test_that("a sparse layer uses the full zero arc only when aligned", {
  p <- input_plot()
  d <- data.frame(root = c("C", "A"), v = c(1, 2), ink = c("red", "green"))
  chart <- function(align) {
    p + geom_polarlollipop(ggplot2::aes(length = v, point_fill = ink), df = d,
                           point_fill = list(A = "navy"), align_zero = align, zero_line = TRUE)
  }
  aligned <- input_layers(chart(TRUE), "zero_line")[[1L]]
  expect_length(unique(aligned$group), 1)
  expect_equal(range(atan2(aligned$x, aligned$y)) * 180 / pi, c(-40, 110))
  q <- chart(FALSE)
  local <- input_layers(q, "zero_line")[[1L]]
  expect_length(unique(local$group), 2)
  theta <- atan2(local$x, local$y) * 180 / pi
  expect_true(all(theta <= -15 + 1e-8 | theta >= 85 - 1e-8))
  expect_equal(input_marks(q)$point_fill, c("navy", "red"))
  x <- input_marks(q + polarlollipop_manual(path = "A", point_fill = "gold", length = 9))
  expect_equal(x$point_fill, c("gold", "red"))
  expect_equal(x$value, c(9, 1))
})

test_that("lollipop lengths and appearance can use different statistics", {
  p <- input_plot()
  d <- data.frame(root = c("A", "A", "A", "C"), v = c(1, 3, 8, 10),
                  area = c(2, 4, 9, 6), ink = c("red", "navy", "navy", "gold"),
                  glyph = c("square", "circle", "square", "triangle"),
                  active = c(TRUE, FALSE, TRUE, TRUE))
  mapping <- ggplot2::aes(length = v, size = area, point_fill = ink, shape = glyph,
                          point_alpha = area / 10, linewidth = v / 10, show = active)
  x <- input_marks(p + geom_polarlollipop(mapping, df = d))
  expect_equal(x$key, c("A", "C"))
  expect_equal(x$value, c(4, 10))
  expect_equal(x$size, c(5, 6))
  expect_equal(x$point_fill, c("navy", "gold"))
  expect_equal(x$shape, c("square", "triangle"))
  expect_equal(x$point_alpha, c(.5, .6))
  expect_equal(x$linewidth, c(.4, 1))
  q <- p + geom_polarlollipop(mapping, df = d, stat = "median",
                              style_stat = list(size = "max", linewidth = "min"))
  x <- input_marks(q)
  expect_equal(x$value, c(3, 10))
  expect_equal(x$size, c(9, 6))
  expect_equal(x$linewidth, c(.1, 1))
  expect_equal(x$point_alpha, c(.5, .6))
  x <- input_marks(q + polarlollipop_manual(path = "A", value = 2, size = 1, shape = "diamond"))
  expect_equal(x$value, c(2, 10))
  expect_equal(x$size, c(1, 6))
  expect_equal(x$shape, c("diamond", "triangle"))
  expect_no_warning(ggplot2::ggplotGrob(q))
})

test_that("point interiors and outlines render independently of stems", {
  p <- input_plot() +
    geom_polarlollipop(df = data.frame(root = "C"), length = list(5), shape = "square",
                       point_fill = "blue", point_color = "red", point_alpha = .5,
                       point_stroke = .7, size = 4, color = "black", linewidth = 1.1,
                       linetype = "dotted", alpha = 1)
  layers <- input_layers(p, "polarlollipop")
  is_dot <- vapply(layers, function(x) "shape" %in% names(x), logical(1))
  expect_equal(sum(is_dot), 1)
  point <- layers[is_dot][[1L]]
  stem <- layers[!is_dot][[1L]]
  expect_equal(point$shape, 22)
  expect_equal(point$size, 4)
  expect_equal(point$stroke, .7)
  expect_equal(as.vector(grDevices::col2rgb(point$fill, alpha = TRUE)), c(0, 0, 255, 128))
  expect_equal(as.vector(grDevices::col2rgb(point$colour, alpha = TRUE)), c(255, 0, 0, 128))
  expect_equal(unique(stem$linewidth), 1.1)
  expect_equal(unique(stem$linetype), "dotted")
  expect_equal(as.vector(grDevices::col2rgb(unique(stem$colour), alpha = TRUE)), c(0, 0, 0, 255))
  expect_equal(c(point$x, point$y), c(stem$x[2], stem$y[2]))
})

test_that("ordered lists follow display order while named paths stay anchored", {
  p <- input_plot() + order_root_manual("C")
  q <- p + geom_polarlollipop(length = list(11, 12, 13, 14), size = list(1, 2, 3, 4),
                              point_fill = list("A/same" = "navy", "B/same" = "gold"))
  x <- input_marks(q)
  expect_equal(x$key[1], "C")
  expect_equal(x$value, 11:14)
  expect_equal(x$size, 1:4)
  expect_equal(x$point_fill[match(c("A/same", "B/same"), x$key)], c("navy", "gold"))
  x <- input_marks(q + polarlollipop_manual(path = c("B", "same"), point_fill = "red"))
  expect_equal(x$point_fill[x$key == "B/same"], "red")
  x <- input_marks(p + geom_polarbar(value = list("B/same" = 25), show = list("A" = FALSE)))
  expect_setequal(x$key, c("C", "A/same", "B/same"))
  expect_equal(x$value[x$key == "B/same"], 25)
  expect_equal(x$value[x$key == "A/same"], 4)
})

test_that("petals and bars aggregate mapped numeric aesthetics before rendering", {
  p <- input_plot()
  q <- p + geom_flower(ggplot2::aes(curvature = score / 10, bend = score / 20,
                                    tip = score / 12, fill = score, width = score / 10),
                       style_stat = list(tip = "min"), height = list("B/same" = 1.2))
  x <- input_marks(q)
  expect_equal(x$curvature, c(.1, .4, .8, 1))
  expect_equal(x$width, x$curvature)
  expect_equal(x$bend, c(.05, .2, .4, .5))
  expect_equal(x$tip, c(1, 2, 7, 10) / 12)
  expect_equal(x$height, c(.9, .9, 1.2, .9))
  expect_equal(grDevices::col2rgb(x$fill[c(1, 4)]), grDevices::col2rgb(c("#D8EAF3", "#17476B")))
  expect_no_warning(ggplot2::ggplotGrob(q))
  x <- input_marks(p + geom_polarbar(ggplot2::aes(height = score / 10, color = score),
                                      style_stat = list(height = "max")))
  expect_equal(x$height, c(.1, .6, .9, 1))
  expect_equal(grDevices::col2rgb(x$color[c(1, 4)]), grDevices::col2rgb(c("#D8EAF3", "#17476B")))
})

test_that("ambiguous mappings, invalid lists and style statistics are rejected", {
  p <- input_plot()
  expect_error(p + geom_polarlollipop(ggplot2::aes(value = score, length = score)), "value|length")
  expect_error(p + geom_polarlollipop(size = list(1, 2)), "size|length|list")
  expect_error(p + geom_polarbar(fill = list("A/missing" = "red")), "path|missing|fill")
  expect_error(p + geom_polarlollipop(shape = "cross"), "shape")
  expect_error(p + geom_polarlollipop(point_stroke = -1), "point_stroke")
  expect_error(p + geom_polarlollipop(point_alpha = 1.2), "point_alpha")
  expect_error(p + geom_flower(ggplot2::aes(width = score)), "width")
  expect_error(p + geom_flower(style_stat = list(unknown = "max")), "style_stat|unknown")
  expect_error(p + geom_polarlollipop(ggplot2::aes(size = score),
                                      style_stat = list(size = "unknown")), "stat|unknown")
})

test_that("a global manual field resets lists and mappings but keeps path overrides", {
  p <- input_plot() +
    geom_polarlollipop(ggplot2::aes(size = score, point_fill = score),
                       size = list("A/same" = 3), style_stat = list(size = "max")) +
    polarlollipop_manual(path = "C", size = 8, point_fill = "blue") +
    polarlollipop_manual(size = 2, point_fill = "red")
  x <- input_marks(p)
  expect_equal(x$size, c(2, 2, 2, 8))
  expect_equal(x$point_fill, c("red", "red", "red", "blue"))
  expect_equal(x$value, c(1, 4, 8, 10))
})
