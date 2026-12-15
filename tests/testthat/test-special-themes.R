theme_plot <- function(...) {
  d <- data.frame(key = c("A","A","B","C","D"), child = letters[1:5], x = 1:5, y = 5:1)
  ggplot2::ggplot(d, ggplot2::aes(metrics = c(x,y), hierarchy = c(key,child))) +
    geom_radsun(radar_limits = c(0, 6), ticks = c(0, 3, 6), ...)
}

role_table <- function(b, name) {
  m <- radsun_extract(b, "layers")
  b$data[[m$index[m$role == name][1]]]
}

test_that("a theme changes both aesthetics and furniture on the same plot", {
  base <- theme_plot() + ggplot2::labs(fill = "Classes", colour = "Scores")
  original <- ggplot2::ggplot_build(base)
  for (th in list(theme_radsun_paper(), theme_radsun_night(), theme_radsun_report())) {
    expect_true(inherits(th, "theme"))
    q <- base + th
    built <- ggplot2::ggplot_build(q)
    expect_identical(radsun_extract(built), radsun_extract(base))
    expect_false(identical(role_table(built, "grid")$colour, role_table(original, "grid")$colour))
    expect_false(identical(role_table(built, "blocks")$fill[1], role_table(original, "blocks")$fill[1]))
    expect_false(identical(role_table(built, "points")$colour, role_table(original, "points")$colour))
    expect_identical(q$labels$fill, "Classes")
    expect_identical(q$labels$colour, "Scores")
    expect_equal(built$plot$scales$get_scales("fill")$get_labels(), LETTERS[1:4])
    expect_true(q$theme$legend.position %in% c("right", "bottom"))
  }
  expect_equal(ggplot2::ggplot_build(base)$data, original$data)
  q <- base + theme_radsun_night() + theme_radsun_paper()
  expect_equal(ggplot2::ggplot_build(q)$data, ggplot2::ggplot_build(base + theme_radsun_paper())$data)
  q <- base + theme_radsun_night() + ggplot2::theme(legend.position = "none")
  expect_equal(q$theme$legend.position, "none")
})

test_that("layer options and user scales win and manual styles survive theme changes", {
  base <- theme_plot(line_width = .31, label_face = "italic", radar_gap = .1,
                     sunburst_radii = c(1.1, 1.6, 2.1)) +
    ggplot2::scale_colour_manual(values = c(x = "red", y = "blue")) +
    ggplot2::scale_fill_manual(values = c(A = "navy", B = "gold", C = "grey", D = "red")) +
    sunburst_text_manual(path = "A", label = "Art") + ggplot2::annotate("point", x = 0, y = 0)
  p <- base + theme_radsun_paper(grid_colour = "orange", axis_width = .47) +
    order_root_manual("B")
  b <- ggplot2::ggplot_build(p)
  expect_setequal(role_table(b, "points")$colour, c("red","blue"))
  expect_setequal(role_table(b, "blocks")$fill, c("navy","gold","grey","red"))
  expect_equal(unique(role_table(b, "grid")$colour), "orange")
  expect_equal(unique(role_table(b, "axes")$linewidth), .47)
  expect_equal(unique(role_table(b, "lines")$linewidth), .31)
  expect_true("Art" %in% role_table(b, "labels")$label)
  expect_equal(unique(role_table(b, "labels")$fontface), "italic")
  expect_equal(max(radsun_extract(b, "layers")$index), length(b$data) - 1L)
  expect_error(theme_radsun_night(grid_colour = "bad!"), "colour")
})

test_that("open coordinate grids reach both edges, including the outer tick", {
  for (style in c("semicircle", "fan")) {
    q <- theme_plot(style = style, fan_angle = 90)
    b <- ggplot2::ggplot_build(q)
    arc <- role_table(b, "grid")
    edge <- role_table(b, "boundaries")
    circle <- arc[arc$group == max(arc$group), ]
    expect_equal(circle$x[c(1,nrow(circle))], edge$xend, tolerance = 1e-8)
    expect_equal(circle$y[c(1,nrow(circle))], edge$yend, tolerance = 1e-8)
    expect_equal(circle$x^2 + circle$y^2, rep(1, nrow(circle)))
    expect_equal(nrow(role_table(b, "lines")), 8L)
    expect_false("area" %in% radsun_extract(b, "layers")$role)
    b <- ggplot2::ggplot_build(theme_plot(style = style, polar_grid = "full"))
    expect_equal(range(role_table(b, "grid")$y), c(-1,1))
    expect_lt(b$plot$coordinates$limits$y[1], -1)
  }
  expect_error(theme_plot(polar_grid = "wrong"), "arg")
})

test_that("both discrete legends and the radar fill survive the interactive conversion", {
  skip_if_not_installed("plotly")
  for (style in c("circle", "semicircle", "fan")) {
    w <- radar_sunburstly(theme_plot(style = style) + theme_radsun_paper())
    shown <- Filter(function(t) isTRUE(t$showlegend), w$x$data)
    expect_setequal(vapply(shown, function(t) t$name, ""), c(LETTERS[1:4], "x", "y"))
  }
})
