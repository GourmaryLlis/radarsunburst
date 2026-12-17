test_that("a guide exists for every visible mapped channel and respects opt-outs", {
  for (margin in c("all", "outer_start", "none")) {
    p <- channel_plot(margin = margin) + theme_radsun_standard()
    b <- ggplot2::ggplot_build(p)
    channels <- c("fill", "colour", "alpha", if (margin != "none") "sunburst_colour")
    expect_setequal(b$plot$guides$aesthetics, channels)
    expect_no_warning(ggplot2::ggplotGrob(p))
  }
  q <- channel_plot(ggplot2::aes(sunburst_col = h)) + sunburst_fill_manual(path = "A", fill = "red")
  expect_true("sunburst_colour" %in% ggplot2::ggplot_build(q)$plot$guides$aesthetics)
  p <- channel_plot() + ggplot2::guides(alpha = "none", sunburst_colour = "none")
  expect_setequal(ggplot2::ggplot_build(p)$plot$guides$aesthetics, c("colour", "fill"))
})

test_that("rotation preserves values and edges in rotated open frames", {
  for (style in c("semicircle", "fan")) for (turn in c(-90, 37, 180, 405)) {
    p <- function(r) channel_plot(style = style, rotation = r, fandegree = 235) +
      theme_radsun_standard()
    b <- ggplot2::ggplot_build(p(turn))
    before <- radsun_extract(p(0), "points")
    after <- radsun_extract(b, "points")
    a <- turn * pi / 180
    expect_equal(after$value, before$value)
    expect_equal(after$x, before$x * cos(a) + before$y * sin(a))
    expect_equal(after$y, before$y * cos(a) - before$x * sin(a))
    s <- radsun_extract(b)
    n <- radsun_extract(b, "nodes")
    expect_equal(sum(n$degrees[n$level == 1]), if (style == "fan") 235 else 180)
    expect_equal(unname(s$angles), n$midpoint[n$level == 1])
    roles <- radsun_extract(b, "layers")
    layer <- function(key) b$data[[roles$index[match(key, roles$role)]]]
    grid <- layer("grid")
    edge <- layer("boundaries")
    last <- grid[grid$group == max(grid$group), ]
    expect_equal(last$x[c(1,nrow(last))], edge$xend)
    expect_equal(last$y[c(1,nrow(last))], edge$yend)
    for (key in c("x", "y")) {
      lim <- b$plot$coordinates$limits[[key]]
      v <- unlist(lapply(b$data, function(d) d[[key]]))
      expect_true(all(v >= lim[1] & v <= lim[2]))
    }
    expect_equal(nrow(layer("lines")), nrow(after))
  }
})

test_that("labels follow the tangent or remain horizontal, with per-path overrides", {
  p <- function(mode) channel_plot(orientation = mode, rotation = 35) + theme_radsun_night()
  labels <- function(q) {
    b <- ggplot2::ggplot_build(q)
    roles <- radsun_extract(b, "layers")
    do.call(rbind, b$data[roles$index[roles$role == "labels"]])
  }
  z <- labels(p("inward"))
  a <- z$angle * pi / 180
  expect_equal(z$x * cos(a) + z$y * sin(a), rep(0, nrow(z)))
  expect_true(all(z$y * cos(a) - z$x * sin(a) > 0))
  expect_true(all(labels(p("horizontal"))$angle == 0))
  expect_true(any(labels(p("auto"))$angle != 0))
  z <- labels(p("inward") + sunburst_text_manual(path = "A", angle = 33))
  expect_equal(z$angle[z$label == "A"], 33)
  expect_error(p("sideways"), "orientation")
  for (bad in list(NA, Inf, NaN, "90", 1:2, matrix(30))) {
    expect_error(channel_plot(rotation = bad), "rotation")
    expect_error(channel_plot(fandegree = bad), "fandegree")
  }
  for (bad in c(-10, 0, 360)) expect_error(channel_plot(fandegree = bad), "fandegree")
  expect_error(channel_plot(fandegree = 90, fan_angle = 90), "only one")
  expect_error(summarise_small(fandegree = 80, fan_angle = 120), "only one")
  expect_equal(summarise_small(style = "fan", fandegree = 90, rotation = 360),
               summarise_small(style = "fan", fan_angle = 90))
  expect_equal(summarise_small(rotation = 90)$angles, summarise_small()$angles + pi / 2)
})

test_that("Plotly includes trained swatches and honours hidden guides", {
  skip_if_not_installed("plotly")
  p <- channel_plot(orientation = "inward") +
    sunburst_alpha_gradient(name = "Rate", breaks = c(1,2,3), labels = c("Low","Med","High"))
  w <- radar_sunburstly(p)
  keys <- Filter(function(t) isTRUE(t$showlegend), w$x$data)
  categories <- vapply(keys, function(t) t$legendgroup, "")
  expect_setequal(unique(categories), c("radar:x", "category:fill", "category:alpha",
                                        "category:sunburst_colour"))
  opacity <- keys[categories == "category:alpha"]
  expect_equal(vapply(opacity, function(t) t$name, ""), c("Low","Med","High"))
  expect_equal(vapply(opacity, function(t) t$marker$opacity, 0), c(.1,.55,1))
  expect_gt(length(w$x$layout$annotations), 0)
  w <- radar_sunburstly(p + ggplot2::theme(legend.position = "none"))
  expect_false(w$x$layout$showlegend)
  w <- radar_sunburstly(p + ggplot2::guides(alpha = "none"))
  expect_false(any(vapply(w$x$data, function(t) identical(t$legendgroup, "category:alpha"), logical(1))))
})

test_that("gallery labels follow the chart shape on every ring", {
  for (name in c("tickets", "enrichment", "school")) {
    env <- new.env()
    sys.source(system.file("examples", paste0(name, ".R"), package = "radarsunburst"), env)
    b <- ggplot2::ggplot_build(env[[name]])
    roles <- radsun_extract(b, "layers")
    z <- do.call(rbind, b$data[roles$index[roles$role == "labels"]])
    expect_equal(nrow(z), nrow(radsun_extract(b, "nodes")))
    if (name == "enrichment") {
      expect_true(all(z$angle == 0))
    } else {
      a <- z$angle * pi / 180
      expect_equal(z$x * cos(a) + z$y * sin(a), rep(0, nrow(z)))
      expect_true(all(z$y * cos(a) - z$x * sin(a) > 0))
    }
  }
})
