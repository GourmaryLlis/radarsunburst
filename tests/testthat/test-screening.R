test_that("diverging scales expose and reproduce ggplot2 colours and centres", {
  for (f in list(sunburst_color_gradient2, sunburst_col_gradient2, sunburst_colour_gradient2,
                 sunburst_fill_gradient2, sunburst_fil_gradient2)) {
    expect_true(all(c("low","mid","high","midpoint") %in% names(formals(f))))
    for (opts in list(list(), list(low = "navy", mid = "grey90", high = "gold", midpoint = 3),
                      list(transform = "sqrt", midpoint = 4, limits = c(1, 16)))) {
      values <- c(1, 2, 3, 4, 8, 16, NA_real_)
      map <- function(fun) {
        scale <- do.call(fun, opts)
        x <- scale$transform(values)
        scale$train(x)
        scale$map(x)
      }
      expect_identical(map(f), map(ggplot2::scale_colour_gradient2))
    }
  }
  guide <- ggplot2::guide_colourbar(reverse = TRUE)
  q <- channel_plot() + sunburst_colour_gradient2(guide = guide)
  expect_no_warning(ggplot2::ggplotGrob(q))
  expect_identical(sunburst_color_gradient2(guide = "none")$guide, "none")
  expect_false("sunburst_colour" %in% guide$available_aes)
  expect_error(sunburst_color_gradient2(mid = "no_such_colour"), "mid")
  expect_error(sunburst_fill_gradient(low = c("red","blue")), "low")
  expect_error(sunburst_fill_gradient2(midpoint = c(1,2)), "midpoint")
  expect_error(sunburst_col_gradient2(midpoint = NA_real_), "midpoint")
  expect_error(sunburst_fill_gradientn(), "colours")
  expect_error(sunburst_color_gradientn(colours = "red", colors = "blue"), "either")
  expect_error(sunburst_color_gradientn(colors = "red"), "at least two")
  expect_error(sunburst_fil_gradientn(colors = c("red","blue"), values = c(0,0)), "increasing")
  expect_error(sunburst_alpha_gradient2(low = NaN), "opacity")
  expect_error(sunburst_alpha_gradientn(c(.2,.8), matrix(c(0,1))), "increasing")
})

test_that("each class of invalid input identifies the problem before rendering", {
  d <- data.frame(k = c("A","B","C"), x = 1:3)
  p <- function(...) radar_sunburst(d, "x", hierarchy = "k", ...)
  for (key in c("fan_angle","radar_radius","line_width","border_width","point_size",
                "radar_gap","label_size","label_lineheight","metric_label_size",
                "min_label_size","label_angle","fill_alpha","label_hjust","label_vjust")) {
    for (bad in list(NA, Inf, NaN, 1:2, matrix(1), "oops")) {
      expect_error(do.call(p, stats::setNames(list(bad), key)), key)
    }
  }
  for (key in c("style", "radius", "polar_grid", "label_format")) {
    for (bad in list("c", NA_character_, "invalid", character(), c("circle","fan"))) {
      expect_error(do.call(p, stats::setNames(list(bad), key)), key)
    }
  }
  expect_error(p(ticks = matrix(2)), "ticks")
  expect_error(p(sunburst_radii = matrix(c(1,2))), "radii")
  expect_error(p(radar_limits = matrix(c(0, 100))), "radar_limits")
  expect_error(p(label_face = "heavy"), "label_face")
  expect_error(p(label_hjust = "around"), "label_hjust")
  expect_error(p(label_format = "name", percent = "none"), "label_format")
  expect_error(p(root_colors = letters[1:3], blocks_colors = letters[1:3]), "blocks_colors")
  expect_error(p(style = "fan", metric_fill = "wrong-colour"), "metric_fill")
  expect_error(p(stat = NaN), "stat")
  expect_error(p(stat = function(x) stop("denominator")), "root .A.*metric .x.*denominator")
  expect_error(p() + algorithm_radar_manual(function(x, data) stop("bad")), "metric .x.*bad")
  expect_error(p() + sunburst_label_manual(path = c("A","Missing"), label = "bad"),
               "Unknown sector path: A / Missing")
  expect_error(sunburst_text_manual(path = "A", family = 1), "family")
  expect_error(sunburst_text_manual(path = "A", fontface = "wrong"), "fontface")
  expect_error(sunburst_text_manual(path = "A", label = Inf), "label")
  expect_error(sunburst_color_manual(path = "A", linetype = "nearly"), "linetype")
  expect_error(sunburst_color_manual(path1 = "A", colour2 = "red"), "path1")
  expect_error(sunburst_fill_manual(path = " ", fill = "red"), "path")
  expect_error(order_layer_manual(matrix("A"), "B"), "path")
  expect_error(radius_root_manual(c(A = 1), "deg"), "unit")
  expect_error(theme_radar_sunburst(preset = "oops"), "preset")
  expect_no_warning(p(label_hjust = "center", label_face = 2) +
                      sunburst_color_manual(path1 = "A", linetype1 = 2,
                                            path2 = "B", linetype2 = "F2"))
})

test_that("missing identifiers, misspelled mappings and malformed columns are caught", {
  d <- data.frame(k = c("A","B","C"), x = 1:3)
  run <- function(mapping = ggplot2::aes()) ggplot2::ggplot(d, mapping) +
    geom_radsun(metrics = "x", hierarchy = "k")
  expect_error(run(ggplot2::aes(sunburst_fll = x)), "sunburst_fll")
  expect_error(run(ggplot2::aes(sunburst_alpha = absent_measure)), "sunburst_alpha.*absent_measure")
  expect_error(run(ggplot2::aes(sunburst_col = c(1,Inf,3))), "rows: 2")
  expect_error(run(ggplot2::aes(stat = missing_stat)), "stat")
  expect_equal(radsun_extract(run(ggplot2::aes(stat = p90)))$stat, "p90")
  expect_error(radar_sunburst_data(transform(d, k = c(1, NaN, 3)), "x",
                                  hierarchy = "k"), "rows: 2")
  expect_error(radar_sunburst_data(d, matrix("x"), hierarchy = "k"), "metrics")
  expect_error(radar_sunburst_data(d, "x", hierarchy = "k", root_order = matrix(d$k)), "order")
  expect_error(radar_sunburst_data(d, "x", hierarchy = "k",
                                  branch_order = list(foo = NULL)), "branch_order")
  expect_error(radar_sunburst_data(d, "x", hierarchy = "k", stat = matrix(NA)), "stat")
  names(d)[1] <- "  "
  expect_error(run(), "column names")
})

test_that("invalid overrides identify the failing branch and stop", {
  p <- radar_sunburst(radar_tickets, "reply", hierarchy = c("category", "issue"))
  expect_error(p + order_layer_manual("Other", "Delay"), "terminal.*Other")
  expect_error(p + order_layer_manual("Delivery", "typo"), "siblings.*typo")
  expect_error(order_root_manual(character()), "non-empty")
  expect_error(order_root_manual(NULL), "non-empty")
  expect_error(sunburst_alpha_gradient(na.value = Inf), "na.value")
  expect_error(sunburst_fill_gradient2(na.value = "invalid colour"), "na.value")
  expect_true(inherits(sunburst_colour_gradient2(na.value = NA), "Scale"))
})

test_that("a missing optional dependency points to the required package", {
  # Only the local function copy sees the simulated missing dependency.
  f <- radar_sunburstly
  p <- radar_sunburst(radar_tickets, "reply", hierarchy = "category")
  environment(f) <- list2env(list(requireNamespace = function(...) FALSE),
                             parent = environment(f))
  expect_error(f(p), "plotly")
  if (requireNamespace("plotly", quietly = TRUE)) {
    environment(f)$requireNamespace <- function(package, ...) package != "htmlwidgets"
    expect_error(f(p), "htmlwidgets")
  }
})
