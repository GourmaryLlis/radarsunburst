test_that("all subsets draw exactly the requested radial sides and arcs", {
  d <- data.frame(root = LETTERS[1:3], x = 1:3)
  p <- radar_sunburst(d, "x", hierarchy = "root", margin = "none")
  # Test against geometric positions rather than the edge parser's names.
  codes <- list(character(), c("inner","outer","start","end"), "inner", "outer",
                c("inner","outer"), NULL, c("start","end"), "start", "end",
                c("inner","start"), c("inner","end"), c("outer","start"),
                c("outer","end"), c("inner","outer","start"), c("inner","outer","end"),
                c("inner","start","end"), c("outer","start","end"))
  for (i in 0:16) {
    wanted <- codes[[i + 1L]]
    if (length(wanted)) expect_identical(margin_name(rev(wanted)), margin_name(i))
    q <- p + sunburst_color_manual(path1 = "A", margin1 = i, colour1 = "navy")
    b <- ggplot2::ggplot_build(q)
    roles <- radsun_extract(b, "layers")
    edges <- b$data[roles$index[roles$role == "borders"]]
    if (!length(wanted)) {
      expect_length(edges, 0)
      next
    }
    expect_length(edges, 1)
    z <- edges[[1]]
    expect_true(all(z$colour == "navy"))
    parts <- split(z, z$group)
    actual <- unlist(lapply(parts, function(v) {
      r <- sqrt(v$x^2 + v$y^2)
      a <- atan2(v$x, v$y)
      j <- seq_len(length(r) - 1L)
      ifelse(abs(diff(r)) < 1e-8, ifelse(r[j] < 1.1, "inner", "outer"),
             ifelse(a[j] < 0, "start", "end"))
    }))
    expect_setequal(unique(actual), wanted)
  }
  expect_identical(margin_name(c("left","right")), margin_name(6))
  expect_identical(margin_name("top_left"), margin_name(11))
  expect_identical(margin_name(c("bottom", "top")), margin_name("horizontal"))
  expect_identical(margin_name(c("outer","start","inner")), margin_name(13))
  expect_no_warning(ggplot2::ggplotGrob(p + sunburst_color_manual(
    path = "A", margin = c("outer", "end"))))
  for (bad in list(NULL, -1, 17, 1.5, Inf, NaN, character(), "_start", "outer_",
                   "wrong", c("bottom","inner"), c("left","left"), c(2,3), NA)) {
    expect_error(margin_name(bad), "margin")
  }
})

test_that("the internal preset excludes root arcs only, including after a theme", {
  p <- radar_sunburst(radar_tickets, "reply", hierarchy = c("category", "issue"),
                      margin = "internal") + theme_radsun_standard()
  layers <- radsun_extract(p, "layers")
  z <- p$layers[[layers$index[layers$role == "borders"]]]$data
  n <- radsun_extract(p, "nodes")
  expect_setequal(z$node, n$id[n$level == 2])
})

test_that("standard alternates circular bands and classic is a compatible wrapper", {
  for (style in c("circle","semicircle","fan")) {
    base <- radar_sunburst(radar_tickets, c("reply", "solved"), hierarchy = "category",
                           radar_limits = c(0,100), ticks = seq(0, 100, 25), style = style)
    p <- base + theme_radsun_standard()
    b <- ggplot2::ggplot_build(p)
    expect_identical(radsun_extract(p), radsun_extract(base))
    roles <- radsun_extract(b,"layers")
    bands <- b$data[[roles$index[roles$role == "bands"]]]
    radii <- sort(unique(round(sqrt(bands$x^2 + bands$y^2), 8)))
    expect_equal(radii, c(0,.25,.5,.75))
    expect_equal(nrow(b$data[[roles$index[roles$role == "lines"]]]),
                 if (style == "circle") 12 else 10)
    expect_equal(ggplot2::ggplot_build(p + theme_radsun_classic())$data,
                 ggplot2::ggplot_build(base)$data)
  }
})

test_that("ticket shares, nested denominators and binary rates can be reconstructed", {
  d <- radar_tickets
  expect_identical(anyDuplicated(d$id), 0L)
  p <- radar_sunburst(d, c("reply","solved"), hierarchy = c("category","issue","detail"),
                      style = "semicircle")
  n <- radsun_extract(p, "nodes")
  expect_equal(n$count[n$level == 1], c(320,240,220,140,80))
  expect_equal(n$degrees[n$label == "Delivery"], 57.6)
  expect_equal(n$parent_proportion[n$label == "Delay"], .625)
  expect_equal(n$global_proportion[n$label == "Local"], .12)
  expect_equal(unname(radsun_extract(p)$radar[, "Delivery"]), c(85,45))
})
