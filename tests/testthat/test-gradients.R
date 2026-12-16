channel_plot <- function(...) {
  d <- data.frame(k = c("A","A","B","C"), h = c("q","r","q","s"),
                  v = c(-1,1,1,-1), w = c(1, NA, 2, 3), x = 1:4)
  ggplot2::ggplot(d, ggplot2::aes(hierarchy = c(k,h), metrics = x,
    sunburst_alpha = w, sunburst_fil = v, sunburst_col = -v)) + geom_radsun(...)
}

test_that("independent channels survive scales, annotations, paths and plot rebuilding", {
  p <- channel_plot() + sunburst_fill_gradient2(low = "blue", mid = "white", high = "red") +
    sunburst_colour_gradientn(colors = c("black","grey","white"), limits = c(-1,1)) +
    sunburst_alpha_gradient2(low = .2, mid = .6, high = 1, midpoint = 2, na.value = .1) +
    ggplot2::scale_colour_manual(values = "orange") +
    theme_radsun_paper() + order_root_manual("C") + ggplot2::annotate("point", x = 0, y = 0)
  expect_no_warning(b <- ggplot2::ggplot_build(p))
  n <- radsun_extract(b, "nodes")
  expect_equal(n$sunburst_fill, c(-1,-1,0,-1,1,1,1))
  expect_equal(n$sunburst_colour, -n$sunburst_fill)
  expect_equal(n$sunburst_alpha, c(3,3,1,1,NA,2,2))
  i <- radsun_extract(b,"layers")
  z <- b$data[[i$index[i$role == "blocks"]]]
  expect_setequal(unique(z$fill), c("#0000FF","#FFFFFF","#FF0000"))
  expect_equal(sort(unique(z$alpha)), c(.1,.2,.6,1))
  expect_equal(z$colour, z$sunburst_colour)
  expect_equal(unique(radsun_extract(b,"points")$colour), "orange")
  q <- p + sunburst_fill_manual(path = "A", fill = "gold") +
    sunburst_color_manual(path = "C", col = "purple", margin = "vertical")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_warning(ggplot2::ggplotGrob(q))
  built <- ggplot2::ggplot_build(q)
  expect_true("gold" %in% unlist(lapply(built$data, function(x) x$fill)))
  expect_true("purple" %in% unlist(lapply(built$data, function(x) x$colour)))
})

test_that("all gradient spellings dispatch and numeric stops are checked", {
  for (suffix in c("gradient","gradient2","gradientn")) {
    for (field in c("alpha","color","colour","col","fill","fil")) {
      fun <- get(paste("sunburst", field, suffix, sep = "_"))
      scale <- if (suffix != "gradientn") fun() else if (field == "alpha") {
        fun(c(.1,.3,1), values = c(0,.2,1))
      } else fun(colours = c("red","green","blue"))
      expect_true(inherits(scale, "ScaleContinuous"))
    }
  }
  expect_error(sunburst_alpha_gradient(1, 1.1), "alphas")
  expect_error(sunburst_alpha_gradient2(midpoint = Inf), "midpoint")
  expect_error(sunburst_alpha_gradientn(c(0,1), c(.5,.4)), "increasing")
  expect_error(channel_plot(ggplot2::aes(sunburst_alpha = k)), "numeric")
  expect_error(channel_plot(ggplot2::aes(sunburst_fill = v, sunburst_fil = x)), "Duplicate")
  expect_error(channel_plot(ggplot2::aes(sunburst_color = Inf)), "infinite")
  expect_error(channel_plot(ggplot2::aes(sunburst_alpha = 1:2)), "per row")
  p <- channel_plot(ggplot2::aes(sunburst_fill = h, sunburst_color = k))
  expect_equal(radsun_extract(p,"nodes")$sunburst_fill[1], "q")
  expect_no_warning(ggplot2::ggplot_build(p))
  p <- channel_plot(ggplot2::aes(sunburst_colour = w, sunburst_alpha = 0))
  expect_equal(radsun_extract(p,"nodes")$sunburst_colour[1], 1)
  expect_no_warning(ggplot2::ggplot_build(p + sunburst_alpha_gradient2()))
})

test_that("an opacity mapping persists in interactive polygon traces", {
  skip_if_not_installed("plotly")
  p <- ggplot2::ggplot(radar_enrichment, ggplot2::aes(hierarchy = c(system,pathway,gene),
            metrics = c(score,rich), sunburst_alpha = pathway_RF)) +
    geom_radsun() + sunburst_alpha_gradient(low = .4, high = .95)
  w <- radar_sunburstly(p)
  sectors <- Filter(function(t) any(grepl("Category path:", t$text)), w$x$data)
  expect_equal(length(sectors), nrow(radsun_extract(p,"nodes")))
  expect_gt(length(unique(vapply(sectors, function(t) t$fillcolor, ""))), 5)
})
