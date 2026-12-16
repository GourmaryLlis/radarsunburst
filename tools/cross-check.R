# Cross every independent scale variant and style against every preset.
library(ggplot2)
library(radarsunburst)
cross_check <- function() {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  d <- data.frame(k = rep(LETTERS[1:4], each = 2), h = letters[1:8], value = 1:8)
  df <- expand.grid(a = 1:3, b = 1:3, f = 1:3,
                    style = c("circle","semicircle","fan"),
                    theme = c("standard","classic","night","paper","report"),
                    stringsAsFactors = FALSE)
  colours <- c("navy","white","gold")
  scales <- list(
    list(sunburst_alpha_gradient(), sunburst_alpha_gradient2(midpoint = 4),
         sunburst_alpha_gradientn(c(.35,.8,.9))),
    list(sunburst_col_gradient(), sunburst_colour_gradient2(midpoint = 4),
         sunburst_color_gradientn(colors = colours)),
    list(sunburst_fil_gradient(), sunburst_fill_gradient2(midpoint = 4),
         sunburst_fil_gradientn(colours = colours)))
  for (style in unique(df$style)) for (preset in unique(df$theme)) {
    base <- ggplot(d,aes(hierarchy = c(k,h), metrics = value,
                         sunburst_alpha = value, sunburst_col = value,
                         sunburst_fill = value)) +
      theme_radar_sunburst(preset = preset) + geom_radsun(style = style, rotation = 35, fandegree = 145,
                                                      orientation = "inward")
    for (i in which(df$style == style & df$theme == preset)) {
      p <- suppressMessages(base + scales[[1]][[df$a[i]]] +
                             scales[[2]][[df$b[i]]] + scales[[3]][[df$f[i]]])
      b <- ggplot_build(p)
      stopifnot(setequal(unlist(lapply(b$plot$guides$params, function(g) g$aesthetic)),
                         c("alpha","sunburst_colour","colour","fill")))
      layers <- radsun_extract(b, "layers")
      z <- b$data[[layers$index[layers$role == "blocks"]]]
      stopifnot(all(z$alpha >= 0 & z$alpha <= 1), !anyNA(z$colour), !anyNA(z$fill),
                length(unique(z$fill)) > 2L, length(unique(z$colour)) > 2L,
                nrow(radsun_extract(b,"nodes")) == 12L,
                identical(radsun_extract(b)$radar, radsun_extract(base)$radar),
                nrow(b$data[[layers$index[layers$role == "lines"]]]) == 4 + (style=="circle"))
    }
  }
  message(nrow(df), " combinations verified.")
}
cross_check()
