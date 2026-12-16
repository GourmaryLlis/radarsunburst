small_data <- function() {
  data.frame(g = c("one", "one", "two", "two", "two"),
             root = c("A", "A", "B", "B", "B"),
             child = c("same", "", "same", "same", "other"),
             leaf = c("x", "", "y", "", "z"),
             a = c(-2, 2, 4, 6, 8), b = c(0, 4, 6, 8, 10),
             c = c(2, 6, 8, 10, 12), stringsAsFactors = FALSE)
}

summarise_small <- function(d = small_data(), ...) {
  radar_sunburst_data(d, c("a", "b", "c"), "g", c("root", "child", "leaf"), ...)
}

plot_small <- function(d = small_data(), ...) {
  radar_sunburst(d, c("a", "b", "c"), "g", c("root", "child", "leaf"), ...)
}

channel_plot <- function(...) {
  d <- data.frame(k = c("A","A","B","C"), h = c("q","r","q","s"),
                  v = c(-1,1,1,-1), w = c(1, NA, 2, 3), x = 1:4)
  ggplot2::ggplot(d, ggplot2::aes(hierarchy = c(k,h), metrics = x,
    sunburst_alpha = w, sunburst_fil = v, sunburst_col = -v)) + geom_radsun(...)
}
