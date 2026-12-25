# Run from the repository root with Rscript --vanilla tools/polar-gallery.R
pkgload::load_all(".")
source("inst/examples/polar.R")
plots <- list(petals, center_bars, ring_bars, outer_bars, stacks, inner_boxes, outer_boxes, stems)
titles <- c("Petals", "Bars from the centre", "Bars from a circle", "Outer bars",
            "Stacked bars", "Inner boxplots", "Outer boxplots", "Lollipops")
details <- c("Mean score by region and round", "Mean score by region",
             "Same scores, starting at radius 0.5", "Mean score at each path end",
             "Early (light) and late (dark) visits", "Score distribution by region",
             "Shared zero line beyond the rim", "Length shows p90, size shows mean")
render_polar_gallery <- function(path) {
  grDevices::png(path, width = 2480, height = 1320, res = 132, type = "cairo", bg = "white")
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 4)))
  for (j in seq_along(plots)) {
    p <- plots[[j]] + labs(title = titles[j], subtitle = details[j]) +
      theme(plot.title = element_text(size = 15, face = "bold", colour = "#193853", hjust = .5),
            plot.subtitle = element_text(size = 10.5, colour = "#4D6376", hjust = .5),
            plot.margin = margin(12, 6, 6, 6))
    print(p, vp = grid::viewport(layout.pos.row = (j - 1) %/% 4 + 1,
                                 layout.pos.col = (j - 1) %% 4 + 1))
  }
}
render_polar_gallery("docs/figures/polar.png")
ggsave("docs/figures/petals.png", petals, width = 6, height = 6,
       dpi = 180, type = "cairo", device = grDevices::png, bg = "white")
