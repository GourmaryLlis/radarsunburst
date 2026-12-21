# Run from the repository root with Rscript --vanilla tools/polar-gallery.R
pkgload::load_all(".")
source("inst/examples/polar.R")
plots <- list(petals, inward, outward, stacks, stems, boxes)
titles <- c("Petals on two rings", "Inward bars", "Outward bars",
            "Stacked counts", "Lollipops", "Boxplots")
details <- c("Region medians and station means", "Mean score by region",
             "Mean score by region and final path", "Early (light) and late (dark) visits",
             "90th percentile at each path end", "Scores, whiskers and outliers")
render_polar_gallery <- function(path) {
  grDevices::png(path, width = 1920, height = 1330, res = 132, type = "cairo", bg = "white")
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 3)))
  for (j in seq_along(plots)) {
    p <- plots[[j]] + labs(title = titles[j], subtitle = details[j]) +
      theme(plot.title = element_text(size = 15, face = "bold", colour = "#193853", hjust = .5),
            plot.subtitle = element_text(size = 10.5, colour = "#4D6376", hjust = .5),
            plot.margin = margin(12, 6, 6, 6))
    print(p, vp = grid::viewport(layout.pos.row = (j - 1) %/% 3 + 1,
                                 layout.pos.col = (j - 1) %% 3 + 1))
  }
}
render_polar_gallery("docs/figures/polar.png")
