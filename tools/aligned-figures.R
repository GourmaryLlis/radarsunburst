# From the project root, render the actual figures used by the 0.2.0 PDF.
source("docs/lesson/aligned-example.R", encoding = "UTF-8")
out <- "tmp/pdfs/aligned"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(d, "docs/lesson/items.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
plots <- list(hero = p, mean = p_mean, median = p_median)
for (name in names(plots)) {
  ggsave(file.path(out, paste0(name, ".png")),
         plots[[name]] + theme(legend.position = "none"),
         device = ragg::agg_png, width = 218, height = 218, units = "mm", dpi = 300)
}
