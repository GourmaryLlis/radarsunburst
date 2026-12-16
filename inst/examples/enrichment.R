library(ggplot2)
library(radarsunburst)

# The radar uses all eligible genes. Scores repeat within each system.
# One row per displayed hit or one empty leaf if no hit meets the cutoff.
enrichment <- ggplot(radar_enrichment,
  aes(hierarchy = c(system, pathway, gene), metrics = c(score, rich),
      stat = "first", sunburst_alpha = pathway_RF)) +
  geom_radsun(radius = "uniform", radar_limits = c(0, 10),
              radar_radius = 1.85, radar_gap = .12,
              sunburst_radii = c(1.97, 2.85, 3.93, 4.82),
              ticks = c(0, 2.5, 5, 10), metric_fill = FALSE,
              metric_labels = c("-log10(P)", "Rich factor (%)"),
              label_size = 4, min_label_size = 1.45) +
  sunburst_alpha_gradient(low = .52, high = 1, limits = c(7, 18),
                          breaks = c(8, 12, 16), name = "Pathway RF (%)") +
  theme_radsun_paper(base_size = 12) +
  labs(title = "Which gene sets stand out in lung tumours?",
       subtitle = "GSE19804   /   60 pairs   /   Five KEGG subcategories with BH q < 0.05",
       fill = "Subcategory", colour = "Subcategory score",
       caption = paste("Two pathways per subcategory by P. An asterisk marks pathway BH q < 0.05.",
                       "Outer hits have |log2 fold change| >= 2. Axon guidance has none.",
                       "Opacity shows pathway RF. Inner blocks average displayed rows.",
                       sep = "\n")) +
  theme(plot.caption = element_text(hjust = 0, lineheight = 1.2),
        plot.title.position = "plot", plot.caption.position = "plot")

# Turn outer names along their spokes and keep both halves upright.
nodes <- radsun_extract(enrichment, "nodes")
args <- list()
for (i in seq_len(nrow(nodes))) {
  args[[paste0("path", i)]] <- nodes$path[[i]]
  if (nodes$level[i] == 3) {
    args[[paste0("angle", i)]] <- (180 - nodes$midpoint[i] * 180 / pi) %% 180 - 90
  } else {
    args[[paste0("label", i)]] <- sub(" ([A-Za-z])", "\n\\1", nodes$label[i])
  }
}
enrichment <- enrichment + do.call(sunburst_text_manual, args)
enrichment
