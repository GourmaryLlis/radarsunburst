library(ggplot2)
library(radarsunburst)

# One row per displayed pathway hit. Scores repeat within a subcategory.
# Use the full-set scores once. Preserve the empty branch for Axon guidance.
enrichment <- ggplot(radar_enrichment,
  aes(hierarchy = c(system, pathway, gene), metrics = c(score, rich),
      stat = "first", sunburst_alpha = pathway_RF)) +
  geom_radsun(radius = "uniform", radar_limits = c(0, 10),
    radar_radius = 2.12, radar_gap = .09,
    sunburst_radii = c(2.21, 2.91, 3.84, 4.84),
    ticks = c(0, 2.5, 5, 10), metric_fill = FALSE,
    metric_labels = c("-log10(P)", "Rich factor (%)"),
    metric_colors = c("#004FA9", "#C33817"),
    blocks_colors = c("#50BDB2", "#F8B361", "#92A5E9", "#EF91AC", "#9AC477"),
    label_colour = "#102B40", border_width = .64,
    label_size = 4.6, min_label_size = 2.4, line_width = 1, point_size = 2.7) +
  sunburst_alpha_gradient(low = .43, high = 1, limits = c(7, 18),
    breaks = c(8, 12, 16), labels = c("8%", "12%", "16%"),
    name = "Pathway rich factor") +
  theme_radsun_standard(base_size = 14) +
  labs(title = "Immune pathways stand out in lung tumours",
       subtitle = paste("KEGG enrichment    /    60 matched tissue pairs    /",
                        "   5 significant subcategories"),
       colour = "Subcategory metrics", fill = "Subcategory",
       caption = paste("GSE19804    /    * Pathway BH q < 0.05. ",
                       "Darker blocks indicate a higher pathway rich factor.\nOuter ring:",
                       "27 hits with |log2 fold change| >= 2. ",
                       "No hit met this cutoff for Axon guidance.")) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2),
         alpha = guide_legend(order = 3, override.aes = list(fill = "#284B67"))) +
  theme(plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, size = 11, lineheight = 1.15),
        plot.title = element_text(size = 23), plot.subtitle = element_text(size = 14),
        legend.key.size = grid::unit(6.5, "mm"), legend.spacing.y = grid::unit(5, "mm"))

# Tangential labels follow the category arcs. Gene symbols point along spokes.
nodes <- radsun_extract(enrichment, "nodes")
labels <- list()
for (i in seq_len(nrow(nodes))) {
  leaf <- nodes$level[i] == 3
  angle <- if (leaf || nodes$label[i] == "Adherens") 90 else 0
  labels[[paste0("path", i)]] <- nodes$path[[i]]
  labels[[paste0("angle", i)]] <- (angle - nodes$midpoint[i] * 180 / pi + 90) %% 180 - 90
  labels[[paste0("size", i)]] <- c(4.9, 4.25, 4.1)[nodes$level[i]]
  if (!leaf) labels[[paste0("label", i)]] <- sub(" ([A-Za-z])", "\n\\1", nodes$label[i])
}
enrichment <- enrichment + do.call(sunburst_text_manual, labels)
enrichment
