library(ggplot2)
library(radarsunburst)

# One row per displayed pathway hit. Scores repeat within a subcategory.
# Use the full-set scores once. Preserve the empty branch for Axon guidance.
enrichment <- ggplot(radar_enrichment,
  aes(hierarchy = c(system, pathway, gene), metrics = c(score, rich),
      stat = "first", sunburst_alpha = abs(logFC))) +
  geom_radsun(radius = "uniform", radar_limits = c(0, 10),
    radar_radius = 2.12, radar_gap = .09,
    sunburst_radii = c(2.21, 2.91, 3.84, 4.84),
    ticks = c(0, 2.5, 5, 10), metric_fill = FALSE,
    metric_labels = c("-log10(P)", "Rich factor (%)"),
    metric_colors = c("#004FA9", "#C33817"),
    blocks_colors = c("#18AFA0", "#F69B36", "#7891E3", "#E97D9C", "#86B748"),
    label_colour = "#102B40", border_width = .64,
    label_size = 4.6, min_label_size = 2.4, line_width = 1, point_size = 2.7) +
  # Place the smaller branch of each lower quadrant next to the bottom.
  order_layer1_manual("Digestion", c("Saliva", "Protein uptake *")) +
  # Give the closely spaced effects below 2.8 more of the opacity range.
  sunburst_alpha_gradientn(c(.1, .72, 1), values = c(0, .38, 1),
    breaks = c(2.1, 2.7, 4), labels = c("2.1", "2.7", "4.0"),
    name = "Mean |log2 FC|", na.value = 1) +
  sunburst_fill_manual(path = c("Development", "Axon guidance"), fill = "#E8EDF2") +
  theme_radsun_standard(base_size = 14) +
  labs(title = "Immune pathways stand out in lung tumours",
       subtitle = paste("KEGG enrichment    /    60 matched tissue pairs    /",
                        "   5 significant subcategories"),
       colour = "Subcategory metrics", fill = "Subcategory",
       caption = paste("GSE19804    /    * Pathway BH q < 0.05. ",
                       "Darker blocks show larger absolute changes.\nOuter ring:",
                       "27 hits with |log2 fold change| >= 2. ",
                       "Grey indicates no qualifying hit.")) +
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
