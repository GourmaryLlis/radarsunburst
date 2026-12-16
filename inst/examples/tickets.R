library(ggplot2)
library(radarsunburst)

# Each ticket is counted once. A mean of 0/100 flags is a percentage.
tickets <- ggplot(radar_tickets,
  aes(hierarchy = c(category, issue, detail), metrics = c(reply, solved),
      sunburst_alpha = solved)) +
  geom_radsun(style = "semicircle", radius = "count", radar_radius = 1.65, radar_gap = .1,
              sunburst_radii = c(1.75, 2.52, 3.2, 3.8),
              radar_limits = c(0, 100), ticks = seq(0, 100, 25),
              metric_labels = c("Reply in 1 h", "Solved in 24 h")) +
  sunburst_alpha_gradient(low = .48, high = 1, limits = c(40, 95),
    breaks = c(45, 65, 85), labels = c("45%", "65%", "85%"),
    name = "Solved by block (24 h)") +
  theme_radsun_standard(base_size = 12) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2),
         alpha = guide_legend(order = 3, override.aes = list(fill = "#284B67"))) +
  labs(title = "Which support queues fall behind?",
       subtitle = "1,000 simulated tickets   /   Arc width shows share of all tickets",
       fill = "Primary issue", colour = "Tickets meeting target (%)",
       caption = paste("Darker blocks have higher 24-hour resolution rates.",
                       "A shorter branch has no further breakdown.")) +
  theme(plot.caption = element_text(hjust = 0), plot.title.position = "plot",
        plot.caption.position = "plot")

# Show each root's share of all tickets and the actual counts beneath it.
nodes <- radsun_extract(tickets, "nodes")
labels <- list()
for (i in seq_len(nrow(nodes))) {
  amount <- if (nodes$level[i] == 1) {
    sprintf("%.0f%%", 100 * nodes$global_proportion[i])
  } else as.character(nodes$count[i])
  if (nodes$label[i] %in% c("Delivery", "Overseas", "Account", "Profile")) {
    labels[[paste0("angle", i)]] <- (180 - nodes$midpoint[i] * 180 / pi) %% 180 - 90
  }
  labels[[paste0("path", i)]] <- nodes$path[[i]]
  labels[[paste0("label", i)]] <- paste(nodes$label[i], amount, sep = "\n")
}
tickets <- tickets + do.call(sunburst_label_manual, labels)
tickets
