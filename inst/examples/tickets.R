library(ggplot2)
library(radarsunburst)

# Each ticket is counted once. A mean of 0/100 flags is a percentage.
tickets <- ggplot(radar_tickets,
  aes(hierarchy = c(category, issue, detail), metrics = c(reply, solved),
      sunburst_alpha = solved)) +
  geom_radsun(style = "semicircle", radius = "count", radar_radius = 1.65, radar_gap = .1,
              sunburst_radii = c(1.75, 2.52, 3.2, 3.8),
              radar_limits = c(0, 100), ticks = seq(0, 100, 25),
              blocks_colors = c("#19ADA1", "#EB8D38", "#96B865", "#778DE2", "#DB7097"),
              label_size = 4.25, min_label_size = 2.2, border_width = .67,
              metric_labels = c("Reply in 1 h", "Solved in 24 h")) +
  # Long branches frame the chart. The two sides each contain 460 tickets.
  order_root_manual(c("Delivery", "Account", "Other", "Returns", "Billing")) +
  order_layer1_manual("Account", c("Profile", "Login")) +
  order_layer1_manual("Billing", c("Invoice", "Payment")) +
  order_layer2_manual(c("Delivery", "Delay"), c("Overseas", "Local")) +
  sunburst_alpha_gradient(low = .1, high = 1,
    breaks = c(10, 50, 95), labels = c("10%", "50%", "95%"),
    name = "Solved by block (24 h)") +
  theme_radsun_standard(base_size = 12) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2),
         alpha = guide_legend(order = 3, override.aes = list(fill = "#284B67"))) +
  labs(title = "Which support queues fall behind?",
       subtitle = "1,000 simulated tickets   /   Arc width shows share of all tickets",
       fill = "Primary issue", colour = "Tickets meeting target (%)",
       caption = paste("Darker blocks have higher 24-hour resolution rates.",
                       "Outer labels count tickets. Intl. = overseas.")) +
  theme(plot.title = element_text(size = 20), plot.subtitle = element_text(size = 12),
        plot.caption = element_text(hjust = 0, size = 10), plot.title.position = "plot",
        plot.caption.position = "plot")

# Show each root's share of all tickets and the actual counts beneath it.
nodes <- radsun_extract(tickets, "nodes")
labels <- list()
for (i in seq_len(nrow(nodes))) {
  amount <- if (nodes$level[i] == 1) {
    sprintf("%.0f%%", 100 * nodes$global_proportion[i])
  } else as.character(nodes$count[i])
  # Follow the arcs near the crown and align the ends with their spokes.
  radial <- nodes$level[i] == 3 || nodes$label[i] %in% c("Delay", "Payment", "Invoice", "Profile")
  labels[[paste0("angle", i)]] <- (90 * radial - nodes$midpoint[i] * 180 / pi + 90) %% 180 - 90
  name <- sub("Overseas", "Intl.", nodes$label[i])
  labels[[paste0("path", i)]] <- nodes$path[[i]]
  labels[[paste0("label", i)]] <- paste(name, amount, sep = "\n")
}
tickets <- tickets + do.call(sunburst_label_manual, labels)
tickets
