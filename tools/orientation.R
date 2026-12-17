library(ggplot2)
library(radarsunburst)
base <- ggplot(radar_tickets,
               aes(hierarchy = c(category, issue), metrics = c(reply, solved)))
turns <- c(-35, 0, 35)
directions <- lapply(turns, function(turn) {
  base + geom_radsun(style = "fan", fandegree = 165, rotation = turn,
                     radar_limits = c(0, 100), orientation = "inward",
                     label_size = 3.2, radar_radius = 1.15, radius = "uniform",
                     radar_gap = .09, sunburst_radii = c(1.24,2.1,3.05), ticks = c(0, 50, 100),
                     metric_labels = c("Reply in 1 h", "Solved in 24 h")) +
    theme_radsun_night(base_size = 12) +
    labs(title = paste("Rotation", turn, "degrees"), colour = NULL) +
    guides(fill = "none") +
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.margin = margin(2, 4, 2, 4), plot.margin = margin(8,8,8,8))
})
# One page, three equal-size panels and the same observations.
grid::grid.newpage()
grid::grid.rect(gp = grid::gpar(fill = "#111D31", col = NA))
for (i in seq_along(directions)) {
  directions[[i]]$coordinates <- coord_fixed(
    xlim = c(-3.3, 3.3), ylim = c(-1.6, 3.3), expand = FALSE, clip = "off"
  )
  print(directions[[i]], vp = grid::viewport(x = (i - .5) / 3, width = 1/3))
}
