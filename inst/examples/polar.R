# Eight views of the same simulated monitoring visits. A missing station
# means the visit was recorded only at the region level.
library(ggplot2)
library(radarsunburst)

visits <- data.frame(
  region = rep(c("North", "East", "South", "West", "Bay", "Hill"), each = 30),
  station = rep(c("N1", "N2", "N3", "E1", "E2", "E2", NA, NA, NA,
                  "W1", "W2", "W3", "B1", "B1", "B2", NA, NA, NA), each = 10)
)
i <- seq_len(nrow(visits))
visits$round <- rep(c("1", "2", "3"), each = 10, length.out = length(i))
visits$shift <- ifelse(i %% 7 < (i %/% 10) %% 5 + 1, "Late", "Early")
visits$score <- rep(c(68, 51, 79, 45, 59, 35), each = 30) +
  ((i * 13) %% 29 - 14) + rep(c(-8, 0, 7), each = 10)
visits$score[c(12, 72, 143)] <- c(97, 30, 96)

visit_chart <- function(mapping, radii) {
  ggplot(visits, mapping) +
    geom_radsun(stat = "echofalse", inner_radius = radii[1],
                sunburst_radii = radii, label_size = 3.2,
                blocks_colors = c("#24557C", "#1B9088", "#D97A46",
                                  "#805E92", "#B44968", "#47795B")) +
    sunburst_text_manual(path1 = "East", angle1 = -60, path2 = "South", angle2 = 60,
                         path3 = "Hill", angle3 = 60, path4 = "Bay", angle4 = -60) +
    theme_radsun_classic() + theme(legend.position = "none")
}

# Each petal spans the full arc of one round in one region.
petals <- visit_chart(aes(hierarchy = c(region, round)), c(.8, 1.48, 2.05)) +
  geom_flower(aes(value = score), ylim = c(0, 100), height = 1.6,
              curvature = .9, bend = .49) +
  flower_manual(path1 = c("North", "2"), tip1 = .65,
                path2 = c("West", "3"), bend2 = .7)

regions <- visit_chart(aes(hierarchy = c(region, station)), c(1.6, 2.12, 2.55))
center_bars <- regions +
  geom_polarbar(aes(value = score), inner_out = TRUE, ylim = c(0, 100))
ring_bars <- regions +
  geom_polarbar(aes(value = score), base_radius = .5, ylim = c(0, 100))
outer_bars <- regions +
  geom_polarbar(aes(value = score), height = .85, ylim = c(0, 100),
                align_zero = FALSE)
stacks <- regions +
  geom_polarstackbar(aes(stack = shift), stack_fills = c(Early = "#91BEC8", Late = "#24405A"),
                     base_radius = .45, alpha = 1)
inner_boxes <- regions +
  geom_polarboxplot(aes(value = score), base_radius = .35, width = .56,
                    linewidth = .38, ylim = c(0, 100), alpha = .9)
outer_boxes <- regions +
  geom_polarboxplot(aes(value = score), width = .56, height = 1.6,
                    linewidth = .38, ylim = c(0, 100), alpha = .9)
stems <- regions +
  geom_polarlollipop(aes(value = score), stat = "p90", ylim = c(0, 100),
                     size = 2.6, height = .85, align_zero = FALSE)
petals
