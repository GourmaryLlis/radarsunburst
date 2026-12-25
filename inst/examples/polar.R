# Eight views of the same simulated monitoring visits. A missing station
# means the visit was recorded only at the region level.
library(ggplot2)
library(radarsunburst)

file <- system.file("extdata", "visits.csv", package = "radarsunburst")
visits <- read.csv(file, na.strings = c("", "NA"))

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

# Each petal spans the full arc of one round in one region. Change
# allow_overlap to TRUE to draw region petals across the round sectors too.
petals <- visit_chart(aes(hierarchy = c(region, round)), c(.8, 1.48, 2.05)) +
  geom_flower(aes(value = score), levels = "all", allow_overlap = FALSE,
              ylim = c(0, 100), height = 1.6, curvature = .9, bend = .49) +
  flower_manual(path1 = c("North", "2"), tip1 = .65,
                path2 = c("West", "3"), bend2 = .7)

regions <- visit_chart(aes(hierarchy = c(region, station)), c(1.6, 2.12, 2.55))
# The two inner charts average scores by region. Outer bars use each
# terminal path, including South and Hill where there is no station.
center_bars <- regions +
  geom_polarbar(aes(value = score), base_radius = 0, ylim = c(0, 100))
ring_bars <- regions +
  geom_polarbar(aes(value = score), base_radius = .5, ylim = c(0, 100))
outer_bars <- regions +
  geom_polarbar(aes(value = score), base_radius = -1, align_zero = FALSE,
                height = .85, ylim = c(0, 100))

# The stacked layer reads a separate table of counts, one row per region.
# On the original rows, geom_polarstackbar(aes(stack = shift)) also counts visits.
shifts <- as.data.frame.matrix(table(visits$region, visits$shift))
shifts$region <- rownames(shifts)
stacks <- regions +
  geom_polarstackbar(aes(metrics = c(Early, Late)), df = shifts, stat = "identity",
                     base_radius = .45, alpha = 1,
                     stack_fills = c(Early = "#91BEC8", Late = "#24405A"))

# Both layers calculate quartiles and whiskers from the raw visits.
inner_boxes <- regions +
  geom_polarboxplot(aes(value = score), base_radius = .35, width = .56,
                    linewidth = .38, ylim = c(0, 100), alpha = .9)
outer_boxes <- regions +
  geom_polarboxplot(aes(value = score), base_radius = -1.1, align_zero = TRUE,
                    width = .56, height = 1.6,
                    linewidth = .38, ylim = c(0, 100), alpha = .9)

# Stem length shows the 90th percentile. Point size shows the mean score
# divided by 25, with a different point outline at North/N2.
stems <- regions +
  geom_polarlollipop(aes(value = score, size = score / 25), stat = "p90",
                     style_stat = list(size = "mean"), point_color = list("North/N2" = "#193853"),
                     base_radius = -1, align_zero = FALSE, height = .85, ylim = c(0, 100))
petals
