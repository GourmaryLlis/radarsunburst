library(ggplot2)
library(radarsunburst)

# One row per task. The first ring allocates 180 degrees by task count.
school <- ggplot(radar_school, aes(hierarchy = c(subject, topic, item),
                                  metrics = c(A, B))) +
  geom_radsun(orientation = "inward", style = "semicircle", radar_radius = 1.65,
              radar_limits = c(0, 100), ticks = seq(0, 100, 25),
              metric_labels = c("Class A", "Class B")) +
  theme_radsun_paper(base_size = 12) +
  labs(title = "Where do the two classes differ?",
       subtitle = "Mean score out of 100    /    Wider subjects contain more tasks",
       fill = "Subject", colour = "Mean score",
       caption = "Read outwards from subject to topic to task. Service has no subgroups.") +
  theme(plot.caption = element_text(hjust = 0), plot.title.position = "plot",
        plot.caption.position = "plot")
school
