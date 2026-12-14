# Run in a new Rscript process after installing into exercise/library.
library(radarsunburst)
library(ggplot2)
stopifnot(identical(normalizePath(find.package("radarsunburst")),
                    normalizePath("library/radarsunburst")))
print(packageDescription("radarsunburst", fields = c("Title", "Description", "Maintainer", "License")))
d <- radar_sunburst_demo
m <- paste0("score_", c("stability", "efficiency", "innovation", "quality", "collaboration"))
h <- c("main_category", "sub_category", "leaf_category")
s <- radar_sunburst_data(d, m, "series", h)
print(s$radar)
n <- s$nodes
print(n[, c("label", "count", "parent_proportion", "root_proportion", "global_proportion")])
stopifnot(nrow(d) == 40L, nrow(n) == 21L, identical(n$count[n$level == 1], rep(8L, 5)),
          isTRUE(all.equal(s$radar_limits, c(26.65, 100.35))))
leaf <- n[n$label == "D1-1", ]
stopifnot(nrow(leaf) == 1, leaf$count == 2, leaf$root_proportion == .25,
          leaf$parent_proportion == .5, leaf$global_proportion == .05)
bad <- d
bad$score_quality[2] <- NA_real_
msg <- tryCatch(radar_sunburst_data(bad, m, "series", h), error = conditionMessage)
stopifnot(is.character(msg), grepl("score_quality.*rows: 2", msg))
cat("Expected rejection:", msg, "\n")
draw <- function(mode) ggplot(d) +
  geom_radsun(metrics = m, group = "series", hierarchy = h, percent = mode,
              metric_labels = c("Stability","Efficiency","Innovation","Quality","Collaboration")) +
  theme_radar_sunburst() + labs(title = paste("40 records  / ", mode))
save_chart <- function(p, name, interactive = TRUE) {
  ggsave(paste0(name, ".png"), p, width = 12, height = 8, dpi = 130, type = "cairo")
  if (interactive) {
    w <- radar_sunburstly(p, width = 1020, height = 740)
    htmlwidgets::saveWidget(w, paste0(name, ".html"), selfcontained = FALSE, libdir = "assets")
  }
}
for (mode in c("root","parent","global","none")) save_chart(draw(mode), mode)
p <- draw("root")
stopifnot(inherits(plotly::ggplotly(p, tooltip = "text"), "plotly"))
save_chart(p + ggthemes::theme_few() + theme(legend.position = "bottom"), "theme", FALSE)
small <- data.frame(team = c("A","A","B","B","B"), category = c("X","X","X","Y","Y"),
                    child = c("X1","X2","X1","Y1",""), quality = c(70,90,40,60,80),
                    efficiency = c(50,70,60,80,100), innovation = c(60,80,30,50,70))
toy <- function(x, ...) radar_sunburst(x, c("quality","efficiency","innovation"), "team",
                                        c("category","child"), ...)
a <- toy(small)
data <- attr(a, "radar_sunburst_summary")
stopifnot(identical(unname(data$radar), rbind(c(80,60,70),c(60,80,50))),
          isTRUE(all.equal(data$radar_limits, c(26.5, 103.5))))
save_chart(a, "five")
save_chart(toy(small, radar_limits = c(0,100)), "fixed", FALSE)
small$category <- ifelse(small$category == "X", "\u7532", "\u4e59")
small$child <- c("\u5171\u540c","\u5176\u4ed6","\u5171\u540c","\u5171\u540c","")
save_chart(toy(small, label_family = "Microsoft YaHei"), "chinese")
rare <- data.frame(team = rep(c("A","B"), 50), category = "All",
                  child = c(rep("Common", 85), paste("Rare", 1:15)),
                  quality = 1:100, efficiency = 2:101, innovation = 3:102)
save_chart(toy(rare), "rare")
print(sessionInfo())

items <- data.frame(subject = rep(c("Art", "PE", "Music", "Science"), c(4,3,2,1)),
                    topic = c("Draw","Draw","Craft","Craft","Track","Track",
                              "Ball","Voice","Piano","Lab"),
                    A = c(90,90,70,30,50,60,55,85,95,65),
                    B = c(60,60,50,50,80,95,95,60,70,85))
aligned <- ggplot(items, aes(metrics = c(A, B), hierarchy = c(subject, topic),
                            stat = "mean")) +
  geom_radsun(radar_limits = c(0, 100), percent = "global", fill_alpha = 0.12) +
  theme_radar_sunburst()
s <- attr(aligned, "radar_sunburst_summary")
stopifnot(isTRUE(all.equal(unname(s$angles) * 180/pi, c(0,126,216,270))),
          s$radar["A","Art"] == 70)
save_chart(aligned, "aligned")
