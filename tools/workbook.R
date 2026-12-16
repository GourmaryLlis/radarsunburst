# 01 | Smallest call
library(radarsunburst)
radar_sunburst(radar_school, "A", hierarchy = "subject")

# 02 | Two profiles on a semicircle
library(ggplot2)
d <- radar_school
base <- ggplot(d, aes(hierarchy = c(subject, topic, item),
                      metrics = c(A, B), stat = "mean"))
p <- base + geom_radsun(style = "semicircle", radar_limits = c(0, 100))
p + theme_radsun_paper()
s <- radar_sunburst_data(d, c("A", "B"), hierarchy = "subject")
s$radar
radsun_extract(ggplot_build(p), "points")

# 03 | Change the statistic or supply one score per root
one <- radar_sunburst(d, "A", hierarchy = "subject")
v <- c(Art = 88, Sport = 56, Science = 84, Music = 68,
       Reading = 93, Service = 65)
one + scale_radar_manual(values = v)
p + algorithm_radar_manual(fun = function(x, root, metric, data) {
  if (root == "Art" && metric == "A") max(x) else median(x)
})
base + geom_radsun(stat = NA) + theme_radar_sunburst()
base + geom_radsun(stat = "echofalse") + theme_radsun_night()

# 04 | Choose angles and order
p + order_root_manual(c("Art", "Music")) +
  radius_root_manual(c(Art = 50)) +
  order_layer1_manual("Art", c("Craft", "Drawing")) +
  radius_layer1_manual("Art", c(Craft = 30)) +
  order_layer2_manual(c("Art", "Craft"), c("Clay", "Paper")) +
  radius_layer2_manual(c("Art", "Craft"), c(Clay = 20))
p + order_layer_manual(c("Art", "Drawing"), "Wash") +
  radius_layer_manual(c("Art", "Drawing"),
                      c(Wash = 2, Sketch = 1), unit = "radius")

# 05 | Set exact styles by path
p + sunburst_fill_manual(path = "Art", fil = "#244863") +
  sunburst_color_manual(path1 = "Art", col1 = "gold", margin1 = 1,
    path2 = c("Art", "Craft"), colour2 = "navy", margin2 = 2) +
  sunburst_label_manual(path = "Art", text = "Arts") +
  sunburst_font_manual(path = "Art", face = "italic") +
  sunburst_size_manual(path = "Art", size = 3.8) +
  sunburst_text_manual(path = "Music", angle = 20, face = "bold")

# 06 | Three independent numeric channels
g <- ggplot(d, aes(hierarchy = c(subject, topic), metrics = c(A, B),
                   sunburst_alpha = B, sunburst_fil = A - B,
                   sunburst_col = A)) +
  geom_radsun(radar_limits = c(0, 100), border_width = .9) +
  theme_radsun_paper()
g + sunburst_fill_gradient2(low = "#61B4D9", mid = "white",
                            high = "#FF975A", midpoint = 0) +
  sunburst_color_gradient(low = "#ABB4B8", high = "#122C46") +
  sunburst_alpha_gradient(low = .55, high = 1)
g + sunburst_fill_gradient(low = "ivory", high = "coral") +
  sunburst_color_gradient2(midpoint = 75) +
  sunburst_alpha_gradient2(low = .4, mid = 1, high = .6, midpoint = 75)
g + sunburst_fill_gradientn(colors = c("skyblue", "white", "tan")) +
  sunburst_color_gradientn(colours = c("navy", "grey", "black")) +
  sunburst_alpha_gradientn(c(.5, .95, 1), values = c(0, .3, 1))

# 07 | Every spelling is callable
g + sunburst_fil_gradient() + sunburst_col_gradient()
g + sunburst_fil_gradient2() + sunburst_col_gradient2(midpoint = 75)
pal <- c("navy", "grey", "orange")
g + sunburst_fil_gradientn(colors = pal) +
  sunburst_col_gradientn(colors = pal)
g + sunburst_colour_gradient()
g + sunburst_colour_gradient2(midpoint = 75)
g + sunburst_colour_gradientn(colours = pal)

# 08 | Change the theme or inspect the data
p + theme_radar_sunburst()
p + theme_radsun_paper()
p + theme_radsun_night()
p + theme_radsun_report()
b <- ggplot_build(g)
radsun_extract(b, "nodes")
radsun_extract(b, "layers")
if (requireNamespace("plotly", quietly = TRUE)) {
  widget <- radar_sunburstly(p, text = function(x) sub("Count:", "Tasks:", x))
  if (interactive()) print(widget)
}

# 09 | Recreate both installed case studies
source(system.file("examples", "school.R", package = "radarsunburst"))
source(system.file("examples", "enrichment.R", package = "radarsunburst"))
school
enrichment
