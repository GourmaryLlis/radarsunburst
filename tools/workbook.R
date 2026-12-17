# 01 | Smallest call
library(radarsunburst)
radar_sunburst(radar_tickets, "reply", hierarchy = "category", orientation = "horizontal")

# 02 | Two profiles on a semicircle
library(ggplot2)
d <- radar_tickets
base <- ggplot(d, aes(hierarchy = c(category, issue, detail),
                      metrics = c(reply, solved), stat = "mean"))
p <- base + geom_radsun(orientation = "inward", style = "semicircle", radar_limits = c(0, 100))
p + theme_radsun_standard()
s <- radar_sunburst_data(d, c("reply", "solved"), hierarchy = "category")
s$radar
radsun_extract(ggplot_build(p), "points")

# 03 | Change the statistic or supply one score per root
one <- radar_sunburst(d, "reply", hierarchy = "category", orientation = "horizontal")
v <- c(Delivery = 85, Billing = 70, Returns = 90, Account = 55, Other = 75)
one + scale_radar_manual(values = v)
p + algorithm_radar_manual(fun = function(x, root, metric, data) {
  if (root == "Delivery" && metric == "solved") mean(x[data$issue == "Delay"]) else mean(x)
})
base + geom_radsun(orientation = "horizontal", stat = NA) + theme_radar_sunburst()
base + geom_radsun(orientation = "horizontal", stat = "echofalse") + theme_radsun_night()

# 04 | Choose angles and order
p + order_root_manual(c("Delivery", "Account")) +
  radius_root_manual(c(Delivery = 50)) +
  order_layer1_manual("Delivery", c("Missing", "Delay")) +
  radius_layer1_manual("Delivery", c(Delay = 30)) +
  order_layer2_manual(c("Delivery", "Delay"), c("Overseas", "Local")) +
  radius_layer2_manual(c("Delivery", "Delay"), c(Overseas = 20))
p + order_layer_manual(c("Delivery", "Delay"), "Overseas") +
  radius_layer_manual(c("Delivery", "Delay"),
                      c(Overseas = 2, Local = 1), unit = "radius")

# 05 | Set exact styles by path
p + sunburst_fill_manual(path = "Delivery", fil = "#244863") +
  sunburst_color_manual(margin = "none", path1 = "Delivery",
    col1 = "gold", margin1 = c("outer", "start", "end"),
    path2 = c("Delivery", "Delay"), colour2 = "navy", margin2 = 2) +
  sunburst_label_manual(path = "Delivery", text = "Ship") +
  sunburst_font_manual(path = "Delivery", face = "italic", colour = "white") +
  sunburst_size_manual(path = "Delivery", size = 3.8) +
  sunburst_text_manual(path = "Account", face = "bold")

# 06 | Three independent numeric channels
g <- ggplot(d, aes(hierarchy = c(category, issue), metrics = c(reply, solved),
                   sunburst_alpha = solved, sunburst_fil = reply - solved,
                   sunburst_col = reply)) +
  geom_radsun(orientation = "horizontal", radar_limits = c(0, 100), border_width = .9) +
  theme_radsun_paper()
g + sunburst_fill_gradient2(low = "#61B4D9", mid = "white",
                            high = "#FF975A", midpoint = 0) +
  sunburst_color_gradient(low = "#ABB4B8", high = "#122C46") +
  sunburst_alpha_gradient(low = .1, high = 1)
g + sunburst_fill_gradient(low = "ivory", high = "coral") +
  sunburst_color_gradient2(low = "navy", mid = "grey80", high = "brown",
                           midpoint = 75) +
  sunburst_alpha_gradient2(low = .4, mid = 1, high = .6, midpoint = 75)
g + sunburst_fill_gradientn(colors = c("skyblue", "white", "tan")) +
  sunburst_color_gradientn(colours = c("navy", "grey", "black")) +
  sunburst_alpha_gradientn(c(.1, .55, 1), values = c(0, .3, 1))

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
p + theme_radsun_classic()
p + theme_radsun_standard()
p + theme_radsun_paper()
p + theme_radsun_night()
p + theme_radsun_report()
b <- ggplot_build(g)
radsun_extract(b, "nodes")
radsun_extract(b, "layers")
if (requireNamespace("plotly", quietly = TRUE)) {
  widget <- radar_sunburstly(p, text = function(x) sub("Count:", "Tickets:", x))
  if (interactive()) print(widget)
}

# 09 | Recreate both installed case studies
source(system.file("examples", "tickets.R", package = "radarsunburst"))
source(system.file("examples", "enrichment.R", package = "radarsunburst"))
tickets
enrichment

# 10 | Turn an open profile and keep labels facing the centre
for (turn in c(-35, 0, 35)) {
  rotated <- base + geom_radsun(style = "fan", fandegree = 140, rotation = turn,
                                orientation = "inward", radar_limits = c(0, 100)) +
    theme_radsun_standard()
  print(rotated)
}
