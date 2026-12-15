# radarsunburst 0.3.0 | 一张考核表怎样决定两条雷达线和三层旭日图
# 在项目根目录执行 source("docs/lesson/aligned-example.R", encoding = "UTF-8")
# 也可在已安装 0.3.0 的环境中直接执行。使用虚构考核项目。
# ---- setup
library(ggplot2)
root <- if (file.exists("R/geom-radsun.R")) "." else "../.."
if (file.exists(file.path(root, "R/geom-radsun.R")) &&
    requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(root, quiet = TRUE)
} else {
  library(radarsunburst)
}
stopifnot("mapping" %in% names(formals(geom_radsun)))
# ---- data
d <- data.frame(
  subject = rep(c("美术", "体育", "音乐", "科学"), c(4, 3, 2, 1)),
  topic = c("绘画", "绘画", "手工", "手工", "田径",
            "田径", "球类", "声乐", "器乐", "实验"),
  item = c("素描", "色彩", "剪纸", "陶艺", "短跑",
           "跳远", "篮球", "演唱", "钢琴", NA),
  A = c(90, 90, 70, 30, 50, 60, 55, 85, 95, 65),
  B = c(60, 60, 50, 50, 80, 95, 95, 60, 70, 85)
)
# ---- quick
p0 <- ggplot(d, aes(
  hierarchy = c(subject, topic, item),
  metrics = c(A, B), stat = "mean"
)) +
  geom_radsun(label_format = "global", radar_limits = c(0, 100)) +
  theme_radar_sunburst()
# ---- layer
p1 <- ggplot(d) +
  geom_radsun(
    aes(hierarchy = c(subject, topic, item),
        metrics = c(A, B), stat = "mean"),
    label_format = "global", radar_limits = c(0, 100)
  ) + theme_radar_sunburst()
# ---- summary
m <- c("A", "B")
h <- c("subject", "topic", "item")
s <- radar_sunburst_data(d, metrics = m, hierarchy = h, stat = "mean")
z <- s$nodes
print(s$radar)
print(round(s$angles * 180 / pi, 2))
print(tapply(z$count, z$level, sum))
# ---- stats
score <- function(method) {
  radar_sunburst_data(d, m, hierarchy = h, stat = method)$radar
}
methods_used <- c("mean", "median", "mode", "min", "max", "first", "last")
print(sapply(methods_used, function(k) score(k)["A", "美术"]))
print(score(function(x) diff(range(x))))
# ---- manual
rubric <- data.frame(
  subject = c("体育", "科学", "音乐", "美术"),
  B = c(88, 85, 70, 58),
  A = c(60, 65, 85, 78)
)
p_manual <- ggplot(d, aes(
  hierarchy = c(subject, topic, item),
  metrics = c(A, B), stat = NA
)) +
  geom_radsun(radar_limits = c(0, 100),
              label_format = "global") +
  scale_radar_manual(rubric) +
  theme_radar_sunburst()
# ---- order
art_id <- z$id[z$level == 1 & z$label == "美术"]
stopifnot(length(art_id) == 1)
ord <- setNames(list(c("绘画", "手工")), art_id)
font <- if (.Platform$OS.type == "windows") "Microsoft YaHei" else ""
# ---- full
p <- ggplot(d, aes(
  hierarchy = c(subject, topic, item),
  metrics = c(A, B), stat = "mean"
)) +
  geom_radsun(
    data = NULL, group = NULL,
    label_format = "global", radar_limits = c(0, 100),
    group_order = c("A", "B"),
    root_order = c("美术", "体育", "音乐", "科学"),
    branch_order = ord,
    metric_labels = c("甲组", "乙组"),
    metric_colors = c(A = "#C2410C", B = "#155AC0"),
    blocks_colors = c("美术" = "#116B65", "体育" = "#445483",
                    "音乐" = "#905622", "科学" = "#763B60"),
    radar_radius = 2.4, sunburst_radii = c(2.4, 3.25, 4.1, 4.95),
    label_size = 3.65, min_label_size = 1.65,
    label_colour = "white", metric_label_colour = "#17314B",
    label_angle = 0, label_family = font,
    line_width = 1.05, point_size = 2.7, fill_alpha = 0.14,
    border_width = 0.45, ticks = c(0, 20, 40, 80, 100)
  ) +
  theme_radar_sunburst(base_size = 12, base_family = font)
# ---- compare
# 对照图只保留科目圈，避免小图文字拥挤。两图只切换统计量。
compare_plot <- function(method) {
  ggplot(d, aes(hierarchy = subject, metrics = c(A, B), stat = method)) +
    geom_radsun(
      label_format = "none", radar_limits = c(0, 100), ticks = c(40, 100),
      metric_labels = c("甲组", "乙组"),
      metric_colors = c(A = "#C2410C", B = "#155AC0"),
      blocks_colors = c("#116B65", "#445483", "#905622", "#763B60"),
      radar_radius = 2.4, sunburst_radii = c(2.4, 3.25),
      label_size = 5, label_family = font,
      line_width = 1.3, point_size = 3, fill_alpha = 0.14
    ) + theme_radar_sunburst(base_family = font)
}
p_mean <- compare_plot("mean")
p_median <- compare_plot("median")
# ---- other
p_fast <- radar_sunburst(
  data = d, metrics = m, hierarchy = h, stat = "mean",
  label_format = "global", radar_limits = c(0, 100),
  theme = theme_radar_sunburst(base_size = 12, base_family = font)
)
s_full <- radar_sunburst_data(
  data = d, metrics = m, group = NULL, hierarchy = h, stat = "mean",
  radar_limits = c(0, 100), group_order = m,
  root_order = c("美术", "体育", "音乐", "科学"), branch_order = ord
)
# ---- verify
result <- function(plot) attr(plot, "radar_sunburst_summary")
stopifnot(
  identical(result(p0), result(p1)), identical(result(p0), result(p_fast)),
  identical(result(p), s_full), identical(result(p_manual)$nodes, s$nodes),
  result(p_manual)$radar["A", "美术"] == 78,
  identical(unname(s$radar["A", ]), c(70, 55, 90, 65)),
  identical(unname(s$radar["B", ]), c(55, 90, 65, 85)),
  isTRUE(all.equal(unname(s$angles) * 180 / pi, c(0, 126, 216, 270)))
)
# ---- errors
# 在副本中试错，展示实际提示，不修改 d。
check_case <- function(x, fields = h) {
  tryCatch({
    radar_sunburst_data(x, m, hierarchy = fields)
    "OK"
  }, error = function(e) conditionMessage(e))
}
message("下面五行是刻意构造的反例，脚本会接住错误并继续。")
bad <- d
bad$A[4] <- NA
print(check_case(bad))
bad <- d
bad$A[4] <- "30"
print(check_case(bad))
print(check_case(as.list(d)))
print(check_case(d, c("subject", "item", "topic")))
print(check_case(d[1:7, ]))
# ---- fix
raw <- trimws(as.character(bad$A))
num <- suppressWarnings(as.numeric(raw))
problem <- which(!is.finite(num))
print(data.frame(row = problem, input = raw[problem]))
if (!length(problem)) bad$A <- num
stopifnot(check_case(bad) == "OK")
# ---- legacy
# 仅为对照旧布局：A、B、C 三个数值列成了三条轴，分组列决定线。
old <- data.frame(team = c("甲", "乙"), subject = c("美术", "体育"),
                  A = c(70, 50), B = c(60, 80), C = c(85, 90))
p_old <- ggplot(old) +
  geom_radsun(metrics = c("A", "B", "C"), group = "team",
              hierarchy = "subject", group_colors = c("red", "blue"),
              metric_ring = c(1.06, 1.55), show_metric_labels = TRUE,
              metric_label_size = 3, metric_colors = "#E5E7EB") +
  theme_radar_sunburst()
# ---- export
# 在需要时单独执行以下代码，默认不会自动保存文件。
# ggsave("subjects.png", plot = p, width = 12, height = 10, dpi = 300)
# w <- radar_sunburstly(p, width = 960, height = 800, dynamicTicks = FALSE)
# htmlwidgets::saveWidget(w, "subjects.html", selfcontained = FALSE)
# CSV 另存了一份相同的 d。若在仓库根目录读取，可用以下语句。
# d <- read.csv("docs/lesson/items.csv", fileEncoding = "UTF-8", na.strings = "")
message("核对完成。输入 print(p)、print(p_mean)、print(p_median) 或 print(p_manual) 看图。")
if (interactive()) print(p)
