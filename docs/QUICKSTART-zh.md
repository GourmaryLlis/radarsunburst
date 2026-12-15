# 从一张评分表到雷达旭日图

0.4.0 中，每行代表一个考核项目。要同时看项目分布和两组表现，就把学科放在第一层，把两组分数放在两列。

```r
library(ggplot2)
library(radarsunburst)
d <- data.frame(
  subject = c("美术", "美术", "体育", "音乐"),
  topic = c("绘画", "手工", "田径", "声乐"),
  A = c(70, 90, 60, 75), B = c(80, 60, 70, 95)
)
p <- ggplot(d, aes(metrics = c(A, B), hierarchy = c(subject, topic),
                    stat = "mean")) +
  geom_radsun(radar_limits = c(0, 100), label_format = "global") +
  theme_radar_sunburst()
p
s <- attr(p, "radar_sunburst_summary")
s$angles * 180 / pi
s$radar
```

美术占一半，另外两科各占四分之一。三根轴指向 0°、135°、225°。A 的美术点是 80，B 的美术点是 70。
可把 aes() 原样移进 geom_radsun()。显式 group 参数会启用 0.1 的独立分组画法。

## 按问题选择统计量

- 想看一般表现，用 mean、median、mode。众数并列时取最早出现的数。first、last 也按输入行序。trimmed_mean 两端各剪去 10%，不足一行向下取整。
- 想看稳定性，用 var、sd、se、cv、mad、iqr、range。var 和 sd 是样本统计量，单个观测会报错。se 是标准差除以样本量平方根，cv 是标准差除以均值绝对值，分母为零会报错。range 只给最大减最小。
- 想看边界，用 min、max、q1、q3、p0 到 p100。想看总量和个数，用 sum、n、n_distinct。还有 rms、geometric_mean、harmonic_mean。几何均值要求非负，调和均值要求正数。统计函数必须返回单个有限数。
- 计算时要求数值列完整、有限。NA、Inf、字符串会指出列或行。去除记录会同时改变弧宽。只想换分数可保留原始分类，设 stat = NA 后再加手动值。
- stat = NA 预留空心。stat = "echofalse" 从半径零开始画纯旭日，后加两种雷达规则都忽略。其余有效的对齐图以最后一条雷达规则为准。图层在加号左侧先计算，如果原统计量本来算不出来，请从 NA 起步。旧版显式 group 只支持均值。
- hierarchy 按输入顺序从内到外。程序无法猜出科目和子项的语义，不会自动交换。末端缺失表示分支到此结束，缺了中间层却有更外层会报错。直接调用需要非空数据框。

```r
blank <- ggplot(d, aes(hierarchy = c(subject, topic), stat = NA)) +
  geom_radsun() + theme_radar_sunburst(preset = "paper")
blank + scale_radar_manual(values = c(美术 = 1, 体育 = 20, 音乐 = 8))
p + scale_radar_manual(list(A = c(美术 = 72, 体育 = 64, 音乐 = 80),
                            B = c(美术 = 80, 体育 = 82, 音乐 = 90)))
p + algorithm_radar_manual(fun = function(x, data, root, metric) {
  # x 为当前科目、当前指标的一列，data 为该科目所有原始行
  if (metric == "A") median(x) else mean(x)
})
```

## 让角度和数量各司其职

radius = "count" 依据行数，"uniform" 只平分第一圈。degree 指定绝对度数，没指定的兄弟按原有比例分余量。指定全部时总和必须正好等于可用角度。unit = "radius" 指相对权重，未指定者为 1。提前终止的行先保留空弧。所有数量和百分比仍按原始行数计算。圆中第一根轴朝上，半圆和扇形以竖直方向为中心，从左向右画，折线和网格都不闭合，取消填充。完整雷达至少三类，开放雷达至少两类。

```r
q <- p + order_root_manual(c("美术", "音乐")) +
  radius_root_manual(c(美术 = 150)) +
  order_layer1_manual(path = "美术", order = c("手工", "绘画")) +
  radius_layer1_manual(path = "美术", values = c(绘画 = 2, 手工 = 1), unit = "radius")
# 再深一层用 radius_layer2_manual(path = c("美术", "绘画"), values = ...)
# 任意深度用 radius_layer_manual() 和 order_layer_manual()，path 写到父节点。
b <- ggplot_build(q)
radsun_extract(b, "nodes")[, c("label", "count", "degrees", "midpoint")]
radsun_extract(b, "points")[, c("series", "axis", "value", "x", "y", "colour")]
idx <- radsun_extract(b, "layers")
b$data[[idx$index[idx$role == "points"]]]
```

## 让读者先看重点

blocks_colors 或离散 scale_fill_manual() 控制母类。metric_colors 或离散 scale_color_manual() 控制雷达线。可换成 ggsci 离散色卡。metric_fill 默认跟线色，FALSE 关掉填充，指定色向量可分开控制。连续渐变色标不适合离散分组。label_format 控制静态标签，name 仅名称，none 加计数，global、root、parent 再加对应百分比。原 root_colors、percent 暂留为兼容别名。

```r
q + sunburst_color_manual(margin = "none", path1 = c("美术", "绘画"),
                          col1 = "#654321", margin1 = 1, linewidth1 = 0.8) +
  sunburst_fill_manual(path1 = c("美术", "绘画"), fil1 = "#315775",
                       path2 = c("美术", "手工"), fill2 = "#346C70") +
  sunburst_text_manual(path1 = "美术", label1 = "美术科", size1 = 4,
                       face1 = "bold.italic", colour1 = "white",
                       path2 = c("美术", "手工"), label2 = "")
# 交互提示可单独改字
if (requireNamespace("plotly", quietly = TRUE))
  radar_sunburstly(p, text = function(x) sub("Count:", "项目数", x))
```

数字后缀把 path、颜色和文字设置配成一组，编号不限制。边框支持 color、colour、col，填色支持 fill、fil。字体可设 family、fontface、size、angle、lineheight、alpha、hjust、vjust。过长会缩小，低于最小字号隐藏。邻居画的共边仍可能可见。

| margin | 名称 | 绘制的边 |
| --- | --- | --- |
| 0 | none | 无 |
| 1 | all | 四边 |
| 2 | bottom | 靠近圆心的弧 |
| 3 | outer | 远离圆心的弧 |
| 4 | horizontal | 内外两条弧，含边界 |
| 5 | internal | 从第二层起只画内弧 |
| 6 | vertical | 沿半径的两条直边 |

[可运行的评分例子](lesson/aligned-example.R) · [0.2.0 历史讲义，手工分数写法已更新](radarsunburst-guide-zh.pdf)

## 直接给同一张图换专用主题

```r
p + theme_radsun_paper()
p + theme_radsun_night()
p + theme_radsun_report() + theme(legend.position = "right")
p + theme_radsun_paper(grid_colour = "#A6BBC6", axis_width = .35) +
  labs(fill = "科目", colour = "班级")
```

图例中的色块对应第一圈，线和点对应指标列。主题还控制扇块深浅、标签、雷达网格、轴线和内外间距。手动设置的参数优先。半圆和扇形默认补齐两侧边界和完整弧线，在 geom_radsun() 中设 polar_grid = "full" 可保留整套 360° 参考圆。两种情况下数据线均保持开放。
