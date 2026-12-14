# radarsunburst 0.2.0 使用说明

[从 4 行数据开始](QUICKSTART-zh.md) · [带图讲义](radarsunburst-guide-zh.pdf) · [完整 R 代码](lesson/aligned-example.R) · [10 行 CSV](lesson/items.csv)

## 为什么让第一层决定轴

同一科目的覆盖范围和成绩需要一起阅读。旭日图按行数分配角度，雷达点的距离表示分数。
从正上方顺时针量角，第一科的弧中点固定为 0°。其他轴取该科起止角的平均值。
每一行沿层级路径计数一次。同名分项按完整路径区分。缺少末级可停在父层，后续空位保留。缺根、跳层会报错。
各科占比不同会改变雷达面积，请按轴比较数值。

## 为什么用 aes()

表达数据各列的角色，分开指定字号和颜色。可以在 ggplot 或 geom_radsun 中使用
`aes(metrics = c(A, B), hierarchy = c(subject, topic), stat = "median")`。
也可以用图层参数 `metrics = c("A", "B"), hierarchy = c("subject", "topic")`。
同一个键的局部设置覆盖全局映射，同一图层两处重复指定会报错。第一层至少要有三个不同的实际类别。
metrics 至少选一列，每列生成一条线及其同色填充。用 metric_colors 控制系列颜色，用 root_colors 控制类别颜色。
第一条 sunburst_radii 边界必须等于 radar_radius，不能另加 metric_ring。

## 为什么提供多个统计量

- mean 看平均水平，median 减弱极端值影响，mode 看最高频的值，并列时取最先出现的值。
- min 和 max 看两端，first 和 last 使用输入表的行序，需要按时间比较时先排序。
- 自定义函数接收某一科某一列的全部数值，返回一个有限数。
- 已有外部评分时用 stat = "manual"，把独立的数据框传给 manual。第一列层级字段按原列名提供，每个根恰好一行，并提供每个系列的分数列。行列可调序。分类计数仍来自原表。

自动计算拒绝非数值、缺失和无穷分数。手动模式只从手动表读分数。
默认范围按绘出的值两端各扩 5%，固定百分制可用 radar_limits = c(0, 100)。
percent 只控制显示分母。默认 root 让每个根显示 100%，按整表比较请用 global。

## 兼容与核对

传入显式 group 时沿用 0.1 的等角指标轴、按组求均值和可选指标环。新版省去 group。
用 `attr(p, "radar_sunburst_summary")` 查看 radar、angles、nodes 和 radar_limits。
完整参数见 `?geom_radsun` 和 `?radar_sunburst_data`。交互图用 `radar_sunburstly(p)`。
