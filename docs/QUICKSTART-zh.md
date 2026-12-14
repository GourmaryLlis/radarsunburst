# 从一张评分表到雷达旭日图

0.2.0 中，每行代表一个考核项目。要同时看项目分布和两组表现，就把学科放在第一层，把两组分数放在两列。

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
  geom_radsun(radar_limits = c(0, 100), percent = "global") +
  theme_radar_sunburst()
p
s <- attr(p, "radar_sunburst_summary")
s$angles * 180 / pi
s$radar
```

美术占一半，另外两科各占四分之一。三根轴指向 0°、135°、225°。A 的美术点是 80，B 的美术点是 70。
可把 aes() 原样移进 geom_radsun()。显式 group 参数会启用 0.1 的独立分组画法。

[详细说明](GUIDE-zh.md) · [完整讲义](radarsunburst-guide-zh.pdf)
