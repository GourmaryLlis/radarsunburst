# 在 Windows 上亲自检查一次

**只想验收，就双击 `01_CHECK.cmd`。** 等几分钟，不要关掉黑色窗口。检查结束会在默认浏览器打开中文报告。按里面的链接看图、点图例、核对数字，最后点“下载核对记录”。关闭页面前请保存，记录只在你本机。检查可能联网核实包名、依赖和网址，不会把包传给 Win-builder 或 CRAN，也不会代你发邮件。

| 入口 | 什么时候用 | 实际做什么 |
| --- | --- | --- |
| `01_CHECK.cmd` | 这次先跑它 | 核对 `artifacts/release` 下的原始候选包和本目录 SHA-256。文件不符就停止，防止检查错版本。 |
| `02_REBUILD.cmd` | 想学打包或改过源码 | 复制当前包输入到临时目录，再用 `R CMD build` 生成一份练习包，继续做相同检查。它不覆盖候选包，哈希通常会变。 |

两个入口都先装到本轮独立的 `exercise/library`，从新 R 会话测试五个函数，生成静态图和交互图。然后依次做普通检查、本机严格检查、开发版严格检查。结果按时间保存在 `results/日期-时间-进程号/`。浏览器未打开时，双击该目录的 `index.html`。不要单独移动 HTML，旁边有它需要的脚本。

## 怎么读结果

| 看哪里 | 正常情况 | 为什么要查 |
| --- | --- | --- |
| `summary.txt`、`contents.txt` | 有版本和哈希，无原型、开发工具和验收目录 | 确认检查的文件和准备分发的一致 |
| `exercise/smoke.log`、`charts.log` | 新会话能加载，数字吻合。故意制造的 NA 报错指向第 2 行 | 排除依赖工作区、误用旧安装和静默补零 |
| `01-basic` | 普通 `R CMD check` 完成，通常为 OK | 检查安装、帮助、示例、测试、教程与手册 |
| `02-strict`、`03-devel` | 同一个 tar.gz 分别运行 `R CMD check --as-cran`。应无 ERROR 和 WARNING，阅读每条 NOTE | 增加投稿相关检查，并找出新版 R 的兼容问题 |
| 图形和复核表 | 报告中的各项由你亲手确认，遇到疑问先记录 | 测试无法代替视觉判断、授权确认或维护者承诺 |

每个检查目录先读 `radarsunburst.Rcheck/00check.log` 末尾，再向上找第一条异常。安装失败看 `00install.out`，测试失败看 `tests/testthat.Rout.fail`，没有完整日志看 `console.log`。构建问题看 `build.log`，新会话问题看 `exercise/install.log`、`smoke.log` 或 `charts.log`。发给 Codex 时可直接说“看 MANUAL_CHECK 最新结果，先解释第一处失败”。

**首次投稿提示要看全文。** 只有单独的 `New submission` 可解释为首次投稿。超时、网址、日期、依赖或其他文字要单独调查。本机记录的是实际安装版本，目录名 release 或 devel 不代表今天最新。请同时查 [本轮跨平台证据](../RELEASE-STATUS.md)。只要源码、帮助、测试、README 或 DESCRIPTION 等包输入变化，就重新构建、固定新哈希并在各环境复查。

## 先看 0.4.0 的对齐图

打开 exercise/aligned.png 和 aligned.html。十项考核按 4、3、2、1 分给四科，角度依次是 0、126、216、270 度。A 的美术分数是 70。输入模板见[新手示例](../docs/QUICKSTART-zh.md)。其余演示保留旧版分组方式作为兼容性检查。

## 复现旧版分组图

打开 RStudio 新会话，把下面第一行路径换成本轮 `exercise/library` 的绝对路径，用正斜杠。安装结果留在独立目录，这个设置只在当前会话生效。详细练习见[中文手册](../docs/GUIDE-zh.md)。

```r
lib <- "E:/desktop/radarsunburst/MANUAL_CHECK/results/本轮文件夹/exercise/library"
stopifnot(dir.exists(lib))
.libPaths(c(lib, .libPaths()))
library(radarsunburst)
library(ggplot2)
find.package("radarsunburst")
d <- radar_sunburst_demo   # 换自己的表可用 read.csv(file.choose(), check.names = FALSE)
m <- c("score_stability", "score_efficiency", "score_innovation")
g <- "series"
h <- c("main_category", "sub_category", "leaf_category")
s <- radar_sunburst_data(d, m, g, h)
s$radar
s$nodes[, c("label", "count", "root_proportion")]
p <- ggplot(d) + geom_radsun(metrics = m, group = g, hierarchy = h) +
  theme_radar_sunburst()
p
radar_sunburst(d, m, g, h)
radar_sunburstly(p)
```

每行一条记录，列名唯一。把 m 改成至少三个可比较、无缺失且有限的数值列，从顶部顺时针排列。g 是一列组名，不能空，同组取均值。h 从内向外列出层级，第一层不能为空，下级空白代表结束，不能跳级。这里传列名字符串，组件自己计算坐标。上面只挑三列练习，报告用五列。

## 去掉环境疑问

- 本机默认使用项目旁 `radarsunburst-checks/runtimes` 的已有 R、包库、Tidy，以及旁边的 TinyTeX 和 RStudio 的 Pandoc，不改变默认 R。需要的工具缺失时会留下失败记录，不会自动安装。日志可能含本机路径，分享前先看一遍。
- 其他 Windows 机器需要 PATH 上的 Rscript、Pandoc、TeX 和 HTML Tidy，预先安装 DESCRIPTION 里的依赖及建议包，以及核验用的 digest。可用环境变量 `RADARSUN_R_DEVEL` 指向开发版 R.exe。GitHub 源码不含候选包，可用 `02_REBUILD.cmd` 练习；复测原包前请核对 [当前记录](../RELEASE-STATUS.md) 的版本与哈希。
- 结果已排除在 Git 和 R 源码包以外。每次新建文件夹，不改以前的验收记录。手动运行 R 命令时，分别在不同空目录执行，避免覆盖同名 .Rcheck。正式制品用当前 release 或 patched 构建，优先使用当前 R-devel 严格检查。无法使用时按政策解释并用当前 release 或 patched 补查。

## 最后再决定是否提交

1. 按[扩展手册](https://cran.r-project.org/doc/manuals/r-release/R-exts.html)、[CRAN 政策](https://cran.r-project.org/web/packages/policies.html)和[投稿清单](https://cran.r-project.org/web/packages/submission_checklist.html)核对包名、维护邮箱、许可、说明、引用、依赖、时间和跨平台结果。首次未发布无需做旧版反向依赖比较。
2. [Win-builder](https://win-builder.r-project.org/) 是可选的 Windows 补查。已有 Windows 结果时可按需要决定。本地通过后，如决定使用，先看构建包内 Maintainer 邮箱，在[上传页](https://win-builder.r-project.org/upload.aspx)选择 R-devel，上传同一份 .tar.gz。收到邮件后及时保存 00check.log 和实际 R 版本，结果通常约 72 小时后删除。不要公开私人下载链接。此操作与 CRAN 投稿分开。
3. 你确认结果并决定投稿后，再看[投稿步骤](../docs/SUBMISSION-zh.md)。不要上传练习包、ZIP 或图形报告。审核期间不重复提交。
