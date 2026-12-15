# radarsunburst

**Development version 0.4.0.** Compare numeric series against the same
categories that make up a counted sunburst. Each first-ring sector is a
radar axis. The axis points at the arc midpoint, even with unequal counts.

## Switch themes on the same plot

```r
library(ggplot2)
library(radarsunburst)
d <- data.frame(subject = rep(LETTERS[1:5], 2), topic = rep(c("I", "II"), each = 5),
                A = c(70, 50, 90, 60, 75, 80, 55, 85, 72, 90),
                B = c(40, 75, 82, 90, 60, 50, 82, 60, 82, 70))
base <- ggplot(d, aes(metrics = c(A, B), hierarchy = c(subject, topic)))
p <- base + geom_radsun(radar_limits = c(0, 100)) +
  labs(colour = "Class", fill = "Subject")
p + theme_radsun_paper()
p + theme_radsun_night()
p + theme_radsun_report() + theme(legend.position = "right")
base + geom_radsun(style = "semicircle", radar_limits = c(0, 100)) +
  theme_radsun_paper()
base + geom_radsun(style = "fan", polar_grid = "full") + theme_radsun_night()
```

Presets control sector shades, gap, labels, radar lines, points, fills,
grid and legend styling. Explicit geom arguments, manual path overrides and
replacement scales take precedence. Open plots draw concentric arcs to both
boundaries. Set `polar_grid = "full"` to show the full reference circles
without closing the data line. The classic preset preserves the original
polygon grid for circular plots.

## A ten-item assessment

A row is one assessment item. The first ring shows how many items assess
each subject. The next ring breaks subjects down by topic. The central lines
show how cohorts A and B performed within each subject.

```r
library(ggplot2)
library(radarsunburst)

items <- data.frame(
  subject = rep(c("Art", "PE", "Music", "Science"), c(4, 3, 2, 1)),
  topic = c("Draw", "Draw", "Craft", "Craft", "Track", "Track",
            "Ball", "Voice", "Piano", "Lab"),
  A = c(90, 90, 70, 30, 50, 60, 55, 85, 95, 65),
  B = c(60, 60, 50, 50, 80, 95, 95, 60, 70, 85)
)
p <- ggplot(items, aes(metrics = c(A, B),
                       hierarchy = c(subject, topic), stat = "mean")) +
  geom_radsun(label_format = "global", radar_limits = c(0, 100),
              metric_colors = c(A = "#C2410C", B = "#155AC0"),
              fill_alpha = 0.12) +
  theme_radar_sunburst()
p
s <- attr(p, "radar_sunburst_summary")
s$angles * 180 / pi  # 0, 126, 216, 270 clockwise from the top
s$radar               # A: 70, 55, 90, 65. B: 55, 90, 65, 85.
```

- `hierarchy` names the levels from inside to outside. Use at least three
  observed top-level categories. The first ring begins at `radar_radius`.
  Blank trailing levels end a branch. Skipped levels are errors.
- `metrics` names one or more numeric columns. Each gets one line and fill.
  Each row counts once. Series order follows the supplied column names.
- `stat` applies to each root and series. Choose `"mean"` (default),
  `"median"`, `"mode"` (ties use first occurrence), `"min"`, `"max"`,
  `"first"`, `"last"` (input order), a function returning one finite
  number, or see `?radar_sunburst_data` for measures of spread and quantiles.
- Put the same aes() in geom_radsun() for a local mapping. Explicit arguments
  and local aes() override plot mappings. Use one local source per key.
  The generated layers have their own calculated coordinates.
- Non-finite or nonnumeric observations are rejected before aggregation.
  Manual mode reads scores only from the manual table. Automatic limits use
  displayed statistics. For comparable charts supply fixed limits and check
  the angles, since changing counts can change polygon area.
- For 0.2.0 background only, inspect [the Chinese guide](docs/GUIDE-zh.md) and
  [illustrated PDF](docs/radarsunburst-guide-zh.pdf).

```r
rubric <- data.frame(subject = c("PE", "Science", "Music", "Art"),
                     A = c(60, 65, 85, 78), B = c(88, 85, 70, 58))
ggplot(items) +
  geom_radsun(aes(metrics = c(A, B), hierarchy = c(subject, topic),
                  stat = NA), radar_limits = c(0, 100)) +
  scale_radar_manual(rubric) +
  theme_radar_sunburst()
radar_sunburst_data(items, "A", hierarchy = "subject", stat = "median")$radar
```

## Change geometry independently of scores

```r
q <- p + order_root_manual(c("Art", "Music")) +
  radius_root_manual(c(Art = 110)) +
  radius_layer_manual("Art", c(Draw = 2, Craft = 1), unit = "radius") +
  sunburst_fill_manual(path = c("Art", "Craft"), fil = "#396871") +
  sunburst_text_manual(path = "Art", label = "Art", face = "italic") +
  algorithm_radar_manual(function(x) median(x))
b <- ggplot_build(q)
radsun_extract(b, "layers")
radsun_extract(b, "nodes")
radsun_extract(b, "points")
```

- `radius = "uniform"` gives equal root angles. Counts and percentages stay
  unchanged. Use any depth of parent path in `order_layer_manual()` or
  `radius_layer_manual()`. Absolute degrees must fit the current parent.
- `stat = NA` leaves room for a later override. `stat = "echofalse"` starts
  sectors at zero and ignores both score overrides. A plot is constructed
  before additions, so start with NA when the original statistic is undefined.
- `style = "semicircle"` or `"fan"` gives open profiles without polygon fills.
  Adjust `fan_angle`, `radar_gap`, `blocks_colors`, `metric_fill` and
  `theme_radar_sunburst(preset = "paper")` independently.
- Discrete ggplot2 fill scales target roots. Discrete colour scales target
  radar series. Per-path overrides stay fixed. For interactive text try
  `radar_sunburstly(p, text = function(x) sub("Count:", "Items:", x))`.

## Install a built source package

Run in R after building the package (replace the filename with its actual path):

```r
install.packages("radarsunburst_0.4.0.tar.gz", repos = NULL, type = "source")
```

Installation of development tools and optional dependencies is a separate user
action. The package never installs software, changes the working directory or
writes a file simply because a chart is created.

## Legacy grouped layout (version 0.1)

**The rest of the grouped examples use an explicit group argument.**
Keep that argument to reproduce the original independent axes and group
means. Omit it for the aligned layout above. In particular, a separate
metric ring belongs only to the legacy layout.

Use a wide data frame: one counted record per row, at least three numeric metric
columns, one radar-group column and one or more ordered hierarchy columns.
`metrics = c("a", "b", "c")` selects the radar axes in clockwise order from the
top. `group = "team"` selects the radar profiles. `hierarchy = c("type", "subtype")`
selects the inner-to-outer category levels. These are column-name strings, not
`aes(x, y)` mappings. Metric values must be finite and nonmissing; group and root
identifiers must be nonblank. Blank lower levels end a branch. Column names must
be unique. Numeric metrics should have comparable units; no axis standardisation
is performed.

### Draw a grouped chart with geom_radsun()

```r
library(radarsunburst)
library(ggplot2)
data(radar_sunburst_demo)

metrics <- c("score_stability", "score_efficiency", "score_innovation",
             "score_quality", "score_collaboration")
hierarchy <- c("main_category", "sub_category", "leaf_category")

p <- ggplot(radar_sunburst_demo) +
  geom_radsun(
    metrics = metrics, group = "series", hierarchy = hierarchy,
    metric_labels = c("Stability", "Efficiency", "Innovation", "Quality",
                      "Collaboration"), label_format = "root"
  ) +
  theme_radar_sunburst()
p
p + ggplot2::theme_minimal() + ggplot2::labs(title = "Fictional projects")
```

For a one-call chart with the default theme, the original interface remains:

```r
quick <- radar_sunburst(radar_sunburst_demo, metrics, "series", hierarchy)
# Or supply data directly on the component:
explicit <- ggplot() +
  geom_radsun(data = radar_sunburst_demo, metrics = metrics,
              group = "series", hierarchy = hierarchy) +
  theme_radar_sunburst()
```

Both interfaces use the same calculations and standard ggplot2 geometry.
`geom_radsun()` adds multiple layers, fill/colour/size scales and fixed coordinates.
It preserves parent data, existing layers, titles and themes, and adds no theme.
Its generated layers do not inherit parent `aes()` mappings: there is no shared
raw-data x/y axis between the radar and hierarchy. It accepts a data frame in
`data`, or inherits the parent ggplot's data when `data = NULL`. One composite per
plot is supported; faceting and transformed axes are outside this interface's
scope. Add replacement colour scales after the component and retain fixed linear
coordinates. Annotations use the generated Cartesian coordinates.

For your own table, change the column-name strings. Each row counts once in the
sunburst, including repeated rows. There is no automatic deduplication or
weighting. Numeric cells supply the radar values: a single row per group passes
through unchanged; multiple rows are averaged. Missing/non-finite metrics are
errors. Blank lower hierarchy cells end a branch; skipped levels are errors.

`label_format = "none"` shows names and counts. Other choices are `"parent"` (direct
parent; the roots use the whole table), `"root"` (top-level category) and
`"global"` (whole table). The percentages never change the sector angles.

The default common radar limits include the raw input minimum and maximum,
plus 5% of their span on either side. Override with `radar_limits = c(0, 100)`
when a fixed comparison scale is appropriate. The centre is the lower bound,
not necessarily zero. The package does not independently standardise axes or
make different units scientifically comparable.

### Inspect, style and export a grouped chart

```r
s <- radar_sunburst_data(radar_sunburst_demo, metrics, "series", hierarchy)
s$radar
s$nodes[, c("label", "count", "parent_proportion", "root_proportion",
             "global_proportion")]

# Explicit, user-chosen output filename:
ggplot2::ggsave("my-chart.png", p, width = 12, height = 8, dpi = 300)
ggplot2::ggsave("my-chart.svg", p, width = 12, height = 8,
                device = grDevices::svg)
```

Standard ggplot themes control titles, legends and backgrounds. Fill scales
control root categories; colour scales control radar groups, including their
translucent fill. Metric-ring colours and geometry text have separate function
arguments. Keep the fixed coordinate ratio so circles remain circular. Font
availability and export size affect label fit; inspect dense charts after export.
The grey metric ring is omitted entirely by default (`metric_ring = NULL`).
Metric names remain present in radar hover information. To add a labelled ring,
set `metric_ring = c(1.06, 1.55)` and `show_metric_labels = TRUE`.

```r
if (requireNamespace("plotly", quietly = TRUE) &&
    requireNamespace("htmlwidgets", quietly = TRUE)) {
  w <- radar_sunburstly(p)
  w
  # Direct conversion also works:
  plotly::ggplotly(p, tooltip = "text")
  # Save explicitly; selfcontained = FALSE does not require Pandoc.
  htmlwidgets::saveWidget(w, "my-chart.html", selfcontained = FALSE)
}
```

The configured widget shows counts, denominators and means on hover, supports
zoom, and toggles all traces of a radar group together. Category legends are
explanatory; they do not filter records. Small hidden labels remain available
on hover. Branch drill-down is not provided. Horizontal geometry text is the
conversion default; nonzero rotations and some third-party theme elements can
render differently in Plotly. The widget's categorical legend is unified by
Plotly rather than laid out as two separate static guides.

## Documentation and development

See `vignette("radar-sunburst", package = "radarsunburst")` for a complete
workflow, and `docs/QUICKSTART-zh.md` in the source checkout for Chinese guidance.
Use `?geom_radsun` for the layer controls, `?radius_root_manual` for paths,
`?sunburst_color_manual` for per-node styling and `?radsun_extract` for
built plots. The illustrated 0.2.0 PDF predates the new manual API.

Original prototype files are preserved on disk and excluded from the source
tarball. `README-original.md` describes that prototype. New package code lives
in `R/`; the old R Markdown document is no longer the package's code source.

For a Windows walkthrough, open [MANUAL_CHECK](MANUAL_CHECK/README.md).
Developer commands and release evidence are recorded in `RELEASE-STATUS.md`.
Tests cover numerical contracts, variable hierarchy depth, themes and widget
structure. Browser checks are also needed for actual interaction. A passing
local test suite does not by itself establish CRAN readiness.

## Authorship and AI assistance

Muyao Shen is the sole author, maintainer and designated copyright holder.
OpenAI Codex assisted with design, implementation, demonstration-data generation,
documentation and automated verification. AI assistance is acknowledged as a
tool contribution, not listed as a human author. The maintainer remains responsible
for reviewing the work, approving the final figures and responding to CRAN.
Automated checks and agent visual inspection are recorded separately; they do
not assert that the maintainer has personally reviewed every line or result.

The demonstration records are fictional. No reference image, third-party source
code, credentials, original generated report, or development cache is bundled.
Package source and demonstration data are distributed under the MIT licence.
