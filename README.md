# radarsunburst

[![R package checks](https://github.com/GourmaryLlis/radarsunburst/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/GourmaryLlis/radarsunburst/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-22665D.svg)](LICENSE)

**Compare several groups on the same categories and see what makes up each category.**
radarsunburst is a ggplot2 extension for tables that combine numeric measurements
with a hierarchy. Each radar line represents a group or measure. Each spoke points
to the middle of its category, and the rings show how records split into smaller
groups. By default, a category with twice as many records gets twice the angle.

## Which support queues fall behind?

![Share of 1,000 support tickets and two service rates by category](man/figures/tickets.png)

**Start at Delivery.** Of 1,000 simulated tickets, 320 concern delivery.
That gives the queue **32% of the semicircle**. Follow its spoke outwards.
Of those 320 tickets, 200 concern delays and 120 concern missing parcels.
Of the 200 delays, 120 are local and 80 are overseas.

Read the two points on that same spoke. **85%** of delivery tickets received
a reply within an hour, yet only **45%** were solved within a day. The largest
queue has the lowest 24-hour resolution rate. Delays alone account for one
in five tickets across all queues.

**Read the shading within Delivery.** Only 8 of 80 overseas delays (10%)
were resolved in a day, compared with 60 of 120 local delays (50%).
Together that gives Delay **68/200 = 34%**. The parent sector uses all
200 tickets, so the larger local group has more influence.

[Run the ticket example](inst/examples/tickets.R) · [See the 1,000 rows](data-raw/tickets.csv) · [Jump to installation](#installation)

## When is this chart useful?

Use it when the question has two parts. **How do groups compare within each
category? How much does that category contribute, and what is inside it?**

| Setting | One row | Radar profiles | Rings from the centre out |
| --- | --- | --- | --- |
| Customer support | Ticket | One-hour reply and 24-hour resolution rates | Category → issue → detail |
| Retail | Store | This year's and last year's sales per store | Region → city → store |
| Ecology | Sampling site | Species richness in spring and autumn | Habitat → area → site |
| Gene enrichment | Displayed hit in a pathway | Subcategory significance and rich factor | Subcategory → pathway → gene |

Branches can end at different depths. Other has no further breakdown.
Billing splits into Payment and Invoice. Only Payment splits again, into
Card and Wallet. The first ring labels shares of all tickets. Outer rings
show counts. Opacity shows the share solved within 24 hours within each block. Each spoke stays centred on its root as the proportions change.

**Choose the denominator deliberately.** With one row per store, arc width
measures the share of stores. It does not measure the share of sales. Use
`radius = "uniform"` to compare equal-width categories or set angles manually.
Keep the same order, angles and limits across charts. Read individual points for
comparisons because polygon area also depends on the order and spacing of axes.

## Installation

```r
# Development version from GitHub
install.packages("remotes")  # once, if needed
remotes::install_github("GourmaryLlis/radarsunburst", ref = "codex/polar-geoms",
                        build_vignettes = TRUE)
```

Building the vignette needs knitr, rmarkdown and Pandoc. For a local source archive
use `install.packages("radarsunburst_0.7.1.tar.gz", repos = NULL, type = "source")`.

## Draw your first chart

```r
library(ggplot2)
library(radarsunburst)
ggplot(radar_tickets, aes(hierarchy = category, metrics = reply)) +
  geom_radsun(orientation = "horizontal") +
  theme_radsun_classic()
```

Each row contributes once. The numeric columns are 100 for a met target
and 0 otherwise, so their means are percentages. Both flags can be true
for one ticket. Their percentages do not need to sum to 100.

```r
base <- ggplot(radar_tickets, aes(
  hierarchy = c(category, issue, detail), metrics = c(reply, solved),
  sunburst_alpha = solved
))
tickets <- base +
  geom_radsun(orientation = "inward", style = "semicircle", radar_radius = 1.65,
              radar_limits = c(0, 100), ticks = seq(0, 100, 25),
              metric_labels = c("Reply in 1 h", "Solved in 24 h")) +
  order_root_manual(c("Delivery", "Account", "Other", "Returns", "Billing")) +
  order_layer1_manual("Account", c("Profile", "Login")) +
  order_layer1_manual("Billing", c("Invoice", "Payment")) +
  order_layer2_manual(c("Delivery", "Delay"), c("Overseas", "Local")) +
  sunburst_alpha_gradient(name = "Solved in 24 h (%)") +
  theme_radsun_standard() +
  labs(title = "Which support queues fall behind?",
       fill = "Primary issue", colour = "Tickets meeting target (%)")
tickets
```

The [full script](inst/examples/tickets.R) computes the labels from the node
table. In a fresh R session, run `example("radarsunburst")` for both examples.

- **hierarchy** lists columns from inside to outside. Use trailing blanks or
  missing values to end branches. Skipping an intermediate level is an error.
- **metrics** supplies one line per finite numeric column. Leave `group` unset
  for this layout. A circle needs three roots and an open profile needs two.
- **stat** changes the summary. Try `"median"`, `"sd"`, `"p90"` or a function.
  Use `NA` to reserve the centre for manual values, or `"echofalse"` for a pure sunburst.

## Petals, bars, lollipops and boxes

![Eight outward layouts for the same simulated monitoring visits](docs/figures/polar.png)

[See the 180 visits](inst/extdata/visits.csv), [run the eight examples](inst/examples/polar.R) or
[inspect the curved petal bases](docs/figures/petals.png).
Each petal shows the mean score for one round in one region. Its base
follows the full outer arc of that cell. The other charts group the same
180 visits by region and station. South and Hill have no station breakdown.

| Layer | Allowed starting positions, all growing outwards |
| --- | --- |
| `geom_flower()` | The outer arc of a sector on any selected ring |
| `geom_polarbar()` | Centre, inner circle or outer rim |
| `geom_polarstackbar()` | Inner circle |
| `geom_polarboxplot()` | Inner circle or outer rim |
| `geom_polarlollipop()` | Outer rim |

The first ring begins at `inner_radius` even with the radar hidden. To
draw a petal at each exposed path end and a bar for each region, read
the installed CSV and map the score separately on each layer.

```r
visits <- read.csv(system.file("extdata", "visits.csv", package = "radarsunburst"),
                   na.strings = c("", "NA"))
regions <- ggplot(visits, aes(hierarchy = c(region, station))) +
  geom_radsun(stat = "echofalse", inner_radius = 1.6) +
  theme_radsun_classic()
regions +
  geom_flower(aes(value = score), ylim = c(0, 100), height = 1.4) +
  flower_manual(path = c("North", "N2"), tip = .65) +
  geom_polarbar(aes(value = score), base_radius = .4, ymin = 0, ymax = 100)
```

For petals on every ring, set `levels = "all", allow_overlap = TRUE`.
Overlap applies to the whole layer. Use `flower_manual()` to change the bend,
tip, stroke, fill or visibility on selected paths.

For polar marks choose a `base_radius` from the positions in the table.
Zero means the centre, a positive value sets the inner circle, `-1` starts
at the rim and `-1.2` leaves a gap of 0.2. Values strictly between -1 and
zero are invalid. Outer layers use a shared circle by default. Set
`align_zero = FALSE` to follow each branch end. A grey dashed line marks
zero when the outer scale includes it and the marks are aligned or raised.
Change it with `zero_line`, `zero_color`, `zero_linewidth`, `zero_linetype`
and `zero_alpha`.

All five layers can use a separate table via `df`. Here the sunburst keeps
all visits. Only late visits determine the lollipops. Stem length gives
the median, point size gives the largest score divided by 25, and a named
list changes the outline at one station.
North/N2 has two late scores, 62 and 75. Its median is 68.5 and its
point size is 75 / 25 = 3.

```r
late <- subset(visits, shift == "Late")
stems <- regions +
  geom_polarlollipop(aes(value = score, size = score / 25), df = late,
                     stat = "median", style_stat = list(size = "max"),
                     point_color = list("North/N2" = "navy"),
                     base_radius = -1.2, ylim = c(0, 100))
stems
radsun_extract(stems, "overlays")[, c("path", "value", "size", "r0", "r1")]
```

By default, numeric values and styles use the mean. Use `stat = "identity"`
for one value per path or stack segment. `aes(stack = shift)` alone counts
visits by shift. For separate columns use `aes(metrics = c(Early, Late))`.
Boxes summarise repeated scores or accept precomputed whiskers, quartiles
and medians. See `?geom_polarboxplot` and the worked vignette for both forms.

## Which pathways contribute to enriched gene sets?

![Five significant KEGG subcategories, ten representative pathways and genes passing an effect-size filter](man/figures/enrichment.png)

The **Immune** and **Development** subcategories have similar rich factors
(8.44% and 8.37%). Their enrichment evidence differs considerably
(−log₁₀ P of 7.40 and 3.12). Compare points **along the same line** because
the two measures have different units.

[Open the scalable KEGG figure](docs/figures/enrichment.svg) · [Download the print PDF](docs/figures/enrichment.pdf)

The five inner sectors are deliberately equal in angle. Each shows the two
pathways with the smallest P values in its subcategory. An asterisk marks
a pathway that independently passed BH correction. The outer ring shows all
hits with |log₂ fold change| ≥ 2. Darker genes have larger absolute changes.
Each inner sector averages the displayed hits beneath it, counting a gene
once per pathway in which it appears. Grey indicates no qualifying hit.
Axon guidance has no hit above that threshold. The filter only affects what
is shown. The profiles use the full tested sets.

[Run the enrichment example](inst/examples/enrichment.R) · [View the plotted rows](data-raw/enrichment.csv) · [Paired differential analysis](data-raw/01-deg.R) · [Enrichment](data-raw/02-enrichment.R) · [Display filter](data-raw/03-select.R)

These are independent calculations from 60 matched pairs in
[GEO GSE19804](https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE19804)
([Lu et al., 2010](https://pubmed.ncbi.nlm.nih.gov/20802022/)) using the
[KEGG PATHWAY](https://www.kegg.jp/kegg/pathway.html) hierarchy.
The package includes a small table of calculated results and abbreviated
labels. See `?radar_enrichment` for the tested universe and
[KEGG terms](https://www.kegg.jp/kegg/legal.html) before accessing the service.

## Choose a style for the same data

| Classic | Standard |
| :---: | :---: |
| ![Original polygon grid](docs/figures/classic.png) | ![Alternating pale circular bands](docs/figures/standard.png) |
| Polygon grid, adjoining rings | Light circular bands, round points |


| Paper | Night | Report |
| :---: | :---: | :---: |
| ![Fine dotted circles and open markers](docs/figures/paper.png) | ![Alternating reference bands, diamonds and horizontal labels](docs/figures/night.png) | ![Polygon grid, square markers and wide category ring](docs/figures/report.png) |
| Fine guides, open markers | Alternating bands, horizontal labels | Wide roots, square markers |

```r
support_plot <- function(preset) {
  # Pair faint blocks with dark text, reversing both for the night theme.
  dark <- preset == "night"
  ink <- if (dark) "white" else "#081829"
  p <- base +
    geom_radsun(orientation = "horizontal", radar_radius = 1.5, radar_limits = c(0, 100),
                label_colour = ink, metric_labels = c("Reply in 1 h", "Solved in 24 h")) +
    sunburst_alpha_gradient(name = "Solved (%)", breaks = c(10, 50, 95)) +
    guides(alpha = guide_legend(override.aes = list(fill = ink))) +
    theme_radar_sunburst(preset = preset) +
    labs(title = "Support targets", fill = "Category", colour = "Rate (%)")
  if (preset == "report") {
    p <- p + sunburst_font_manual(
      path1 = c("Billing", "Payment", "Card"), colour1 = "white",
      path2 = c("Returns", "Exchange"), colour2 = "white",
      path3 = c("Account", "Login"), colour3 = "white",
      path4 = "Other", colour4 = "white")
  }
  p
}
support_plot("standard")
support_plot("night")
```

For an open profile choose `style = "fan"` or `"semicircle"`. Both keep
the line open. Use `polar_grid = "full"` to retain complete reference circles.
The default palette uses [NPG hues](https://nanx.me/ggsci/reference/pal_npg.html)
without requiring ggsci.

## Rotate a fan and orient its text

```r
base + geom_radsun(style = "fan", fandegree = 140, rotation = 35,
                   orientation = "inward", radar_limits = c(0, 100)) +
  theme_radsun_standard()
```

A positive rotation turns the sectors, spokes, grid, tick positions and
profiles clockwise. Negative values turn them counterclockwise. Semicircles
always span 180 degrees. A fan defaults to 120 degrees and accepts openings
strictly between 0 and 360. Use just one of `fandegree` and the older
`fan_angle` argument. The older argument retains its 180-degree limit.

| Orientation | Sector labels |
| --- | --- |
| `"auto"` | Follow the theme and any explicit label angle. |
| `"inward"` | Each bottom edge faces the centre, even on the lower half. |
| `"horizontal"` | All labels stay upright on the page. |

In this gallery, fans and semicircles face the centre. Full circles use horizontal labels.
A manual angle for a specific path takes priority. Tick numbers stay upright.

## Add a visual variable or highlight one branch

```r
ggplot(radar_tickets, aes(hierarchy = c(category, issue), metrics = c(reply, solved),
    sunburst_alpha = solved, sunburst_fil = reply - solved, sunburst_col = reply)) +
  geom_radsun(orientation = "horizontal", radar_limits = c(0, 100), label_colour = "black") +
  sunburst_fill_gradient2(low = "#71B6CC", mid = "white", high = "#EE9D65") +
  sunburst_color_gradient2(low = "navy", mid = "grey85", high = "brown", midpoint = 75) +
  sunburst_alpha_gradientn(c(.1, .55, 1)) + theme_radsun_paper()

tickets + sunburst_color_manual(
  margin = "none", path1 = c("Delivery", "Delay"),
  col1 = "navy", linewidth1 = 1.2, margin1 = c("outer", "start", "end")
)
```

Use any subset of the four edges, `inner`, `outer`, `start` and `end`.
Start and end follow clockwise order. Neighbours may draw shared edges.
See `?sunburst_color_manual` for the numeric codes and global presets.

By default, `sunburst_alpha_gradient()` maps the lowest observed sector value
to 10% opacity and the highest to 100%. For comparisons across plots, give
them the same input range, for example `limits = c(0, 100)` for percentages.
The legend shows data values, not opacity settings.

A numeric sector mapping takes the mean of all non-missing observations under
the path. Discrete fill and border mappings use the most frequent label,
breaking ties in input order. A fill mapping replaces the category palette.
Border colour has a separate scale from radar lines. Each sector has one solid
colour. See `?sunburst_fill_gradient` for all spellings and scale variants.

## Inspect, interact and export

```r
b <- ggplot_build(tickets)
radsun_extract(b, "points")  # scores, axes, colours and coordinates
radsun_extract(b, "nodes")   # paths, counts, proportions and angles
radsun_extract(b, "layers")  # layer roles and indices
ggsave("tickets.png", tickets, width = 11, height = 6, dpi = 300)
if (requireNamespace("plotly", quietly = TRUE)) radar_sunburstly(tickets)
```

Use `radar_sunburstly()` for grouped interactive legends. Swatches use the
trained opacity, fill and border scales. Hide a guide with `guide = "none"`.
Hover for paths and scores. Click a series in the legend to toggle its traces.
Some label angles and legend layouts differ in Plotly. Use a single composite
per plot with fixed coordinates. Faceting and transformed axes are unsupported.

## Documentation

In an R console, run `?radarsunburst` for the illustrated guide,
`example("radarsunburst")` for both examples and
`vignette("radar-sunburst", package = "radarsunburst")` for the longer tutorial.
The [workbook](tools/workbook.R) exercises all exported functions.
The [vignette](vignettes/radar-sunburst.Rmd) also documents the legacy layout
where explicit `group` selects profiles and numeric metrics form the axes.
See [performance and invariants](docs/properties.md) and [technical checks](RELEASE-STATUS.md).

## Credits

Muyao Shen is the author, maintainer and copyright holder. OpenAI Codex assisted
with implementation, teaching examples, documentation and verification.
Package code is available under the [MIT licence](LICENSE). The ticket,
monitoring and project records are fictional. The lung analysis uses the
sources above.
