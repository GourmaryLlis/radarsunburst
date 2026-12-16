# radarsunburst

[![R package checks](https://github.com/diamondten8/radarsunburst/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/diamondten8/radarsunburst/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/license-MIT-22665D.svg)](LICENSE)

**Compare several groups on the same categories and see what makes up each category.**
radarsunburst is a ggplot2 extension for tables that combine numeric measurements
with a hierarchy. Each radar line represents a group or measure. Each spoke points
to the middle of its category, and the rings show how records split into smaller
groups. By default, a category with twice as many records gets twice the angle.

## Which class did better, and on what kinds of tasks?

![A semicircle comparing Class A and Class B across six subjects, with topics and individual tasks in the outer rings](man/figures/school.png)

**Start at Sport.** Class B scored 90 on average and Class A scored 56. Follow
that spoke outwards. Sport accounts for 3 of 18 tasks, so it gets 30° of the
semicircle. Two tasks were ball sports and one was a sprint. The result and
the mix of tasks are visible in the same place. In Art, the lead reverses
(88 versus 66).

[Run the school example](inst/examples/school.R) · [See the 18 input rows](data-raw/school.csv) · [Jump to installation](#installation)

## When is this chart useful?

Use it when the question has two parts. **How do groups compare within each
category? How much does that category contribute, and what is inside it?**

| Setting | One row | Radar profiles | Rings from the centre out |
| --- | --- | --- | --- |
| Education | Assessment task | Mean scores for two classes | Subject → topic → task |
| Customer support | Support ticket | First reply time and resolution time in hours | Product → issue → cause |
| Retail | Store | This year's and last year's sales per store | Region → city → store |
| Ecology | Sampling site | Species richness in spring and autumn | Habitat → area → site |
| Gene enrichment | Displayed hit in a pathway | Subcategory significance and rich factor | Subcategory → pathway → gene |

Branches can end at different depths. In the school example, Service has no
subgroups, Reading has topics, and Art has both topics and tasks. A missing
outer ring means the branch stops there. Spokes stay aligned when widths change,
so readers can follow a value to its underlying records without matching labels
across separate charts.

**Choose the denominator deliberately.** With one row per store, arc width
measures the share of stores. It does not measure the share of sales. Use
`radius = "uniform"` to compare equal-width categories or set angles manually.
Keep the same order, angles and limits across charts. Read individual points for
comparisons because polygon area also depends on the order and spacing of axes.

## Installation

```r
# Development version from GitHub
install.packages("remotes")  # once, if needed
remotes::install_github("diamondten8/radarsunburst", build_vignettes = TRUE)
```

Building the vignette needs knitr, rmarkdown and Pandoc. For a local source archive
use `install.packages("radarsunburst_0.5.0.tar.gz", repos = NULL, type = "source")`.

## Draw your first chart

```r
library(radarsunburst)
radar_sunburst(radar_school, "A", hierarchy = "subject")
```

For multiple groups, put one numeric column per group in a wide data frame.
By default the package computes the mean of each column within each root.
Here are the first few rows of the school example.

| subject | topic | item | A | B |
| --- | --- | --- | ---: | ---: |
| Art | Drawing | Sketch | 88 | 66 |
| Art | Drawing | Wash | 92 | 72 |
| Art | Craft | Paper | 82 | 56 |
| Art | Craft | Clay | 90 | 70 |

```r
library(ggplot2)
base <- ggplot(radar_school, aes(
  hierarchy = c(subject, topic, item), metrics = c(A, B), stat = "mean"
))
school <- base +
  geom_radsun(style = "semicircle", radar_radius = 1.65,
              radar_limits = c(0, 100), ticks = seq(0, 100, 25),
              metric_labels = c("Class A", "Class B")) +
  theme_radsun_paper(base_size = 12) +
  labs(title = "Where do the two classes differ?",
       fill = "Subject", colour = "Mean score")
school
```

- **hierarchy** lists columns from inside to outside. Use trailing blanks or
  missing values to end branches. Skipping an intermediate level is an error.
- **metrics** supplies one line per finite numeric column. Leave `group` unset
  for this layout. A circle needs three roots and an open profile needs two.
- **stat** changes the summary. Try `"median"`, `"sd"`, `"p90"` or a function.
  Use `NA` to reserve the centre for manual values, or `"echofalse"` for a pure sunburst.

## Which pathways contribute to enriched gene sets?

![Five significant KEGG subcategories, ten representative pathways and genes passing an effect-size filter](man/figures/enrichment.png)

The **Immune** and **Development** subcategories have similar rich factors
(8.44% and 8.37%). Their enrichment evidence differs considerably
(−log₁₀ P of 7.40 and 3.12). Compare points **along the same line** because
the two measures have different units.

The five inner sectors are deliberately equal in angle. Each shows the two
pathways with the smallest P values in its subcategory. An asterisk marks
a pathway that independently passed BH correction. Opacity encodes pathway
rich factor. The outer ring shows all hits with |log₂ fold change| ≥ 2.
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

| Paper | Night | Report |
| :---: | :---: | :---: |
| ![Fine dotted circles and open markers](docs/figures/paper.png) | ![Alternating reference bands, diamonds and radial labels](docs/figures/night.png) | ![Polygon grid, square markers and wide category ring](docs/figures/report.png) |
| Fine guides, open markers | Alternating bands, radial labels | Wide roots, square markers |

```r
p <- base + geom_radsun(radar_radius = 1.5, radar_limits = c(0, 100),
                        metric_labels = c("Class A", "Class B")) +
  labs(title = "Class performance", fill = "Subject", colour = "Score")
p + theme_radsun_paper()
p + theme_radsun_night()
p + theme_radsun_report()
```

For an open profile choose `style = "fan"` or `"semicircle"`. Both keep
the line open. Use `polar_grid = "full"` to retain complete reference circles.
The default palette uses [NPG hues](https://nanx.me/ggsci/reference/pal_npg.html)
without requiring ggsci.

## Add a visual variable or highlight one branch

```r
ggplot(radar_school, aes(hierarchy = c(subject, topic), metrics = c(A, B),
    sunburst_alpha = A, sunburst_fil = A - B, sunburst_col = B)) +
  geom_radsun(radar_limits = c(0, 100), label_colour = "black") +
  sunburst_fill_gradient2(low = "#71B6CC", mid = "white", high = "#EE9D65") +
  sunburst_color_gradient(low = "#8B99A3", high = "#25394F") +
  sunburst_alpha_gradientn(c(.6, .75, 1)) + theme_radsun_paper()

p + order_root_manual(c("Art", "Music")) +
  radius_layer_manual("Art", c(Drawing = 2, Craft = 1), unit = "radius") +
  sunburst_fill_manual(path = c("Art", "Craft"), fil = "#396871") +
  sunburst_text_manual(path = "Art", face = "italic")
```

A numeric sector mapping takes the mean of all non-missing observations under
the path. Discrete fill and border mappings use the most frequent label,
breaking ties in input order. A fill mapping replaces the category palette.
Border colour has a separate scale from radar lines. Each sector has one solid
colour. See `?sunburst_fill_gradient` for all spellings and scale variants.

## Inspect, interact and export

```r
b <- ggplot_build(school)
radsun_extract(b, "points")  # scores, axes, colours and coordinates
radsun_extract(b, "nodes")   # paths, counts, proportions and angles
radsun_extract(b, "layers")  # layer roles and indices
ggsave("school.png", school, width = 11, height = 6, dpi = 300)
if (requireNamespace("plotly", quietly = TRUE)) radar_sunburstly(school)
```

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
Package code is available under the [MIT licence](LICENSE). The assessment
and project records are fictional. The lung analysis uses the sources above.
