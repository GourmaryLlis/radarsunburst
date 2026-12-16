# Validation and diagnostic guide

## 0.7.1 checks

- Both case studies reach alpha 0.1 and 1 in the built sectors and Plotly
  polygons. The legends show resolution percentages and absolute log2 fold changes. Each example
  trains its own scale, so compare opacity within a chart.
- The [gradient tests](../tests/testthat/test-gradients.R) cover the default
  endpoints, the diverging midpoint, manual overrides and within-branch variation. All 1,232
  expectations passed. The cross-check verified 405 combinations.

## 0.7.0 checks

- The [rotation and guide tests](../tests/testthat/test-guides-rotation.R)
  verify transformed points, open endpoints, bounding boxes, labels and
  independent opacity, fill, border and radar guides. The testthat run
  passed 1,217 expectations with zero skips, warnings or failures.
- [Cross-check](../tools/cross-check.R) checks four mapped channels across
  405 combinations of styles, themes and gradient types. Legends for two
  aesthetics can share a key when ggplot2 merges identical guides.
- [Compare the three orientations](figures/orientation.png) using
  [the example script](../tools/orientation.R). The comparison fixes
  the fan at 165 degrees, turns it 35 degrees and uses equal root shares.
- [Installed help search](figures/help-search.png) shows all 15 Rd topics
  and the vignette with R 4.4.3. The exact style and ordering depend on the
  help viewer. Run `?radarsunburst` to see the illustrated package page.
- Static and interactive legends were checked on the support and enrichment
  examples. Plotly legends use sampled swatches for continuous sector colours
  and opacity. Series clicks toggle the associated radar traces. Plotly may
  reposition horizontal legends and render fonts differently.
- The [print PDF](figures/enrichment.pdf) and [SVG](figures/enrichment.svg)
  use the same enrichment plot as the help page. Source data and thresholds
  are unchanged. Static files from the installed package reproduced both
  shipped PNG files byte for byte.

## 0.6.0 baseline

A usable chart needs a valid table and a meaningful unit of observation.
The package checks the table. The analyst chooses the denominator. For the
ticket example an ID identifies one ticket, and each ID has one primary issue.
Repeating a row changes the share even when its ID stays the same.

| Check | What to look for | How to resolve it |
| --- | --- | --- |
| Table and columns | Empty input, duplicated names, missing variables or a matrix column | Inspect `str(d)` and `names(d)`. Supply a nonempty data frame with distinct column names. |
| Paths | Missing root, skipped level, wrong parent, unknown child, terminal branch | Read the row numbers and compare the original hierarchy columns. Trailing blanks end the branch. A label override leaves the path unchanged. |
| Radar values | Character data, NA, NaN, Inf, invalid statistic, undefined result | Inspect the given column and rows. Decide on a missing-data policy before plotting. A custom statistic must return one finite number per axis and series. |
| Angles and order | Unknown or repeated siblings, nonpositive weights, no space left, angles that round to zero | Use the original names within one parent. Supply relative weights or actual degrees inside that parent. |
| Geometry | Invalid style, root count, dimensions, limits, radii, ticks or text settings | Spell out option names. Supply single values for scalar settings. Include all plotted values in the radar limits. |
| Gradients | Unknown colour, invalid opacity, non-finite centre, duplicate stops or aliases | Set low, mid and high to colours and midpoint to a number. Use just one of colors and colours. |
| Borders | Repeated sides, invalid code, contradictory manual arguments | Start with no outlines and add sides to a single path. Adjacent polygons can draw shared edges. |
| Interaction | Missing Plotly or htmlwidgets, callback length mismatch | Check optional packages. Return a character vector of the input length when changing hover text. |

### Two failures to reproduce

```r
library(radarsunburst)
bad <- radar_tickets
bad$reply[2] <- NA
try(radar_sunburst(bad, "reply", hierarchy = "category"))
# Metric `reply` in `data` has missing or non-finite values at rows: 2.
bad <- radar_tickets
bad$issue[3] <- NA
try(radar_sunburst(bad, "reply", hierarchy = c("category", "issue", "detail")))
# Hierarchy skips a level between `issue` and `detail` at rows: 3.
```

Rows are 1-based positions within the supplied table. Long lists of bad
rows show the first eight. Fix the first reported problem, then check again.

### Evidence

- R 4.4.3, ggplot2 4.0.2 on Windows. The local testthat run passed 1,098
  expectations with zero failures, errors, warnings or skips. covr 3.6.5
  reported 100% source line coverage for the test suite. Missing optional
  packages were simulated in a local copy of the wrapper.
- [Screening tests](../tests/testthat/test-screening.R) compare mapped colours
  with ggplot2 for default, custom and transformed diverging scales.
  [Geometry tests](../tests/testthat/test-edges.R) reconstruct borders from
  built Cartesian coordinates for all 16 subsets and check the extra internal
  preset separately. Tests also reconstruct the ticket proportions and rates.
- [Cross-check](../tools/cross-check.R) builds all 405 combinations of three
  scale types on each of three channels, three styles and five themes.
  It examines the resulting data and checks that radar values are unchanged.
- See [release evidence](../RELEASE-STATUS.md) for installed help, optional
  interaction and source archive checks. To repeat the suite, run
  `testthat::test_local()`, `covr::package_coverage(type = "tests")` and,
  after installation, `source("tools/cross-check.R")`.

### Limits

Line coverage cannot establish all possible paths through a program.
Syntactically valid but reversed hierarchies, repeated observations, units
and the meaning of arbitrary user functions require human review. Device
fonts can change label fit. A scale with explicit limits can turn out-of-range
values into missing colours. The same point can lie at a different radius
if limits change. Keep the limits fixed across comparisons.
