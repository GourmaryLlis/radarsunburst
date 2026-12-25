#' radarsunburst: read a hierarchy and compare its root categories
#'
#' Start with [radar_sunburst()] for a finished plot, or combine
#' [geom_radsun()] with ggplot2. In the R console, use
#' `?radarsunburst` for this page and
#' `vignette("radar-sunburst", package = "radarsunburst")` for the worked tutorial.
#' Run `example("radarsunburst")` to draw both figures.
#'
#' @section One row is one record:
#' Supply a data frame. In `aes()`, list the columns of `hierarchy` from the
#' inside out. A blank child ends a branch. Order is never inferred.
#' Each numeric column of `metrics` becomes a separate profile. By default
#' the arithmetic mean is computed for each root, and counts determine angles.
#' A spoke always bisects its root. Use common limits and angles for comparison.
#' Polygon area depends on axis order and is not an overall score.
#' Leave group unset unless using legacy group-by-metric means.
#'
#' @section Example 1. Customer support:
#' \if{html}{\figure{tickets.png}{options: width="760" style="max-width:100%;height:auto" alt="Support volume and target rates"}}
#'
#' [radar_tickets] has one row per ticket. Delivery accounts for 320 of
#' 1,000 tickets (32 percent). Of those, 200 concern delays, including 120
#' local deliveries. The same spoke shows that 85 percent received a reply
#' in one hour but only 45 percent were solved within a day. Opacity shows
#' this rate separately for each sector. For delays it is 34 percent overall,
#' 10 percent overseas and 50 percent locally. Shorter paths
#' stop at their last recorded level. The two profiles stay open.
#'
#' @section Example 2. Differential expression:
#' \if{html}{\figure{enrichment.png}{options: width="760" style="max-width:100%;height:auto" alt="Five enriched subcategories with representative pathways"}}
#'
#' [radar_enrichment] uses paired GEO lung samples. Compare like-coloured
#' points across systems. The two profiles have different units.
#' Opacity shows absolute log2 fold change per gene. The inner rings use
#' the mean across displayed hits, counting repeated hits in each pathway.
#' Grey means no qualifying hit. Only five subcategories passed BH adjustment.
#' Stars denote pathways
#' independently passing that test. The gap beyond Axon guidance means
#' no hit reached the stricter display threshold. See the dataset help
#' for sampling, filtering and sources. Both scripts are installed under
#' `system.file("examples", package = "radarsunburst")`.
#'
#' @section Turn a chart or change the text direction:
#' Use `style = "fan", fandegree = 140, rotation = 35` for a 140-degree
#' opening tilted 35 degrees clockwise. Negative angles rotate the other way.
#' With `orientation = "inward"` the bottom of every sector label faces the
#' centre. Choose "horizontal" for page-aligned text or "auto" for the theme.
#' The standard HTML guides appear in [radar_sunburstly()] as labelled
#' swatches with the same breaks and labels.
#'
#' @section Function guide:
#' * [radar_sunburst_data()] computes statistics, paths, counts and angles
#'   without drawing. [radsun_extract()] reads summaries, nodes, points and
#'   generated layer indices from a plot or ggplot_build() result.
#' * [scale_radar_manual()] replaces scores by root name.
#'   [algorithm_radar_manual()] computes them from a function.
#'   Use stat = NA to start empty or "echofalse" for pure sectors.
#' * Use `inner_radius` to set the first ring boundary, with or without a
#'   radar. Set `ylim` or individual `ymin` and `ymax` on each layer.
#' * [geom_flower()] draws petals from the outer arcs of selected sectors.
#'   Use `levels = "all", allow_overlap = TRUE` to include arcs covered by
#'   child sectors. Overlap applies to the whole layer. [flower_manual()]
#'   changes shape, paint and visibility by complete path.
#'   [scale_flower_manual()] and [algorithm_flower_manual()] set their values.
#' * [geom_polarbar()] starts at the centre, an inner circle or the outer rim.
#'   [geom_polarstackbar()] starts on an inner circle, [geom_polarlollipop()]
#'   on the rim and [geom_polarboxplot()] on either. All grow outwards.
#'   Set `base_radius` to zero for the centre, a positive radius for an
#'   inner circle, -1 for the rim or -1.2 for a gap of 0.2. Outer layers
#'   share a zero circle unless `align_zero = FALSE`. A grey dashed line
#'   marks zero on aligned or raised scales that include zero.
#' * All five layers can use the original rows or their own `df` matched
#'   by hierarchy. Map `value` for repeated measurements, `stack` for groups,
#'   or `metrics` in `aes()` for stacks stored in separate columns.
#'   Use `stat` for values and `style_stat` for mapped styles.
#'   Inspect `radsun_extract(p, "overlays")`. Run the eight CSV examples
#'   in `system.file("examples", "polar.R", package = "radarsunburst")`.
#' * [radius_root_manual()] sets angles. [order_root_manual()] orders roots.
#'   Use [radius_layer1_manual()] and [order_layer1_manual()] for children,
#'   [radius_layer2_manual()] and [order_layer2_manual()] for grandchildren,
#'   [radius_layer_manual()] and [order_layer_manual()] at any path depth.
#' * [sunburst_color_manual()] controls edges and margins.
#'   [sunburst_fill_manual()] paints individual sectors.
#'   [sunburst_text_manual()] changes labels, type and position.
#'   [sunburst_label_manual()], [sunburst_size_manual()] and
#'   [sunburst_font_manual()] accept the same text arguments.
#' * [sunburst_alpha_gradient()], [sunburst_fill_gradient()] and
#'   [sunburst_color_gradient()] map numeric node averages. Append 2 for
#'   diverging scales or n for multiple stops. fil means fill. col and
#'   colour mean color. All forms are listed on the linked scale page.
#' * [theme_radar_sunburst()] sets the default style. [theme_radsun_classic()]
#'   selects it explicitly. [theme_radsun_standard()] adds pale circular bands.
#'   [theme_radsun_paper()]
#'   uses light dotted guides, [theme_radsun_night()] adds alternating bands
#'   and [theme_radsun_report()] prioritises first-level comparisons.
#' * [radar_sunburstly()] creates an optional interactive Plotly widget.
#'   Use ggplot2::ggsave() to save a static chart.
#' @example inst/examples/tickets.R
#' @example inst/examples/enrichment.R
#' @aliases radarsunburst
"_PACKAGE"
