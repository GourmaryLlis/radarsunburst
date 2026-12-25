# radarsunburst (development version)

* Set the first ring and inner plot size with `inner_radius`, including
  when the radar is hidden. Use `ylim` or individual `ymin` and `ymax`.
* Add `geom_flower()` with a curved base on each exposed sector arc.
  Choose rings with `levels` and allow petals to cover child sectors with
  the layer-wide `allow_overlap` switch. Set shape, colour and statistics by path.
* Draw bars from the centre, an inner circle or the outer rim. Draw stacks
  from an inner circle, lollipops from the rim and boxplots from either.
  Use `base_radius = 0` for the centre, a positive radius for the inner circle,
  `-1` for the rim or `-1.2` for a gap of 0.2. Outer layers share a scale
  by default. Use `align_zero = FALSE` to follow branch ends. A customisable
  grey dashed line marks zero on aligned or raised outer scales that include it.
* Supply `df` to any of the five layers to match a separate table by path.
  Map repeated observations with `aes(value = ...)`. Numeric summaries
  default to the mean. Stacks accept groups or `aes(metrics = c(...))`.
  Boxes accept raw observations or five summaries with `stat = "identity"`.
* Set styles with lists or `aes()`. Use `style_stat` to summarise point size,
  colour or other styles independently of the values. Inspect results with
  `radsun_extract(p, "overlays")`. See the eight examples in `examples/polar.R`
  and their input data in `extdata/visits.csv`.

# radarsunburst 0.7.1

* Use inward labels on open gallery charts and horizontal labels on full circles.
* Expand the default sector opacity range to 0.1 through 1. The diverging
  opacity scale uses 0.55 at the midpoint. The two gallery examples use
  their observed node ranges. Explicit stops and limits remain available.
* Simulate outcomes per ticket subtype, centre the short branch and place
  narrow details at both ends. Gene shading now shows absolute log2 fold
  change and its mean over displayed hits. Grey marks an empty pathway.

# radarsunburst 0.7.0

* Rotate the layout clockwise with rotation, choose an open fan span with
  fandegree, and set sector orientation to auto, inward or horizontal.
* Register border aesthetics on generated layers for both continuous and
  discrete ggplot2 guides. Preserve each visible guide's labels and breaks
  on conversion with radar_sunburstly(), including opacity swatches.
* Update both examples, add opacity legends and redraw the KEGG figure
  with larger type. Rotated labels use Plotly annotations.

# radarsunburst 0.6.0

* Replace the lead example with 1,000 simulated support tickets. Each
  ticket belongs to a single primary category and carries two target flags.
  radar_school remains available to existing users.
* Expose low, mid, high and midpoint on diverging border and fill scales.
* Support every subset of inner, outer, start and end edges. Preserve
  numeric codes 0 through 6 and the depth-dependent internal preset.
* Add theme_radsun_standard() and theme_radsun_classic(). The original
  theme_radar_sunburst() entry point remains available.
* Report invalid paths, aliases, colours, dimensions and callback contexts
  earlier. Spell out enumerated options fully. Partial matches and empty
  manual orders are rejected. Numeric NaN identifiers now count as missing.

# radarsunburst 0.5.0

* Map sector alpha, fill and borders independently. New gradient, gradient2
  and gradientn scales accept short spellings and British colour aliases.
* Change layout, guides, markers, ring widths and label orientation with
  chart-aware themes. The classic palette now uses NPG hues.
* Aggregate by level and compute vertices and label bounds in batches.
  Reject unrepresentably narrow sectors instead of drawing zero-width arcs.
* Open ?radarsunburst for two illustrated, offline English examples.
  The original demo keeps its schema and numbers, with English metadata.

# radarsunburst 0.4.0

* Add reusable paper, night and report ggplot2 themes for all chart layers.
* Keep the two discrete legends and accept custom titles through labs().
* Complete open polar grids with concentric arcs and radial boundaries.
  Set polar_grid = "full" to show entire reference circles.

# radarsunburst 0.3.0

* Add open profiles, empty centres, pure sunbursts and explicit angular rules.
* Add dispersion, percentile and custom statistics. Replace stat = "manual"
  with scale_radar_manual() and algorithm_radar_manual().
* Separate label formatting, discrete fills, borders and per-node typography.
* Add theme presets, hover formatting and radsun_extract() for ggplot_build().

# radarsunburst 0.2.0

* Omit `group` for one series per metric column and one axis per root sector.
  Axes, grid and vertices follow the midpoints of counted arcs. The root
  ring touches the radar. Specify at least three observed roots.
* Map `metrics`, `hierarchy` and `stat` with plot or component `aes()`.
  Explicit column-name arguments are still supported.
* Choose mean, median, mode, min, max, first, last, a scalar function or a
  manual root-by-series table. Expose angles and statistic in the summary.
* Retain the version 0.1 layout for explicit `group` calls.

# radarsunburst 0.1.0

* Add `geom_radsun()` for `ggplot(data) + geom_radsun(...)` composition, with
  inherited or explicit data, preserved plot themes/labels/layers, fixed
  coordinates and standard scales. Generated layers isolate parent aesthetics.
* Keep `radar_sunburst()` as the default-themed one-call interface to the same
  shared calculation and geometry core. Both interfaces support direct ggplotly
  conversion and the configured `radar_sunburstly()` converter.
* Add a shorter plain-language Chinese architecture and manual testing guide.

* Introduce counted, variable-depth sunburst hierarchies and numeric radar means.
* Add root, parent and global label denominators, and count-only labels.
* Omit the metric ring by default, with optional ring radii and metric labels.
* Add common automatic or explicit radar limits.
* Return standard ggplot objects with optional Plotly interaction.
* Include fictional project data and offline examples.
