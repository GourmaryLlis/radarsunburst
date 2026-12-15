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
