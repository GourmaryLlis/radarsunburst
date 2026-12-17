# Aligned radar and counted hierarchy

The plotting interfaces share one summary and geometry compiler. With group omitted,
`radar_sunburst_data()` counts rows recursively and computes one value per
series column per observed root. `R/axis-summary.R` handles statistics,
finite inputs and manual tables. The summary stores series in rows and roots
in columns. Each angle is the midpoint of the matching level-one node in
radians clockwise from the top. Grid, spokes, outlines, points and fills use
the same angles. The first ring starts at the radar radius plus the configured gap.
Automatic limits use plotted values. Explicit group selects the 0.1 layout,
which retains means, raw limits, evenly spaced metric axes and optional ring.

## Data and aesthetics

`R/mapping.R` resolves metrics, hierarchy, stat and sector aesthetics when the component is
added. The component takes its own data or the parent data. Local arguments
or aes() entries take priority over parent mappings. Local duplication is
an error. These keys are consumed before ordinary layers are built.
A column symbol in c() is a name, not a vector of observations. Bare external
character vectors work too. Manual scores are matched by root and metric name.
No automatic reshaping or hierarchy inference takes place.

Fill maps root categories; colour maps series and their translucent fill.
The size scale is used internally for fitted label text. These component scales
share the plot's scale space. Add replacement category/group scales afterwards;
do not expect unrelated fill/colour/size layers to acquire separate scales.

## Addition and shared core

`R/geom-radsun.R` registers an S3 `ggplot_add.radsun_layer` method for ggplot2 3.5
and its 4.x compatibility path. The method resolves input, calls the single
`radsun_components()` compiler in `R/plot.R`, adds its standard layers/scales/
coordinates and attaches the numerical summary. It preserves existing parent
data, unrelated mappings, layers, labels and themes except the supplied x/y labels, scales
and coordinates. Every generated layer has its own data and `inherit.aes = FALSE`.
No custom Geom or Plotly geometry translation is required.

The component supplies a fixed linear coordinate system and no theme. Additional
annotations use the generated Cartesian positions. One composite per plot is
supported; a second raises an error. Faceting and transformed coordinates are
outside the supported scope. The one-call interface returns a standard ggplot with the chosen theme.

## Validation

Regression tests compare built layer data and numerical summaries across the
two interfaces, all percentage conventions, inherited and explicit data, themes,
preserved parent elements, reused specifications and direct/configured Plotly
conversion. Installed-session checks verify the installed plotting interfaces. Static and actual
browser review remain separate from numerical and widget-structure tests.

The previous candidate's check results do not cover changed source. Rebuild,
check and record a new tarball hash before claiming release readiness.
