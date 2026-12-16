# Performance and invariants

For 0.7.0 and 0.6.0, see [input checks, coverage and limitations](validation.md).

## Historical measurements and evidence for 0.4.0 and 0.5.0

On the same Windows machine with R 4.4.3 and ggplot2 4.0.2, run
`Rscript --vanilla tools/benchmark.R` against each installed version in a
fresh process. Median elapsed milliseconds over five batches after warmup.
The same input has eight roots, five branches per root and one leaf per record.
Total includes construction and ggplot_build, excluding graphics-device drawing.

| Rows | Work | 0.4.0 | 0.5.0 | Speedup |
| ---: | --- | ---: | ---: | ---: |
| 40 | summary | 57.77 | 3.73 | 15.5x |
| 40 | construction | 160.83 | 58.07 | 2.8x |
| 40 | total | 249.01 | 138.16 | 1.8x |
| 1000 | summary | 635.26 | 8.48 | 74.9x |
| 1000 | construction | 1679.16 | 72.82 | 23.1x |
| 1000 | total | 1824.93 | 185.15 | 9.9x |
| 5000 | summary only | 3642.00 | 23.96 | 152.0x |

This is workload-specific. There is no 100x guarantee for plotting. The runtime
source under R/ excluding comments and blank lines grew from 1295 to 1521
lines (a0b7ad5 to 0.5.0). Halving the codebase was not achieved. Keep compatibility
and validation. Do not equate fewer lines or compressed formatting with simpler code.

## Evidence and bounds

* `python tools/prove_layout.py` with z3-solver checks twelve claims by looking
  for a counterexample under satisfiable exact-real assumptions. The normalised
  prefix-sum identity with the empty prefix 0 proves the result for an arbitrary
  finite sibling set by induction. Containment follows at every depth by composition.
  For identifiers, each UTF-8 byte has a two-digit hex encoding, and the dot
  delimiter never occurs inside one encoding. Splitting on dots and decoding
  recovers each normalised path, so two different normalised paths cannot collide.
* `tests/testthat/test-properties.R` independently reconstructs counts from
  raw path prefixes for 48 deterministic ragged hierarchies. It checks nesting,
  adjacency, terminal gaps, angles, all named statistics and percentiles.
  Scale tests cover aliases, omissions, manual overrides, extraction and interaction.
* Windows covr 3.6.5 test-only source coverage was 99.74%. The two uncovered
  stops require missing plotly or htmlwidgets. Coverage counts executed source
  lines, not combinations of inputs, branches or arbitrary callback semantics.
* A previously accepted tiny fan of 1e-9 degrees with three specified arcs
  of 1e-9 each violates conservation under a fixed absolute tolerance. The
  implementation now tests relative error. A 1e-300 sibling weight can
  disappear after adding the angle to its starting point. Zero-width sectors
  are now rejected. Equal root widths do not imply equal counts.
* A polar polygon with a fixed set of scores can change area with axis order.
  For four equally spaced spokes the order (1,2,3,4) gives area 12 and
  (1,3,2,4) gives 10.5. Compare the same axes and limits.
* These checks do not prove IEEE arithmetic, font metrics, Plotly, all R
  programs or all possible input sizes. Large numbers of individual style
  overrides and interactive traces can still be expensive.
