# Performance and invariants

See [input checks, coverage and limitations](validation.md).
Run `Rscript --vanilla tools/benchmark.R` to measure the installed version.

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
