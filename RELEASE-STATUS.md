# radarsunburst 0.4.0 development checks

2026-12-16. Previous [0.3.0 evidence](docs/history/release-evidence-0.3.0.md).
The source candidate in `artifacts/release/radarsunburst_0.4.0.tar.gz` has SHA-256
`606cd89f2e9ca6a8dfdf056b7750e6b9af59c24cfd542f1744dbf3a738432486`.

| Stage | Result |
| --- | --- |
| Local testthat | 442 passed, zero warnings, failures or skips |
| Windows R 4.6.1 | release/run-e2fcejk7, R CMD check --as-cran, 0 errors, 0 warnings, 1 NOTE |
| Windows R-devel r90643 | devel/artifact-6n84hs1l, same archive and result |
| Installed checks | Fresh session, legacy and aligned profiles, widget creation |
| Minimum ggplot2 3.5.0 | Built all three new themes, verified merged line/marker traces and both legends |

Offline Chrome checks covered the two legends, point hover and toggling for full, semicircle, fan and enrichment examples.

Both NOTEs were solely New submission. The logs are in the adjacent
radarsunburst-checks workspace under the paths above, in
`radarsunburst.Rcheck/00check.log`. GitHub Actions builds its own archive.
Browser checks, visual acceptance and maintainer authorship review are separate.
No submission to CRAN, Win-builder or PyPI.
