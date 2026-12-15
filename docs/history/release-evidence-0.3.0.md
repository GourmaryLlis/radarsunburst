# radarsunburst 0.3.0 development checks

2026-12-15. Previous [0.2.0 evidence](docs/history/release-evidence-0.2.0.md).
The source candidate in `artifacts/release/radarsunburst_0.3.0.tar.gz` has SHA-256
`a5878aaf74d5540f2f4155f2e7f1ad30364fc5d669685e4dfd44a032a8a49474`.

| Stage | Result |
| --- | --- |
| Local testthat | 385 passed, zero warnings, failures or skips |
| Windows R 4.6.1 | release/run-kf41tl77, R CMD check --as-cran, 0 errors, 0 warnings, 1 NOTE |
| Windows R-devel r90643 | devel/artifact-xgp480ut, same archive and result |
| Installed checks | Fresh session, legacy and aligned profiles, widget creation |
| Minimum ggplot2 3.5.0 | Built and converted blank, pure and overridden charts with a discrete replacement scale |

The offline school example was inspected in Chrome for polygon fills, point hover and legend toggling.

Both NOTEs were solely New submission. The logs are in the adjacent
radarsunburst-checks workspace under the paths above, in
`radarsunburst.Rcheck/00check.log`. GitHub Actions builds its own archive.
Browser checks, visual acceptance and maintainer authorship review are separate.
No submission to CRAN, Win-builder or PyPI.
