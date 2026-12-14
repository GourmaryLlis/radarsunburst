# radarsunburst 0.2.0 development checks

2026-12-14. No upload to CRAN or Win-builder. The 0.1 evidence is
[archived](docs/history/release-evidence-0.1.0.md).

| Stage | Evidence | Status |
| --- | --- | --- |
| Source and tests | New root axes, summaries, aes(), legacy regressions | 290 passed locally, no warnings or skips |
| Documentation | roxygen2 7.3.3, Rd examples and vignette | Rebuilt and checked |
| Windows source build | R 4.6.1, `tools/check.ps1 -Runtime release` | Complete |
| Windows R 4.6.1 | `R CMD check --as-cran`, release/run-f2wl621u | 0 ERROR, 0 WARNING, 1 NOTE |
| Windows R-devel r90643 | Same archive, devel/artifact-ooqszjcc | 0 ERROR, 0 WARNING, 1 NOTE |
| Compatibility | Installed smoke checks, separate ggplot2 3.5.0 build of an unequal-sector plot | Passed |
| GitHub Actions | [f32cd1c workflow](https://github.com/diamondten8/radarsunburst/actions/runs/49361074574) | Successful on Ubuntu release/devel, Windows release and macOS release |
| Release readiness | Maintainer review is separate | No submission requested |

Both strict checks reported only **New submission** under incoming feasibility.
The local runtimes are installed snapshots. The local artifact is
`artifacts/release/radarsunburst_0.2.0.tar.gz`, SHA-256
`b4eb56be64d495af6c6430733efadd8dd9fc7701a4f04abbf09d32491080d98b`.
Logs reside under the directories above in the adjacent radarsunburst-checks
workspace, each at `radarsunburst.Rcheck/00check.log`.
The GitHub workflow builds a separate archive with its own hash.
Do not attribute its results to a different tarball.
