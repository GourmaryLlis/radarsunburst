# radarsunburst 0.7.0 technical review

16 December 2026. Previous [0.6.0 evidence](docs/history/release-evidence-0.6.0.md).
Source archive radarsunburst_0.7.0.tar.gz, SHA-256
`5f45a1b0feca996995ff4f6bf3edb712e5cfcc3739e29edbe37f5b6a458f9425`.

| Stage | Status and evidence |
| --- | --- |
| Implementation and documentation | Complete. Illustrated package help, English datasets, executable examples and vignette |
| Local testthat | 1,217 passed, 0 failed, 0 errors, 0 warnings, 0 skips |
| Windows release R 4.6.1 | release/run-0awbcr2k, 0 errors, 0 warnings, 1 NOTE (New submission) |
| Windows R-devel r90643 | devel/artifact-k8pbkwc4, identical tarball, same result |
| Installed examples | R 4.4.3, ggplot2 4.0.2. Help search found all 15 topics and the vignette. Exercised 45 exported functions |
| Compatibility | ggplot2 3.5.0 smoke checks including the new channels. Plotly may move horizontal legend keys |
| Interaction | Offline Chrome hover, series hide/restore and opacity legends checked in both case studies |
| Publication | Pending maintainer visual, attribution and rights review. No submission |

Run `tools/check.ps1 -Runtime release` then `tools/check.ps1 -Runtime devel -Tarball <archive>`.
Logs are under the adjacent radarsunburst-checks workspace in each run's
radarsunburst.Rcheck/00check.log. GitHub Actions creates its own artifact.
See [validation results and limits](docs/validation.md) and [performance and invariants](docs/properties.md).
