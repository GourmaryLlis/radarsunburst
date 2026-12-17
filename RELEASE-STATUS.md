# radarsunburst 0.7.1 technical review

17 December 2026.
Source archive radarsunburst_0.7.1.tar.gz, SHA-256
`d70fee7585379c9e4346fe9648608e06aa89e2ecbd4369e08f9b77c22a3864d8`.

| Stage | Status and evidence |
| --- | --- |
| Implementation and documentation | Complete. Illustrated package help, English datasets, executable examples and vignette |
| Local testthat | 1,240 passed, 0 failed, 0 errors, 0 warnings, 0 skips |
| Windows release R 4.6.1 | release/artifact-lcb9loeh, 0 errors, 0 warnings, 1 NOTE (New submission) |
| Windows R-devel r90643 | devel/artifact-oz7qpy1e, identical tarball, same result |
| Installed examples | R 4.4.3, ggplot2 4.0.2. Help search found all 15 topics and the vignette. Exercised 45 exported functions |
| Compatibility | Previous ggplot2 3.5.0 smoke checks including the new channels. Plotly may move horizontal legend keys |
| Interaction | Offline Chrome hover, series hide/restore and opacity legends checked in both case studies |
| Opacity | Both examples span 0.1 to 1 in built polygons and Plotly. Checked the default midpoint and explicit overrides |
| Publication | Pending maintainer visual, attribution and rights review. No submission |

Run `tools/check.ps1 -Runtime release` then `tools/check.ps1 -Runtime devel -Tarball <archive>`.
Logs are under the adjacent radarsunburst-checks workspace in each run's
radarsunburst.Rcheck/00check.log. GitHub Actions creates its own artifact.
See [validation results and limits](docs/validation.md) and [performance and invariants](docs/properties.md).
