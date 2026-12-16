# radarsunburst 0.6.0 technical review

16 December 2026. Previous [0.5.0 evidence](release-evidence-0.5.0.md).
Source archive radarsunburst_0.6.0.tar.gz, SHA-256
`3b6fa016ef1b44727f01cd9e7294d4c8311cdb92f770e6cef97767955ddb5957`.

| Stage | Status and evidence |
| --- | --- |
| Implementation and documentation | Complete. Illustrated package help, English datasets, executable examples and vignette |
| Local testthat | 1,098 passed, 0 failed, 0 errors, 0 warnings, 0 skips |
| Windows release R 4.6.1 | release/run-d4_79awq, 0 errors, 0 warnings, 1 NOTE (New submission and PubMed URL check) |
| Windows R-devel r90643 | devel/artifact-6bcztiv2, identical tarball, same result |
| Installed examples | R 4.4.3, ggplot2 4.0.2. Help search, vignette and 45 exported calls exercised |
| Compatibility | ggplot2 3.5.0 smoke checks including the new channels. Plotly may move horizontal legend keys |
| Interaction | Offline Chrome hover and series hide/restore checked in both case studies |
| Publication | Pending maintainer visual, attribution and rights review. No submission |

Run `tools/check.ps1 -Runtime release` then `tools/check.ps1 -Runtime devel -Tarball <archive>`.
Logs are under the adjacent radarsunburst-checks workspace in each run's
radarsunburst.Rcheck/00check.log. GitHub Actions creates its own artifact.
See [validation results and limits](../validation.md) and [performance and invariants](../properties.md).
