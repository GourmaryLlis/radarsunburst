# Historical draft for 0.1.0 only

Do not use these results for 0.2.0. See RELEASE-STATUS.md.

## First submission

radarsunburst 0.1.0 combines group means on a radar chart with counts
from variable-depth hierarchies. Both plotting interfaces use standard
ggplot2 layers. Interactive conversion is optional.

R CMD build used R 4.6.2 on Ubuntu. The same source tarball passed
R CMD check --as-cran with 0 ERRORs, 0 WARNINGs and 1 NOTE per platform:

- Ubuntu, Windows and macOS ARM with R 4.6.2
- Ubuntu with R-devel 2026-12-11 r91059
- Additional local Windows checks with R 4.6.1 and R-devel 2026-10-06 r90643

The only NOTE was "New submission" in incoming feasibility.
There is no previous CRAN release for reverse-dependency comparison.

SHA-256: 8c69626418b25955483ee34860866da1677f3e175273de5f4187c24df8ba3007
https://github.com/diamondten8/radarsunburst/actions/runs/48993110578

OpenAI Codex assisted with design, code, fictional data, documentation
and verification as disclosed in README.md. Muyao Shen is the sole
author and responsible maintainer.
