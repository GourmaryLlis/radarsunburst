# radarsunburst 0.1.0 release review

Reviewed 2026-12-12. **Awaiting maintainer review. No Win-builder or CRAN upload.**

## Candidate

- [Packaged source bf52ec2](https://github.com/diamondten8/radarsunburst/commit/bf52ec263a32e32e9ee911123bfe7d049e32180c)
- [Build and four checks](https://github.com/diamondten8/radarsunburst/actions/runs/48993110578)
- Ubuntu, R 4.6.2, R CMD build. Local file `artifacts/release/radarsunburst_0.1.0.tar.gz` (423,548 bytes).
- SHA-256 `8c69626418b25955483ee34860866da1677f3e175273de5f4187c24df8ba3007`.
- One shared artifact. The four downloaded archives and two local check copies matched.
  The separate Windows rebuild is a practice run only.
- Evidence under `artifacts/release/` includes source-build.log, release-manifest.json,
  SHA256SUMS.txt, per-environment summaries and 00check logs, and name-check.json.
  [Previous review](docs/history/release-evidence-2026-10-20.md) and its local files
  under `artifacts/archive/2026-10-20` refer to another hash.

## Results on this archive

| Environment | Command | ERROR | WARNING | NOTE |
| --- | --- | ---: | ---: | ---: |
| Local Windows R 4.6.1 | R CMD check | 0 | 0 | 0 |
| Local Windows R 4.6.1 | R CMD check --as-cran | 0 | 0 | 1 |
| Local Windows R-devel 2026-10-06 r90643 | R CMD check --as-cran | 0 | 0 | 1 |
| Windows Server 2022 R 4.6.2 | R CMD check --as-cran | 0 | 0 | 1 |
| Ubuntu R 4.6.2 | R CMD check --as-cran | 0 | 0 | 1 |
| macOS ARM R 4.6.2 | R CMD check --as-cran | 0 | 0 | 1 |
| Ubuntu R-devel 2026-12-11 r91059 | R CMD check --as-cran | 0 | 0 | 1 |

Every strict check reported only "New submission" under incoming feasibility.
The package is unpublished. The skill helper deliberately exits 1 on a NOTE,
while the underlying local checks exited 0. Each strict environment reported
216 passes, zero test failures, warnings or skips. Examples, vignette execution
and rebuild, PDF and HTML manuals completed. Clock and suggested dependency
checks were enabled. The installed R 4.6.1 and October development snapshot
are additional evidence. The current R versions were run in CI. R 4.1 was
not exercised.

## Policy and manual review

- Reviewed [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html),
  [CRAN policy revision 6985](https://cran.r-project.org/web/packages/policies.html),
  [submission checklist](https://cran.r-project.org/web/packages/submission_checklist.html)
  and [Win-builder](https://win-builder.r-project.org/). Windows testing is available locally and in CI.
- No case-insensitive exact match in the CRAN list, Archive or release Bioconductor
  software, annotation, experiment, workflow and book indexes on the review date.
  Repeat the name search and check current policy/toolchains before submission.
- Corrected a broken sentence in DESCRIPTION, clarified the README and guarded
  the optional widget example in the vignette. Inspected runtime dependency
  guards flagged by static analysis. No change to plotted data, defaults, API
  or dependencies. The built DESCRIPTION names Muyao Shen as sole maintainer.
  The MIT template, fictional dataset and attribution are present. No native code.
  No published reverse dependencies for this first submission.
- Audited all 40 archive entries. The package excludes prototypes, developer
  guides, MANUAL_CHECK and results. Compared 25 source files after normalizing
  text line endings and reviewed the built DESCRIPTION separately.
- [Windows walkthrough](MANUAL_CHECK/README.md) includes two tested launchers.
  The isolated installation exercises all five exports, session invariants,
  intentional invalid input, charts, themes and interactive exports. Browser
  spot checks confirmed checklist counts, D / D1 / D1-1 (2/8, 25%) and
  Series1 Stability (90). No maintainer boxes have been filled.
- The [Chinese handbook](docs/GUIDE-zh.md) and [PDF](docs/radarsunburst-guide-zh.pdf)
  describe the October implementation. Their check and skill history is dated.
  Current [skill update](https://github.com/diamondten8/r-package-engineer-skill/commit/5a802debe86d42ef0ea11b701459c0814092cb25)
  adds exact-archive rechecks and official release guidance.
- Review figures, authorship, rights, mailbox and any new feedback before
  submission. Rebuild and recheck after any package input changes. Later changes
  restricted to excluded review tools and evidence leave this artifact unchanged.
