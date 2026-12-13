# CRAN resubmission: bambaganaCI 0.3.8

Draft for maintainer review. The exact candidate below was checked. This version has not been submitted.

## Response to Konstanze Lauseker's review

1. **Method references in `DESCRIPTION`.** All seven method references use the CRAN author–year format with an angle-bracketed DOI and no space after `doi:`. The DOI records were checked against the cited authors, publication years and works, and all seven identifiers resolved.
2. **Suppressible informational output.** All files in `R/` were reviewed. In `R/bambagana.R`, the dispatcher no longer calls `print()` or `cat()`. It captures rendering and delivers informational output as messages that can be suppressed with `suppressMessages()`, or omitted with `display = FALSE`. In `R/bambagana_show.R`, `R/interval_display.R` and `R/zz-console-interface.R`, direct console writes are confined to explicit display or registered print methods. Warnings and errors remain separate from informational output. New regression tests check stdout, suppression, returned results and explicit printing.

## Changes since the original submission

Added Shudeshna Nandy to the package author list. The maintainer is unchanged.

The package retains the vector, count and formula interfaces. The new
data-frame and CSV workflow checks a declared study design, including
ID-matched pairs and missing-value rules. Results include a numerical table
and an audit of the method, assumptions and exclusions. Comparisons retain
the user’s choice of methods and expose differences attributable to
explicit inclusion rules. The package diagnoses undefined results and
does not make an automatic method recommendation.

The release-readiness review also tightened formula-variable and residual-variance checks, clarified Pearson and sign-test boundary cases, verified the integer sample-size target, prevented silent loss of blank CSV records, and aligned the README installation and vignette instructions. The 47 existing public signatures and defaults are unchanged.

The README now puts installation and a runnable example first, indexes all 40 statistical functions by task, and links to the vignettes, release notes, source, tests and issue reporting.

The README, package description, release notes, vignettes and help now use plain British English. A source comparison found no changes to executable R tokens apart from five display and assumption strings. The examples, DOI entries and `NAMESPACE` are unchanged.

## Check results

- Source archive: `bambaganaCI_0.3.8.tar.gz`
- Source commit: `499dc3f0c7f71c0ea47e58a60a1b5117f38234f3`
- Tarball SHA-256: `691a99c9d7498746ae8c6aaf2f4f394b23ec4c6a129f117fcbccfdfbcf4d42f9`
- [Exact archive and checksum manifest](https://github.com/sdbambil1/bambaganaCI/actions/runs/49072506482/artifacts/16659255070)

[Exact-archive CI](https://github.com/sdbambil1/bambaganaCI/actions/runs/49072506482) ran `R CMD check --as-cran --no-manual` on Linux, Windows and macOS with R 4.6.2 and on Linux with R-devel. Each job verified the tarball checksum before and after checking. With remote incoming checks enabled, each platform reported **0 errors | 0 warnings | 1 note (New submission)**. This note is expected for a package not yet on CRAN.

A full local `R CMD check --as-cran` of the same archive on R 4.5.0 (Linux), including the PDF and HTML manuals, reported **Status: OK**. Remote incoming checks were run in CI. All 125 tests and 1,032 assertions passed on R 4.2.2 and R 4.5.0. The [source and documentation checks](https://github.com/sdbambil1/bambaganaCI/actions/runs/49072506508) also passed.

`cran-comments.md` is excluded by `.Rbuildignore` and is absent from the checked tarball.
