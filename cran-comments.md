# CRAN resubmission: bambaganaCI 0.3.8

Draft for maintainer review. Not submitted. The exact candidate below has been checked. These comments have not been sent.

## Response to the previous review

- Added methodological references in `DESCRIPTION` for the bootstrap and
  binomial interval methods. The candidate also cites the independent
  Newcombe score interval and the conditional exact paired binary test.
- Informational output from `bambagana()` uses R messages and can be
  suppressed with `suppressMessages()` or `display = FALSE`. Warnings and
  errors remain visible.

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

## Check results

- Package: `bambaganaCI_0.3.8.tar.gz`.
- Source commit: `72d48a7ad7e016333aacd6fd0691e1268e77e9fc`.
- Tarball SHA-256: `2a882b9f6c12184e0144ca9ac4ab3a266e1206a4bbe3292df9f65bc75486e989`.
- [Exact archive with checksum and source manifest](https://github.com/sdbambil1/bambaganaCI/actions/runs/49069669892/artifacts/16656884813).

[The exact-archive workflow](https://github.com/sdbambil1/bambaganaCI/actions/runs/49069669892) verified the same SHA-256 before and after `R CMD check --as-cran --no-manual` on Linux, Windows and macOS with R 4.6.2, and Linux with R-devel (2026-12-11, r91059). Remote incoming checks were enabled. Each job reported **0 errors, 0 warnings and 1 NOTE**: `New submission`, because bambaganaCI is not on CRAN.

A full local Linux `R CMD check --as-cran` of the same archive on R 4.5.0, including the PDF and HTML manuals, reported **Status: OK**. Remote incoming checks were disabled in the local run because the CRAN endpoint was not reachable from that environment; the GitHub matrix performed them. The [source and documentation workflow](https://github.com/sdbambil1/bambaganaCI/actions/runs/49069669899) also passed, including regeneration of help and namespace files and the build of the PDF reference manual.

The local suite passed **122 tests and 968 assertions** on R 4.5.0 and the declared minimum R 4.2.2. Fresh installs verified the README example from GitHub and from the exact archive; the archive also supplied the installed checked-analysis vignette. This comments file is excluded from the source tarball. Updating it does not change the checked bytes.
