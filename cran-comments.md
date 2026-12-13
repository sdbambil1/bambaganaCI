# CRAN resubmission: bambaganaCI 0.3.8

Draft for maintainer review. Not submitted. Complete the checks on the exact
author-approved source archive before sending these comments.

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

## Check results

Pending for the final author-approved archive. Record its source commit and
SHA-256; the R-release and R-devel check results, platforms and any notes;
and the separate documentation and manual checks. Do not reuse results from
an earlier tarball if the submitted contents change.
