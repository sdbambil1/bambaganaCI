# CRAN resubmission: bambaganaCI 0.3.9

## Response to the previous review

1. Method references in `DESCRIPTION` use author and year followed by a DOI in angle brackets or an ISBN. The Efron and Tibshirani book is cited by its print ISBN.
2. `bambagana()` sends its informational summaries as messages. Users can suppress them with `display = FALSE` or `suppressMessages()`. Warnings and errors remain visible. Direct printing is confined to explicit display and print methods. The package tests these distinctions.

## Other changes

The checked workflow validates data frames and CSV files against a declared design, matches pairs by participant ID and occasion, and records exclusions. It offers the Newcombe interval for independent proportions and the exact conditional test for paired binary outcomes.

The v0.3.9 candidate improves checked summaries and interval plots, clarifies regression and ANOVA output, and corrects numerical boundary cases. It adds no estimators or dependencies. Shudeshna Nandy is listed as an author; the maintainer is unchanged. The minimum supported R version is 4.2.0.

## Check results

Use the final resubmission handoff for the exact source commit, tarball SHA-256 and check results. Do not reuse the report or checksum for v0.3.8.
