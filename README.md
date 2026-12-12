# bambaganaCI

**Confidence intervals and classical statistical inference in R**

**Version 0.3.7 (CRAN resubmission candidate)** · 40 statistical functions · 43 public exports

**Authors:** Silas Bambil and Yasmeen Babagana. Both authors contributed equally to the original project.

bambaganaCI provides a beginner-friendly `bambagana()` interface for descriptive statistics, confidence intervals, bootstrap methods, hypothesis testing, association measures, linear regression, analysis of variance, and power planning. The original statistical functions remain directly accessible. The package implements or interfaces with established methods rather than proposing new statistical theory.

## Why this package?

Base R and established packages already provide the statistical procedures used here.
The purpose of bambaganaCI is to make common inference tasks easier to find and
run through one interface, not to introduce new estimators or replace those tools.
Users can describe a task with readable names through `bambagana()`, browse
available functions with `bambagana("all functions")`, and call the individual
functions directly when they need their arguments or return values. The interface
delegates calculations to the package's existing functions and retains the
underlying statistical results.

For example, `bambagana("confidence interval", x)` routes to the mean interval
procedure; it does not choose a method based on the data. Users must still
select procedures appropriate to their study design and assumptions.

## Installation

Install the maintained version from GitHub:

```r
install.packages("remotes") # if needed
remotes::install_github("sdbambil1/bambaganaCI", ref = "main")
library(bambaganaCI)
```

Version 0.3.7 is the final corrective candidate for CRAN resubmission. Prior versions and validation records are retained in Git history. For the exact source archive, use the versioned [GitHub release](https://github.com/sdbambil1/bambaganaCI/releases). **No CRAN acceptance or publication is claimed.**

## Examples

```r
library(bambaganaCI)
scores <- c(65, 72, 68, 75, 70, 78, 74, 69, 73, 76)
other  <- c(71, 79, 75, 82, 77, 85, 80, 74, 78, 81)
bambagana("descriptive statistics", scores)
bambagana("confidence interval", scores)
bambagana("compare averages", scores, other)
bambagana("hypothesis test", scores, mu = 70)
bambagana("all functions")
set.seed(1998)
bambagana("bootstrap confidence interval", scores, B = 999)
```

For additional examples and method-specific assumptions, see the [package documentation](https://sdbambil1.github.io/bambaganaci.html), the installed help pages, and the getting-started vignette.

## Methods and limitations

Bootstrap inference for the population mean ordinarily assumes independent, identically distributed observations. Classical t intervals are exact under independent normal sampling with a common positive variance. Coverage and test behavior can differ under skewness, heavy tails, sparse observations, clustering, and other departures from the assumptions. This package does not automatically account for complex survey designs or serial dependence.

## Validation

Version 0.3.6 passed Linux, Windows and macOS checks under R 4.6.2, documentation regeneration, PDF manual compilation, and exact-archive CRAN-style checks on R-release and R-devel (0 errors, 0 warnings, 1 NOTE: New submission). Version 0.3.7 adds the final reference, interface and documentation corrections. Its exact archive, SHA-256 checksum and validation evidence are recorded through the release workflow. Technical checks do not establish nominal coverage under all data-generating processes.

[Version 0.3.6 exact-archive validation](https://github.com/sdbambil1/bambaganaCI/actions/runs/48988259625) · [Current release validation](https://github.com/sdbambil1/bambaganaCI/actions/workflows/cran-submission-candidate.yml)

## Console output and reusable results

`bambagana()` returns the underlying statistical result. By default it displays an explanatory summary; use `display = FALSE` when assigning results programmatically. Informational output can also be suppressed through standard R conditions:

```r
scores <- c(65, 72, 68, 75, 70, 78, 74, 69, 73, 76)
result <- bambagana("confidence interval", scores, display = FALSE)
quiet_result <- suppressMessages(bambagana("confidence interval", scores))
stopifnot(identical(result, quiet_result))
```

Directly printing a result with `print(result)` is intentionally a display operation.

## License and acknowledgements

MIT License. ChatGPT assisted with code development, troubleshooting, testing, and documentation. The authors remain responsible for the software and its statistical claims.
