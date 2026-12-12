# bambaganaCI

**Confidence intervals and classical statistical inference in R**

**Development version 0.3.6** · 40 statistical functions · 43 public exports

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

Install the released version from GitHub:

```r
install.packages("remotes") # if needed
remotes::install_github("sdbambil1/bambaganaCI", ref = "v0.3.4")
library(bambaganaCI)
```

The public GitHub release is v0.3.4. Version 0.3.5 addresses CRAN's first-review comments and is preserved as a separate resubmission candidate. Version 0.3.6 consolidates subsequent maintenance improvements; its validation is tracked in GitHub Actions. **No CRAN acceptance or publication is claimed.**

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

Version 0.3.5 was built and checked on Ubuntu Linux with R 4.6.2 using `R CMD check --as-cran --no-manual`: 0 errors, 0 warnings, and 1 NOTE (`New submission`). Separate GitHub Actions checks also passed on Ubuntu and Windows. The earlier v0.3.4 release was evaluated on macOS, Windows R-devel, and Linux. The final v0.3.5 archive has not been independently verified on macOS or Windows R-release under CRAN's infrastructure. Technical checks do not guarantee nominal coverage under all data-generating processes.

[Version 0.3.5 validation run](https://github.com/sdbambil1/bambaganaCI/actions/runs/48983971616)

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
