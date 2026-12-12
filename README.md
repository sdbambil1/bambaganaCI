# bambaganaCI

**Classical statistical inference in R**

bambaganaCI helps R users find and run standard statistical analyses by task. Use `bambagana()` to get started with confidence intervals, hypothesis tests, regression, or other common procedures. Use the individual functions directly when you need their specific arguments or want to call the method by name. The package is designed for teaching and applied work with established statistical methods.

[Install](#install) · [Work through an example](#worked-example) · [Find a method](#find-a-method) · [Browse the repository](#repository-guide) · [Check the release](#release-and-validation)

## v0.3.8 review candidate

The [checked-analysis vignette](vignettes/checked-analysis.Rmd) documents the review branch's workflow for CSV or data-frame input, study-design checks, paired analyses, interval comparisons, inclusion-rule sensitivity and audit records. This branch is for review; the installation instructions below still point to the frozen v0.3.7 release.

## Install

Install the versioned GitHub release from R:

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("sdbambil1/bambaganaCI", ref = "v0.3.7", upgrade = "never")
library(bambaganaCI)
```

For the exact source archive and its checksum, see [v0.3.7](https://github.com/sdbambil1/bambaganaCI/releases/tag/v0.3.7).

## Worked example

**Estimate the population mean score and report a 95% confidence interval.** Under independent normal sampling, use a one-sample t interval.

```r
scores <- c(65, 72, 68, 75, 70, 78, 74, 69, 73, 76)
result <- bambagana("confidence interval", scores, conf = 0.95, display = FALSE)
print(result)
```

The call saves the result without printing an informational summary. `print(result)` displays it on demand. The task name `"confidence interval"` maps to the mean t interval in this example; you can also call `mean_t_ci(scores, conf = 0.95)` directly. The package does not choose a method based on the data.

## Find a method

```r
bambagana("methods")         # Common tasks and example calls
bambagana("all functions")   # Full catalogue and function arguments
?bambagana                  # Interface, inputs and return values
```

The catalogue covers descriptive statistics, confidence intervals, bootstrap methods, hypothesis tests, association, regression, ANOVA, and power planning. With `display = FALSE`, you can save the catalogue or an analysis result without the informational output. This setting does not suppress warnings or errors.

Check the assumptions for the method you choose. For example, the ordinary bootstrap for a mean assumes independent, identically distributed observations. The package does not automatically account for complex survey designs or serial dependence.

## Repository guide

| I want to… | Start here |
| --- | --- |
| Learn the interface | [Getting-started vignette](vignettes/getting-started.Rmd) and [interface reference](man/bambagana.Rd) |
| Learn the bootstrap methods | [Bootstrap mean vignette](vignettes/bootstrap-mean.Rmd) |
| Look up an argument or inspect the implementation | [Method documentation](man/) and [R source](R/) |
| Inspect the regression tests | [Test suite](tests/testthat/) |
| See what changed or report a problem | [Release notes](NEWS.md) and [GitHub Issues](https://github.com/sdbambil1/bambaganaCI/issues) |
| Read the original project report | [PDF](Project_Report_Bambil_Babagana.pdf) and [R Markdown source](Project_Report_Bambil_Babagana.Rmd) |

## Release and validation

**v0.3.7 is the CRAN resubmission candidate.** The [exact source archive](https://github.com/sdbambil1/bambaganaCI/releases/download/v0.3.7/bambaganaCI_0.3.7.tar.gz) passed CRAN-style checks on R-release and R-devel in the [same validation run](https://github.com/sdbambil1/bambaganaCI/actions/runs/48991491693). The [GitHub release](https://github.com/sdbambil1/bambaganaCI/releases/tag/v0.3.7) includes the archive, SHA-256 checksum, check logs, session information, and source commit. The current README is maintained separately from that archive.

## Authors and license

Silas Bambil and Yasmeen Babagana contributed equally to the original project. The package is released under the [MIT License](LICENSE.md).

ChatGPT assisted with code development, troubleshooting, testing, and documentation. The authors remain responsible for the software and its statistical claims.
