# bambaganaCI

bambaganaCI is an R package for confidence intervals and classical statistical inference. If the same people were measured twice, match their records by participant ID before estimating the change. The checked workflow lets you declare the study design, see which methods fit it and account for the records used in the analysis. You choose the method; the package does not choose it from the data.

[Worked example](#worked-example) · [Install](#install) · [Find a method](#find-a-method) · [Repository guide](#repository-guide) · [Release status](#release-and-validation)

## Worked example

**How much did assessment scores change after a lesson?** Each row gives one participant's score at one visit. The follow-up rows are in a different order from the baseline rows. The analysis matches them by ID and estimates the mean change, defined as after minus before.

This example uses the [v0.3.8 review candidate](#install). It creates a small CSV so you can run it as written. To use your own data, start at `bambagana_read()` with the path to your file or an R data frame.

```r
library(bambaganaCI)

csv <- tempfile(fileext = ".csv")
writeLines(c(
  "participant,visit,score",
  "01,before,50", "02,before,60", "03,before,70", "04,before,80",
  "04,after,84", "02,after,61", "01,after,52", "03,after,73"
), csv)

input <- bambagana_read(csv, source = "Illustrative assessment scores")
unlink(csv)
checked <- bambagana_check(
  input, design = "paired_mean", outcome = "score",
  id = "participant", time = "visit", occasions = c("before", "after")
)
checked$methods

fit <- bambagana_analyse(checked, method = "paired_t", conf = 0.95)
fit$table
fit$audit[c("read", "used", "excluded", "n", "contrast",
            "excluded_pairs", "exclusion_counts")]
```

Using four complete pairs, the estimated change was **2.50 points** (95% t interval: **0.45 to 4.55**). The interval uses one difference per participant and assumes independent participants and normally distributed differences for exact small-sample inference. It does not establish that the lesson caused the change.

### If the check finds a missing follow-up

In the example above, replace `"04,after,84"` with `"04,after,NA"` and rerun it. The check stops and tells you that one participant has both visit records but is missing a score.

If a complete-pair analysis is appropriate, add `missing = "omit"` to the `bambagana_check()` call and rerun. You should see **3 pairs used**, with **6 of the 8 rows used**. Both rows for participant 04 are left out. The audit's `excluded_pairs` counts participants; `exclusion_counts` counts rows. If the follow-up row is absent altogether, just one observed row is left out.

Blank fields and `NA` are recognised by default. A fully blank record is rejected rather than silently skipped. In a one-column CSV, write `NA` for a missing observation. If your file uses another code, declare it in `bambagana_read()`, for example `bambagana_read(csv, na_strings = c("NA", "MISSING"))`. The [worked vignette](vignettes/checked-analysis.Rmd) shows how to compare intervals and assess sensitivity to an inclusion rule.

## Install

If you don’t already have `remotes`, first run `install.packages("remotes")`.

**v0.3.8 is a review candidate, not a published release.** Install it from the draft branch to run the worked example above. If another version is loaded, restart your R session before running the example.

```r
remotes::install_github("sdbambil1/bambaganaCI", ref = "consolidated-inference", upgrade = "never")
```

The branch install does not build vignettes. Start with the [online checked-analysis walkthrough](vignettes/checked-analysis.Rmd).
To open the installed vignette in R, download the `exact-candidate-source` artifact from a [successful exact-archive run for PR #4](https://github.com/sdbambil1/bambaganaCI/actions/workflows/cran-submission-candidate.yml?query=branch%3Aconsolidated-inference), unzip it and install the built tarball:

```r
install.packages("path/to/bambaganaCI_0.3.8.tar.gz", repos = NULL, type = "source")
vignette("checked-analysis", package = "bambaganaCI")
```

If `boot` is missing, install it before the tarball. Once v0.3.8 is published, use its release archive for the same installation.

**v0.3.7 is the published GitHub release.** For that version:

```r
remotes::install_github("sdbambil1/bambaganaCI", ref = "v0.3.7", upgrade = "never")
```

## Find a method

The task menu and direct functions remain available. For example, `bambagana("confidence interval", scores)` calls the one-sample t interval; the equivalent direct call is `mean_t_ci(scores)`. That task name is an alias, not a recommendation based on the sample.

On a data frame or tibble, use `data[["score"]]` to pass one column to a vector method. The direct paired command subtracts its **second** vector from its **first**. If two columns are already matched by row, use `bambagana("paired", after, before)` to estimate **after minus before**, as in the ID-matched example above. Reversing the vectors estimates **before minus after**.

For independent proportions, `bambagana("compare proportions", c(2, 20), c(0, 20), method = "newcombe")` selects the same score interval as the direct function. Omitting `method` retains the legacy interval.

```r
bambagana("methods")         # Common tasks and example calls
bambagana("all functions")   # The original 40 statistical functions and their arguments
?bambagana                  # Interface, inputs and return values
bambagana_catalog("confidence") # Find functions for a specific task
```

Use `display = FALSE` to save a result without its informational summary. Warnings and errors remain visible. The checked workflow does not cover complex survey data, clustered samples or general repeated measures.

Use `conf` for an interval and `alpha` for a test verdict. In the checked workflow, paired binary data produce an estimated change and an exact test, not an interval for the change.

## Repository guide

| I want to… | Start here |
| --- | --- |
| Check a data table, compare methods or review exclusions | [Checked-analysis vignette](vignettes/checked-analysis.Rmd) |
| Find and run a method directly | [Getting-started vignette](vignettes/getting-started.Rmd) and [interface reference](man/bambagana.Rd) |
| Learn the bootstrap methods | [Bootstrap mean vignette](vignettes/bootstrap-mean.Rmd) |
| Look up arguments or inspect the calculations | [Method documentation](man/) and [R source](R/) |
| Inspect the regression tests | [Test suite](tests/testthat/) |
| See what changed or report a problem | [Release notes](NEWS.md) and [GitHub Issues](https://github.com/sdbambil1/bambaganaCI/issues) |
| Read the original project report | [PDF](Project_Report_Bambil_Babagana.pdf) and [R Markdown source](Project_Report_Bambil_Babagana.Rmd) |

## Release and validation

[v0.3.8 is under review in PR #4](https://github.com/sdbambil1/bambaganaCI/pull/4). The pull request tracks the candidate's source and checks. It has not been published or submitted to CRAN.

The [v0.3.7 GitHub release](https://github.com/sdbambil1/bambaganaCI/releases/tag/v0.3.7) remains unchanged. It includes the source archive, SHA-256 checksum, check logs, session information and source commit.

## Authors and license

The package authors are Silas Bambil, Yasmeen Babagana and Shudeshna Nandy. Silas and Yasmeen contributed equally to the original project. To cite this version, run `citation("bambaganaCI")`. The package is released under the [MIT License](LICENSE.md).

ChatGPT assisted with code development, troubleshooting, testing and documentation. The authors remain responsible for the software and its statistical claims.
