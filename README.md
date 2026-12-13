# bambaganaCI

bambaganaCI helps students, educators and researchers run, compare and report classical inference methods in R.

## Quick install

**Built archive.** Download the `.tar.gz` from the [v0.3.7 release](https://github.com/sdbambil1/bambaganaCI/releases/tag/v0.3.7) or from the [v0.3.8 check record](cran-comments.md#check-results) (unzip the Actions download first). In R, select the downloaded tarball:

```r
install.packages(file.choose(), repos = NULL, type = "source")
```

Install `boot` first if it is not already available. The built archive includes vignettes.

**GitHub draft branch.** v0.3.8 is under review in [PR #4](https://github.com/sdbambil1/bambaganaCI/pull/4), is not on CRAN and requires R 4.2.2 or later. The branch install skips building vignettes; use the online links below.

```r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("sdbambil1/bambaganaCI", ref = "consolidated-inference", upgrade = "never")
```

## Quick start

```r
library(bambaganaCI)

scores <- c(65, 72, 68, 75, 70, 78, 74, 69)
fit <- bambagana("confidence interval", scores, display = FALSE)
as.data.frame(fit)
```

This returns the estimate and 95% one-sample t interval for a population mean. The task name is an alias for `mean_t_ci()`; it does not choose a method from the data. Omit `display = FALSE` for the console summary. Warnings and errors stay visible either way.

From a data frame or tibble, pass a column as `data[["score"]]`. For matched vectors, `paired_mean_ci(after, before)` estimates **after minus before**. If the rows are not already matched, use the [checked-analysis vignette](vignettes/checked-analysis.Rmd) to match by ID and account for missing visits or scores.

## Find a method: 40 statistical functions

Open the group that matches your question. Each function links to its arguments and assumptions. In R, run `bambagana("methods")` for common tasks or `bambagana_catalog("proportion")` to search.

<details>
<summary>Describe a sample</summary>

| Function | Use it to… |
| --- | --- |
| [`describe_numeric()`](man/describe_numeric.Rd) | Summarise the centre, spread and range of one numeric sample. |
| [`mean_se()`](man/mean_se.Rd) | Estimate the standard error of a sample mean. |

</details>

<details>
<summary>Estimate or test one mean</summary>

| Function | Use it to… |
| --- | --- |
| [`mean_t_ci()`](man/mean_t_ci.Rd) | Calculate a t interval for a mean when the population SD is unknown. |
| [`mean_z_ci()`](man/mean_z_ci.Rd) | Calculate a z interval for a mean when the population SD is known. |
| [`mean_test()`](man/mean_test.Rd) | Test a hypothesised mean with a one-sample t test. |
| [`bootstrap_mean_ci()`](man/bootstrap_mean_ci.Rd) | Calculate a percentile, basic, normal or BCa bootstrap interval for a mean. |
| [`compare_mean_ci()`](man/compare_mean_ci.Rd) | Compare mean intervals on the same sample. |

</details>

<details>
<summary>Compare two means</summary>

| Function | Use it to… |
| --- | --- |
| [`mean_difference_ci()`](man/mean_difference_ci.Rd) | Estimate the difference between independent group means. |
| [`two_mean_test()`](man/two_mean_test.Rd) | Test the difference between independent group means. |
| [`paired_mean_ci()`](man/paired_mean_ci.Rd) | Estimate the mean difference within matched pairs. |
| [`paired_mean_test()`](man/paired_mean_test.Rd) | Test the mean difference within matched pairs. |

</details>

<details>
<summary>Estimate or compare proportions</summary>

| Function | Use it to… |
| --- | --- |
| [`proportion_ci()`](man/proportion_ci.Rd) | Calculate a Wilson or exact binomial interval from a success count. |
| [`proportion_test()`](man/proportion_test.Rd) | Test a single success probability with the exact binomial test. |
| [`proportion_difference_ci()`](man/proportion_difference_ci.Rd) | Estimate a difference between independent proportions, with a Newcombe option. |
| [`two_proportion_test()`](man/two_proportion_test.Rd) | Test for a difference between independent proportions. |

</details>

<details>
<summary>Estimate or compare variation</summary>

| Function | Use it to… |
| --- | --- |
| [`variance_ci()`](man/variance_ci.Rd) | Calculate a chi-square interval for a population variance. |
| [`sd_ci()`](man/sd_ci.Rd) | Calculate an interval for a population standard deviation. |
| [`variance_test()`](man/variance_test.Rd) | Test a hypothesised population variance. |
| [`variance_ratio_ci()`](man/variance_ratio_ci.Rd) | Estimate a ratio of two independent population variances. |
| [`variance_ratio_test()`](man/variance_ratio_test.Rd) | Test a ratio of two independent population variances. |

</details>

<details>
<summary>Association, regression and ANOVA</summary>

| Function | Use it to… |
| --- | --- |
| [`covariance_estimate()`](man/covariance_estimate.Rd) | Estimate covariance between two variables. |
| [`correlation_estimate()`](man/correlation_estimate.Rd) | Estimate Pearson, Spearman or Kendall association. |
| [`correlation_ci()`](man/correlation_ci.Rd) | Calculate a Fisher-z interval for Pearson correlation. |
| [`correlation_test()`](man/correlation_test.Rd) | Test Pearson, Spearman or Kendall association. |
| [`chisq_independence_test()`](man/chisq_independence_test.Rd) | Test independence in a contingency table. |
| [`ols_fit()`](man/ols_fit.Rd) | Fit an ordinary least-squares model. |
| [`ols_coef_ci()`](man/ols_coef_ci.Rd) | Calculate confidence intervals for regression coefficients. |
| [`ols_predict_ci()`](man/ols_predict_ci.Rd) | Calculate a mean-response or prediction interval at new values. |
| [`anova_oneway()`](man/anova_oneway.Rd) | Compare means across groups with one-way ANOVA. |
| [`anova_tukey()`](man/anova_tukey.Rd) | Run Tukey-adjusted pairwise comparisons after ANOVA. |

</details>

<details>
<summary>Medians, signs and ranks</summary>

| Function | Use it to… |
| --- | --- |
| [`median_ci()`](man/median_ci.Rd) | Calculate an order-statistic interval for a median. |
| [`sign_test()`](man/sign_test.Rd) | Test the balance of positive and negative signs, excluding ties. |
| [`wilcoxon_one_test()`](man/wilcoxon_one_test.Rd) | Run a one-sample Wilcoxon signed-rank test. |
| [`wilcoxon_two_test()`](man/wilcoxon_two_test.Rd) | Run a Wilcoxon rank-sum test for independent groups. |
| [`wilcoxon_paired_test()`](man/wilcoxon_paired_test.Rd) | Run a Wilcoxon signed-rank test for matched pairs. |

</details>

<details>
<summary>Power, sample size and interval utilities</summary>

| Function | Use it to… |
| --- | --- |
| [`mean_power()`](man/mean_power.Rd) | Calculate power for a one-sample, two-sample or paired t test. |
| [`sample_size_mean()`](man/sample_size_mean.Rd) | Find the smallest sample size that meets a t-test power target. |
| [`mc_se()`](man/mc_se.Rd) | Estimate the Monte Carlo standard error of a proportion. |
| [`ci_width()`](man/ci_width.Rd) | Calculate the width of a stored interval. |
| [`ci_contains()`](man/ci_contains.Rd) | Check whether an interval contains a specified value. |

</details>

## Repository guide

| Start here | Find |
| --- | --- |
| [Getting started](vignettes/getting-started.Rmd) | Method choice, worked examples and extracting results for reports |
| [Checked analysis](vignettes/checked-analysis.Rmd) | CSV and data-frame workflows, matched pairs and exclusions (v0.3.8) |
| [Bootstrap for a mean](vignettes/bootstrap-mean.Rmd) | Bootstrap intervals, shared resamples and limitations |
| [Help](man/) · [R source](R/) · [Tests](tests/testthat/) | Function reference, implementation and verification |
| [NEWS](NEWS.md) · [CRAN check record](cran-comments.md) · [Report an issue](https://github.com/sdbambil1/bambaganaCI/issues/new) | Changes, candidate checks and bug reports |

Authors: Silas Bambil, Yasmeen Babagana and Shudeshna Nandy. Silas and Yasmeen contributed equally to the [original project](Project_Report_Bambil_Babagana.pdf). Use `citation("bambaganaCI")` for the package citation. [MIT licence](LICENSE.md).

ChatGPT assisted with code development, testing and documentation. The authors remain responsible for the software and its statistical claims.
