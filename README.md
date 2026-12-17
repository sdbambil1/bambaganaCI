# bambaganaCI

bambaganaCI makes classical statistical inference more accessible to students, educators and researchers with limited experience in R. It brings 40 established functions for confidence intervals, hypothesis tests and related calculations into one readable interface. Each method documents its assumptions and limitations. The package provides summaries you can read at the console and returns results you can reuse in reports.

The aim is to simplify the use of statistics without oversimplifying the statistics themselves. The package introduces no new estimators and works alongside base R. You choose the method for your question and study design.

**Package authors:** Silas Bambil, Yasmeen Babagana and Shudeshna Nandy.

## Installation

The published v0.3.8 downloads below require R 4.2.2 or later. The v0.3.9 candidate in this branch requires R 4.2.0 or later and has not been released.

**Release archive (includes vignettes).** Install the [built v0.3.8 archive](https://github.com/sdbambil1/bambaganaCI/releases/download/v0.3.8/bambaganaCI_0.3.8.tar.gz):

```r
if (!requireNamespace("boot", quietly = TRUE)) {
  install.packages("boot", repos = "https://cloud.r-project.org")
}
install.packages(
  "https://github.com/sdbambil1/bambaganaCI/releases/download/v0.3.8/bambaganaCI_0.3.8.tar.gz",
  repos = NULL, type = "source"
)
```

**GitHub source (without installed vignettes).** Install the same version from its tag. The [vignettes are linked below](#documentation-and-support).

```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes", repos = "https://cloud.r-project.org")
}
remotes::install_github(
  "sdbambil1/bambaganaCI", ref = "v0.3.8", upgrade = "never",
  build_vignettes = FALSE, repos = "https://cloud.r-project.org"
)
```

## Quick start

Estimate the difference in sleep between two treatments given to the same 10 patients in [R's `sleep` dataset](https://stat.ethz.ch/R-manual/R-patched/library/datasets/html/sleep.html). Match the records by patient ID and subtract treatment 1 from treatment 2 within each pair.

```r
library(bambaganaCI)

treatment_1 <- subset(datasets::sleep, group == "1")
treatment_2 <- subset(datasets::sleep, group == "2")
hours_2 <- treatment_2$extra[match(treatment_1$ID, treatment_2$ID)]

# Run by task name and read the summary and assumptions.
result <- bambagana("paired", hours_2, treatment_1$extra, conf = 0.95)

# Run the same method directly.
direct <- paired_mean_ci(hours_2, treatment_1$extra, conf = 0.95)

# Extract the stored estimate and limits for a report.
as.data.frame(result)[c("estimate", "lower", "upper")]
```

Both calls estimate a mean difference of **1.58 hours** (95% CI **0.70 to 2.46 hours**), treatment 2 minus treatment 1. The paired t interval uses the ten within-patient differences. Its exact coverage assumes independent patients and normally distributed differences. To match records and check for missing visits in a data frame or CSV file, see the [checked-analysis vignette](vignettes/checked-analysis.Rmd).

## Available methods: 40 functions

Choose a task to see the functions. Each link opens the help page for that method.

<details>
<summary>Describe a sample</summary>

| Function | Purpose |
| --- | --- |
| [`describe_numeric()`](man/describe_numeric.Rd) | Summarise the centre, spread and range of one numeric sample. |
| [`mean_se()`](man/mean_se.Rd) | Estimate the standard error of a sample mean. |

</details>

<details>
<summary>Estimate or test one mean</summary>

| Function | Purpose |
| --- | --- |
| [`mean_t_ci()`](man/mean_t_ci.Rd) | Calculate a t interval for a mean when the population SD is unknown. |
| [`mean_z_ci()`](man/mean_z_ci.Rd) | Calculate a z interval for a mean when the population SD is known. |
| [`mean_test()`](man/mean_test.Rd) | Test a hypothesised mean with a one-sample t test. |
| [`bootstrap_mean_ci()`](man/bootstrap_mean_ci.Rd) | Calculate a percentile, basic, normal or BCa bootstrap interval for a mean. |
| [`compare_mean_ci()`](man/compare_mean_ci.Rd) | Compare mean intervals on the same sample. |

</details>

<details>
<summary>Compare two means</summary>

| Function | Purpose |
| --- | --- |
| [`mean_difference_ci()`](man/mean_difference_ci.Rd) | Estimate the difference between independent group means. |
| [`two_mean_test()`](man/two_mean_test.Rd) | Test the difference between independent group means. |
| [`paired_mean_ci()`](man/paired_mean_ci.Rd) | Estimate the mean difference within matched pairs. |
| [`paired_mean_test()`](man/paired_mean_test.Rd) | Test the mean difference within matched pairs. |

</details>

<details>
<summary>Estimate or compare proportions</summary>

| Function | Purpose |
| --- | --- |
| [`proportion_ci()`](man/proportion_ci.Rd) | Calculate a Wilson or exact binomial interval from a success count. |
| [`proportion_test()`](man/proportion_test.Rd) | Test a single success probability with the exact binomial test. |
| [`proportion_difference_ci()`](man/proportion_difference_ci.Rd) | Estimate a difference between independent proportions, with a Newcombe option. |
| [`two_proportion_test()`](man/two_proportion_test.Rd) | Test for a difference between independent proportions. |

</details>

<details>
<summary>Estimate or compare variation</summary>

| Function | Purpose |
| --- | --- |
| [`variance_ci()`](man/variance_ci.Rd) | Calculate a chi-square interval for a population variance. |
| [`sd_ci()`](man/sd_ci.Rd) | Calculate an interval for a population standard deviation. |
| [`variance_test()`](man/variance_test.Rd) | Test a hypothesised population variance. |
| [`variance_ratio_ci()`](man/variance_ratio_ci.Rd) | Estimate a ratio of two independent population variances. |
| [`variance_ratio_test()`](man/variance_ratio_test.Rd) | Test a ratio of two independent population variances. |

</details>

<details>
<summary>Association, regression and ANOVA</summary>

| Function | Purpose |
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

| Function | Purpose |
| --- | --- |
| [`median_ci()`](man/median_ci.Rd) | Calculate an order-statistic interval for a median. |
| [`sign_test()`](man/sign_test.Rd) | Test the balance of positive and negative signs, excluding ties. |
| [`wilcoxon_one_test()`](man/wilcoxon_one_test.Rd) | Run a one-sample Wilcoxon signed-rank test. |
| [`wilcoxon_two_test()`](man/wilcoxon_two_test.Rd) | Run a Wilcoxon rank-sum test for independent groups. |
| [`wilcoxon_paired_test()`](man/wilcoxon_paired_test.Rd) | Run a Wilcoxon signed-rank test for matched pairs. |

</details>

<details>
<summary>Power, sample size and interval utilities</summary>

| Function | Purpose |
| --- | --- |
| [`mean_power()`](man/mean_power.Rd) | Calculate power for a one-sample, two-sample or paired t test. |
| [`sample_size_mean()`](man/sample_size_mean.Rd) | Find the smallest sample size that meets a t-test power target. |
| [`mc_se()`](man/mc_se.Rd) | Estimate the Monte Carlo standard error of a proportion. |
| [`ci_width()`](man/ci_width.Rd) | Calculate the width of a stored interval. |
| [`ci_contains()`](man/ci_contains.Rd) | Check whether a value lies between the interval bounds. |

</details>

## Documentation and support

| Resource | Covers |
| --- | --- |
| [Getting started](vignettes/getting-started.Rmd) | Choosing a method, running an analysis and extracting results |
| [Checked analysis](vignettes/checked-analysis.Rmd) | Checking CSV files and data frames, matching pairs and recording exclusions |
| [Bootstrap intervals for a mean](vignettes/bootstrap-mean.Rmd) | Comparing intervals and interpreting their limitations |
| [Release notes](NEWS.md) | Changes by version |
| [Issue tracker](https://github.com/sdbambil1/bambaganaCI/issues) | Report a problem or suggest a documentation improvement |

Run `citation("bambaganaCI")` in R for the package citation, which credits all three authors. [MIT licence](LICENSE.md).

**AI assistance:** The authors provided the mathematical and statistical framework. ChatGPT assisted with the R code.
