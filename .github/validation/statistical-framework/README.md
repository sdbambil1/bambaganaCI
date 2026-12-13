# Statistical validation

This audit records the reference checks and calibration experiments used for
the statistical validation PR. It does not revise the published v0.3.8
archive. The baseline was `1b8d15dd1bd2a7961e671d32b201538e15a115c5`. All checks here used R 4.5.0.

## Reference calculations

[The method record](method-checks.csv) lists one or more reference checks for
each of the 40 statistical functions. All 40 passed before and after the
corrections. The checks use direct calculations where practical and compare
delegated methods with the corresponding base R or boot result. Agreement on
these inputs establishes numerical agreement, not robustness to model
misspecification or correctness over every input.

Two output defects were reproduced before the fix:

- The display treated any `aov` fit as a one-way comparison and used the first
  term's p-value for a conclusion about equality of means. It now reports
  general ANOVA results by term without that conclusion. The `PlantGrowth`
  one-way result is unchanged.
- Summaries of nonconstant values on a scale of 1e-200 reported zero
  variance because the true variance could not be represented. They now ask
  users to rescale. Truly constant inputs continue to give zero variance.

The PR also corrects five independent-group help entries and clarifies
model checks, interval targets, planning assumptions and exploratory
comparisons. It does not add estimators or change defaults.

## Exact enumeration for binomial data

For sample sizes 1, 5, 10, 20, 50 and 100, enumerate every possible count
at each true probability from 0.001 to 0.999 in steps of 0.001. Add the
binomial probabilities for the counts whose interval contains the true
probability. The exact binomial test was checked at nine interior
probabilities per sample size by summing over its rejection set.

- The smallest Clopper–Pearson coverage on this grid was 95.04%. The
  exact binomial test's largest null rejection rate on its grid was 4.93%.
- At n = 10 and p = 0.983, the nominal 95% Wilson interval covered 84.24%
  of the time. Wilson is an approximation; this is not a numerical error.
- For Newcombe's interval, enumerate both counts at sample sizes (5, 10),
  (10, 10) and (20, 30), using the 81 pairs of rates formed from 0.01, 0.05,
  0.10, 0.25, 0.50, 0.75, 0.90, 0.95 and 0.99. At n1 = 5, n2 = 10,
  p1 = 0.95 and p2 = 0.05, coverage was 88.68%. This is a limitation of the
  approximation in that setting, not evidence that the code differs
  from the stated formula.

These are exact probabilities at the specified points, not Monte Carlo
estimates or a proof of minimum coverage over all parameter values.

## Simulation checks

For each listed population, generate 1,200 independent datasets of size
20 with true mean zero. The bootstrap uses 999 resamples per dataset;
percentile and BCa share the draws. The seed was 1998 with a distinct
L'Ecuyer-CMRG stream for each scenario. The t(3) population was divided
by the square root of three to give unit variance.

| Population | Student t | Percentile | BCa |
| --- | ---: | ---: | ---: |
| Normal | 95.4% | 92.3% | 92.8% |
| Centred exponential | 93.1% | 91.8% | 91.6% |
| Scaled t(3) | 94.8% | 90.1% | 86.7% |

Monte Carlo standard errors for these coverage estimates were 0.60 to
0.98 percentage points. For scaled t(3), BCa coverage minus t coverage was
−8.17 percentage points, with a paired Monte Carlo standard error of 0.79
percentage points. There were no failed intervals in this pilot. The BCa
calculation warned about extreme order statistics on two exponential and
six scaled t(3) datasets. These results do not rank methods for all
populations, sample sizes or bootstrap budgets.

A separate null simulation used 6,000 independent pairs of normal samples,
with sizes 8 and 30, equal means, and SDs 3 and 1 respectively. At a nominal
5% level, Welch rejected 5.58% (MCSE 0.30 percentage points) and the pooled
test rejected 24.82% (MCSE 0.56 points). This is a stress case for an
incorrect common-variance assumption, not a general estimate of either
method's performance.

## Reproduce

From the repository root, install the tree into a temporary library and use
that library for both scripts. Both scripts write to an existing output
directory. The registry check fails if any statistical function is missing
from the reference checks or if any reference check fails.

```sh
audit_dir="$(mktemp -d)"
mkdir "$audit_dir/lib" "$audit_dir/results"
R CMD INSTALL --library="$audit_dir/lib" .
R_LIBS_USER="$audit_dir/lib" Rscript .github/validation/statistical-framework/check-methods.R "$audit_dir/results"
R_LIBS_USER="$audit_dir/lib" Rscript .github/validation/statistical-framework/calibration.R "$audit_dir/results"
```

The output includes the complete coverage grid, Monte Carlo replication
records, paired comparisons, error and warning counts, and starting RNG
states. The scripts require only the installed package and its existing boot
dependency. The full experimental settings are fixed in the scripts.
The calibration script uses a serial path on Windows, with the same
scenario-specific RNG streams. Set `BAMBAGANACI_REPLAY_SERIAL=1` to use the
serial path on another platform.

The exact-candidate workflow runs the 40 reference checks and a shorter
calibration replay against an installation of the checked archive. The
short replay uses 60 datasets per bootstrap setting and 399 resamples per
dataset, so its estimated coverage is not comparable in precision with
the full run. It retains the exact binomial enumeration and records its
settings and outputs separately. It does not replace the results above.

## Teaching references

- Chi-Kuang Yeh, [STAT 8561: OLS inference](https://chikuang.github.io/teaching/2026F_stat8561/03_OLS_inference.html),
  [model comparisons](https://chikuang.github.io/teaching/2026F_stat8561/04.html)
  and [observation diagnostics](https://chikuang.github.io/teaching/2026F_stat8561/06.html).
- Chi-Kuang Yeh, [STAT 8670: Monte Carlo standard error](https://chikuang.github.io/teaching/2026F_stat8670/05-monte-carlo.html)
  and [bootstrap](https://chikuang.github.io/teaching/2026F_stat8670/07-resampling.html).
- Chi-Kuang Yeh, [STAT 8678: binomial inference](https://chikuang.github.io/course/stat8678/part2_4_1sample_proportion_test.html),
  [power](https://chikuang.github.io/course/stat8678/part2_7_power.html)
  and [two-sample design](https://chikuang.github.io/course/stat8678/part2_8_2sample_t.html).
- Chi-Kuang Yeh, [Topics of Statistical Learning: inference after selection](https://chikuang.github.io/teaching/statistical-learning/chapters/11-selective-inference.html).

## Scale and minimum supported R

The same exact candidate is also checked on R 4.2.0, the minimum supported
version. Wilcoxon tests with ties are checked against the installed
version of R: [R 4.6.0 added conditional exact inference with ties](https://cran.r-project.org/bin/windows/base/NEWS.R-4.6.2patched.html).
The tests retain the delegated default and check exact rank-sum results
against enumerated assignments when R uses the exact calculation.

Numerical checks cover a positive known-SD margin whose endpoints round to
the same value, and Pearson correlation calculations on very small or large
nonconstant inputs. A collapsed interval is rejected. When ordinary second
moments cannot safely be computed on the original scale, Pearson inference
uses affine rescaling without changing the target. Constancy is assessed
from the values themselves; rank correlations do not require that rescaling.

## Software verification patterns

The [STAT 8670 package rubric](https://chikuang.github.io/teaching/2026F_stat8670/Project-Package.html)
asks for reference, edge and invalid-input checks and for evidence tied to
the installed version. The reduced-model examples in
[SLSEdesign](https://chikuang.github.io/SLSEdesign/) and the quantitative checks in
[gtDesign](https://github.com/chikuang/gtDesign#example-equivalence-theorem-check-d-opt)
motivate testing identities, including the equality of the two-group F
statistic and the squared pooled t statistic. These are checks of the
existing methods, not additional methods.

The [FTSgof vignette](https://cran.r-project.org/web/packages/FTSgof/vignettes/FTSgof.html)
labels the target of each test. Here the display distinguishes sign,
rank and variance inference, and the checked paired binary analysis
shows its conditional null and states that no difference interval is
returned. The seeded workflow in [rtForecastEval](https://github.com/chikuang/rtForecastEval#readme)
motivates retaining the replay inputs, settings and output together.

## Package-wide teaching traceability

Inventory check at `5851f5afce9103653aa69f4f639496994c9e469a`: 47 exported functions, comprising the 40 statistical methods in the numerical reference record and seven interface/workflow exports. The statistical group mapping below covers each method exactly once. Course references identify applicable foundations; where notes do not cover a particular estimator (e.g. BCa, Newcombe or Fisher z), the package's documented method references and reference calculations remain authoritative. This is not a claim that every course topic was implemented or that Dr. Yeh reviewed or endorsed the package.

| Method family | Functions | Relevant teaching material | Conditions and interpretation |
| --- | --- | --- | --- |
| Descriptive statistics and Monte Carlo utilities | `describe_numeric`, `mean_se`, `mc_se`, `ci_width`, `ci_contains`, `covariance_estimate`, `correlation_estimate` | STAT 8561 mathematical-statistics appendix; STAT 8670 Ch. 5 | Finite representable quantities; independent draws for usual SE; coverage indicators and interval width do not establish coverage. |
| Mean and median intervals and tests | `mean_t_ci`, `mean_z_ci`, `median_ci`, `mean_difference_ci`, `paired_mean_ci`, `mean_test`, `two_mean_test`, `paired_mean_test` | STAT 8678 Chs. 5–7, 12 | Normal pivots are exact under their stated models; Welch is approximate; paired analysis uses independent within-pair differences; median order-statistic coverage is discrete. |
| Variance and standard deviation | `variance_ci`, `sd_ci`, `variance_ratio_ci`, `variance_test`, `variance_ratio_test` | STAT 8678 Ch. 9; normal-theory pivots | Chi-square and F reference distributions require normal sampling and positive variance; SD interval transforms variance limits. |
| Proportions and contingency tables | `proportion_ci`, `proportion_difference_ci`, `proportion_test`, `two_proportion_test`, `chisq_independence_test` | STAT 8678 Ch. 8; standard contingency-table theory | Exact binomial and approximate score procedures must be distinguished; independent groups, positive expected margins, sparse-count caveats. |
| Nonparametric and association inference | `sign_test`, `wilcoxon_one_test`, `wilcoxon_two_test`, `wilcoxon_paired_test`, `correlation_test`, `correlation_ci` | STAT 8678 Ch. 7; standard rank and correlation theory | Ties and zero differences affect ranks; signed rank needs symmetry for a location interpretation; rank-sum location interpretation needs additional shape assumptions; Fisher z is approximate. |
| Regression and ANOVA | `ols_fit`, `ols_coef_ci`, `ols_predict_ci`, `anova_oneway`, `anova_tukey` | STAT 8561 Chs. 2–6 | Full rank and residual degrees of freedom; model assumptions for exact inference; prediction vs mean response; term-specific interpretation and multiplicity. |
| Power and sample size | `mean_power`, `sample_size_mean` | STAT 8678 Ch. 11 | Planning assumptions, effect size, alpha, sample-size unit, noncentral t, first integer meeting the target. |
| Resampling | `bootstrap_mean_ci`, `compare_mean_ci` | STAT 8670 Chs. 5, 7; boot package references | Independent observations, finite resampling budget, degeneracy, shared resamples, BCa limitations, no retrospective method choice by interval width. |

Additional teaching links: [mathematical statistics](https://chikuang.github.io/teaching/2026F_stat8561/App_H-basic-mathematical-statistics.html), [statistical inference I](https://chikuang.github.io/course/stat8678/part2_1_intro_inference1.html), [statistical inference II](https://chikuang.github.io/course/stat8678/part2_2_intro_inference2.html), [one-sample nonparametric tests](https://chikuang.github.io/course/stat8678/part2_3_1sample_nonparametric_test.html), [variance problems](https://chikuang.github.io/course/stat8678/part2_5_sas_marco.html).

### Interface and checked-data workflow

The remaining seven exports are `bambagana`, `bambagana_analyse`, `bambagana_catalog`, `bambagana_check`, `bambagana_read`, `bambagana_sensitivity`, `bambagana_show`. They are not additional entries in the 40-method numerical reference record. Existing `tests/testthat/test-analysis-workflow.R`, interface/catalogue tests and release-audit tests cover CSV IDs, explicit missingness, exclusion reconciliation, paired direction, independent-group routing, seeded shared resampling, and consistency between checked and direct calls. The exact conditional McNemar calculation is exposed through the checked workflow, not as a standalone statistical export: the test conditions on discordant pairs and does not provide a paired risk-difference interval. The absence of discordance is not evidence of equivalence. Design declarations cannot establish independence from data alone. Sensitivity comparisons are descriptive unless an appropriate inferential procedure is specified.

### Scope of sign-off

The recorded 40-method reference checks and successful R-CMD-check and Exact CRAN candidate workflows (runs 49078687016 and 49078687043) apply to the audited commit above. The calibration experiments are targeted stress checks, not exhaustive coverage guarantees. Existing tests include multiple regression, rank deficiency, residual-variance degeneracy, transformed predictors, ANOVA term interpretation, and power integer minimality; the cars example is only one regression fixture. No estimator, public signature, default, dependency, release archive, or simulation result was changed in this traceability review. New methods such as mixed models, selective inference, robust covariance estimation, or additional resampling families would require a separate scope decision. Do not infer that the latest draft is a released or CRAN-accepted version.
