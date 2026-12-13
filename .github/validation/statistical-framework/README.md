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
dependency. The experimental settings are fixed in the scripts.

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
