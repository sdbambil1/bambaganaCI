# bambaganaCI release notes

## 0.3.9

- Show the quantity estimated, sample size, confidence level and contrast direction in checked summaries. The underlying numerical tables, return classes and interfaces are unchanged.
- Label interval plots with the confidence level and sample size. Keep method labels visible in smaller panes and mark zero on difference plots when it is in view.
- Report general ANOVA results by term. Reserve the one-way group comparison for a genuine one-factor fit.
- Detect unrepresentable interval limits and variance underflow. Rescale extreme finite values when needed for Pearson correlation. Check tied Wilcoxon results against the installed version of R.
- Distinguish a confidence interval for a mean response from a prediction interval for one new observation. Clarify assumptions in the worked examples and help pages.
- Set the minimum R version to 4.2.0 and cite Efron and Tibshirani's bootstrap book by ISBN.

## 0.3.8

- Added Shudeshna Nandy to the package author list.
- Added checks for data frames and CSV files. Users specify the column roles, and paired records are matched by participant ID and occasion.
- Flagged sparse expected counts before users select the legacy two-proportion interval. Reported missing visits and missing outcomes separately in paired-data audits.
- Used the default or supplied CSV missing-value codes. Kept declared categories, rejected missing participant IDs and recorded the missing-value rules.
- Added messages for inputs that give undefined tests or intervals. When a pooled margin is zero, the legacy two-proportion interval stops. The Newcombe interval remains available.
- Returned results in a named list when comparing methods. Recorded when bootstrap methods share resamples and when reporting arguments apply.
- Added executable help examples for the four checked-workflow functions and `compare_mean_ci()`.
- Added an exact conditional test for paired binary outcomes, a Newcombe option for independent proportion differences, and an explicit diagnostic for undefined two-proportion chi-square tests.
- Added method comparisons, result tables, interval plots and audit records. The existing direct analysis functions remain available.
- Made the threshold used for printed test conclusions configurable.
- Allowed comparisons of specified inclusion rules on the same data. Recorded the assumptions for each method, the settings and a fingerprint of the input.
- Used one significance threshold for mean-test display and omitted a verdict when no threshold was supplied to the general formatter.

## 0.3.7

- Corrected binomial interval references to distinguish Wilson, exact Clopper-Pearson, and comparative literature.
- Made the help and methods commands respect `display = FALSE`. The visibility of returned results now matches the help page.
- Converted three remaining hand-maintained help topics to roxygen-generated documentation.
- Added targeted regression tests for discovery, visibility, binomial endpoints and invalid inputs. Existing numerical methods and simulation evidence are unchanged.

## 0.3.6

- Consolidated the public dispatcher without changing its statistical methods or exported API.
- Aligned author roles, installed help, and release documentation.
- Added suppressible-output regression coverage and documentation regeneration checks.
- Added macOS checks and a PDF manual build. Checked the release archive on R-devel and recorded its SHA-256 checksum.

## 0.3.5 (CRAN resubmission candidate)

- Added methodological DOI references to the package `DESCRIPTION` in response to CRAN review.
- Made informational output from `bambagana()` suppressible with `suppressMessages()` while retaining `display = FALSE` and the original statistical results.
- Updated output regression tests and verified the revised archive on Linux; GitHub Actions checks also passed on Ubuntu and Windows.
- No changes to statistical calculations or exported function names.

## 0.3.4

- Prepared documentation and packaging for CRAN review.
- Corrected version and installation information.
- Updated function documentation and release notes.
- Preserved the existing statistical implementations.

## 0.3.3

- Made all 40 statistical functions available through `bambagana()`.
- Added readable aliases and a complete function inventory with formal argument names.
- Preserved the 40 statistical implementations, 43 exports, and existing commands.

## 0.3.2

- Added readable descriptive statistics through `bambagana("describe", x)`.
- Standardised how proportions and differences between proportions are displayed. Their units were unchanged.
- For two-sample mean tests, added a description of the observed difference and a separate statement of the test conclusion.
- Preserved the numerical methods, return objects, and existing public API.

## 0.3.1

- Improved `bambagana()` with contextual input validation and
  examples in error messages.
- Added automatic console presentation for common analyses.
- Added `display = FALSE` for programmatic use without printing.
- Preserved original statistical result objects and calculations.
- Documented the simple interface in the README and vignette.
- Added regression tests for input messages, display behaviour and numerical agreement.

## 0.3.0

- Expanded the package to 40 statistical functions.
- Added `bambagana_catalog()` for searching methods by task.
- Improved the getting-started vignette and method guidance.
- Expanded documentation of bootstrap assumptions,
  numerical reliability, and empirical coverage limitations.
- Added permanent BCa regression tests against
  `boot::boot()` and `boot::boot.ci()`.
- Verified BCa reference agreement for normal,
  exponential, and Student t(3) samples.
- Documented the 4,000-dataset bootstrap coverage study.
- Preserved the existing statistical implementations,
  bootstrap defaults, and established method interfaces.
- Completed a full package build and check during
  development with no errors, warnings, or notes.

## 0.1.1

- Expanded validation and constant-data printing tests.
- Added safeguards in printing and interval comparisons.
- Clarified resampling and numerical limitations in the README.
- Removed obsolete development test scripts.

## 0.1.0

- Initial `bambaganaCI` release, providing percentile, basic, normal, BCa,
  and Student's t confidence intervals for a population mean.
