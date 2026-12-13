# bambaganaCI — Release Notes

## 0.3.8

- Added Shudeshna Nandy to the package author list.
- Added a checked workflow for data frames and CSV files, with declared column roles and participant matching by ID and occasion.
- Flagged sparse expected counts before users select the legacy two-proportion interval. Reported missing visits and missing outcomes separately in paired-data audits.
- Recognised default and declared CSV missing codes without silently changing declared categories or accepting missing participant IDs. Kept missing-value rules in the audit.
- Diagnosed undefined classical tests and intervals instead of returning missing p-values or degenerate limits on zero-information inputs. The legacy two-proportion interval now stops at zero pooled margins; the Newcombe interval remains available.
- Kept a stable named list of method results under comparison, labelled shared bootstrap resamples accurately, and clarified which reporting controls apply to intervals and tests.
- Added executable help examples for the four checked-workflow functions and `compare_mean_ci()`.
- Added an exact conditional test for paired binary outcomes, a Newcombe option for independent proportion differences, and an explicit diagnostic for undefined two-proportion chi-square tests.
- Added method comparisons, result tables, interval plots and audit records. The existing direct analysis functions remain available.
- Made the threshold used for printed test conclusions configurable.
- Compared explicit inclusion rules on the same dataset and retained method-specific assumptions, reproducibility metadata and input fingerprints.
- Used one significance threshold for mean-test display and omitted a verdict when no threshold was supplied to the general formatter.

## 0.3.7

- Corrected binomial interval references to distinguish Wilson, exact Clopper-Pearson, and comparative literature.
- Made help and methods honor `display = FALSE`, and aligned result visibility with the documented statistical interface.
- Converted three remaining hand-maintained help topics to roxygen-generated documentation.
- Added targeted regression tests for discovery, visibility, binomial endpoints and invalid inputs. Existing numerical methods and simulation evidence are unchanged.

## 0.3.6

- Consolidated the public dispatcher without changing its statistical methods or exported API.
- Aligned author roles, installed help, and release documentation.
- Added suppressible-output regression coverage and documentation regeneration checks.
- Extended CI to macOS and PDF manual generation; added exact-archive release and R-devel validation with SHA-256 provenance.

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

- Extended the beginner-facing `bambagana()` interface to every exported statistical function.
- Added readable aliases and a complete function inventory with formal argument names.
- Preserved the 40 statistical implementations, 43 exports, and existing commands.



## 0.3.2

- Added readable descriptive statistics through `bambagana("describe", x)`.
- Standardized the beginner-facing proportion and proportion-difference displays while preserving units.
- Added an interpretation of the observed difference and inferential evidence for two-sample mean tests.
- Preserved the numerical methods, return objects, and existing public API.


## 0.3.1

- Improved `bambagana()` with contextual input validation and
  examples in error messages.
- Added automatic console presentation for common analyses.
- Added `display = FALSE` for programmatic use without printing.
- Preserved original statistical result objects and calculations.
- Documented the simple interface in the README and vignette.
- Added regression tests for input guidance, display behavior,
  and numerical equivalence.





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
- Removed obsolete development test scripts from the maintained source.


## 0.1.0

- Initial `bambaganaCI` release, providing percentile, basic, normal, BCa,
  and Student's t confidence intervals for a population mean.




