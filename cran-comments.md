# CRAN resubmission: bambaganaCI 0.3.8

## Response to the previous review

1. Method references in DESCRIPTION use the author–year format with DOIs in angle brackets, written as <doi:...> with no intervening space. All seven DOI records were checked against the works cited and resolve.
2. bambagana() sends its console summary as messages. Users can omit it with display = FALSE or suppressMessages(). Warnings and errors remain visible. Direct printing is confined to explicit display and print methods. Regression tests check these distinctions.

## Other changes

The package checks data frames and CSV files against a specified design, matches paired records by participant ID and occasion, and records exclusions. The direct vector, count and formula interfaces are unchanged. The release adds the Newcombe option for independent proportion differences and an exact conditional test for paired binary outcomes.

Shudeshna Nandy has been added as an author. The maintainer is unchanged. The minimum supported R version is 4.2.2.

## Check results

Source archive: bambaganaCI_0.3.8.tar.gz
Source commit: 499dc3f0c7f71c0ea47e58a60a1b5117f38234f3
Tarball SHA-256: 691a99c9d7498746ae8c6aaf2f4f394b23ec4c6a129f117fcbccfdfbcf4d42f9

Exact-archive checks with remote incoming checks enabled reported 0 errors, 0 warnings and 1 note ("New submission") on Linux, Windows and macOS with R 4.6.2, and on Linux with R-devel. The note is expected because the package is not yet on CRAN.

A full local R CMD check --as-cran on Linux with R 4.5.0, including the PDF and HTML manuals, returned Status: OK. Remote incoming checks ran in CI. All 125 tests and 1,032 assertions passed on R 4.2.2 and R 4.5.0.

Check logs: https://github.com/sdbambil1/bambaganaCI/actions/runs/49072506482
Archive: https://github.com/sdbambil1/bambaganaCI/releases/download/v0.3.8/bambaganaCI_0.3.8.tar.gz
