paired_fixture <- function() data.frame(
  person = rep(sprintf("%02d", 1:4), 2),
  visit = rep(c("before", "after"), each = 4),
  score = c(50, 60, 70, 80, 52, 61, 73, 84)
)
check_fixture <- function(d, missing = "error") bambagana_check(
  d, "paired_mean", "score", id = "person", time = "visit",
  occasions = c("before", "after"), missing = missing
)

test_that("CSV preserves leading zero IDs and paired inference matches the direct call", {
  fixture <- paired_fixture()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(fixture, path, row.names = FALSE)
  imported <- bambagana_read(path)
  expect_identical(imported$data$person[1L], "01")
  z <- bambagana_analyse(check_fixture(imported), "paired_t")
  reference <- paired_mean_ci(fixture$score[5:8], fixture$score[1:4])
  expect_equal(z$result$paired_t, reference)
  expect_equal(z$table$estimate, 2.5)
  expect_equal(c(z$table$lower, z$table$upper),
               c(0.445739743239, 4.554260256761), tolerance = 1e-10)
  shuffled <- bambagana_analyse(check_fixture(fixture[c(5:8, 4:1), ]), "paired_t")
  expect_equal(shuffled$table, z$table)
  expect_identical(z$audit$contrast, "after minus before")
  expect_false(grepl("^(?:/|[A-Z]:)", z$audit$source, perl = TRUE))
  expect_equal(z$audit$used, z$audit$read - z$audit$excluded)
})

test_that("incomplete pairs require an explicit choice and are counted", {
  fixture <- paired_fixture()
  expect_error(check_fixture(fixture[-8, ]), "Incomplete")
  incomplete <- check_fixture(fixture[-8, ], "omit")
  expect_equal(incomplete$audit$used, 6)
  expect_equal(incomplete$audit$excluded, 1)
  expect_equal(incomplete$audit$incomplete_pairs, 1)
  fixture$score[8] <- NA_real_
  expect_equal(check_fixture(fixture, "omit")$audit$excluded, 2)
  expect_error(check_fixture(rbind(fixture, fixture[1, ])), "Duplicate")
  fixture$person[1] <- NA_character_
  expect_error(check_fixture(fixture, "omit"), "Missing participant")
  expect_error(bambagana_check(data.frame(x = 1:4), "one_mean", "x",
                                  sampling = "clustered"), "does not support")
  expect_error(bambagana_check(data.frame(x = c("1", "2")), "one_mean", "x"), "finite numeric")
})

test_that("default and declared CSV missing codes agree with data-frame omission", {
  d <- paired_fixture()
  d$score[8] <- NA_real_
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(d, path, row.names = FALSE)
  expect_error(check_fixture(path), "1 with both visits but a missing outcome")
  reference <- bambagana_analyse(check_fixture(d, "omit"), "paired_t")
  from_csv <- bambagana_analyse(check_fixture(path, "omit"), "paired_t")
  expect_identical(from_csv$table, reference$table)
  expect_identical(from_csv$audit$exclusion_counts, reference$audit$exclusion_counts)
  expect_identical(from_csv$audit$csv_missing_codes, c("", "NA"))
  utils::write.csv(d, path, row.names = FALSE, na = "MISSING")
  expect_error(check_fixture(path, "omit"), "nonnumeric")
  input <- bambagana_read(path, na_strings = "MISSING")
  expect_identical(input$data$person[1L], "01")
  expect_identical(bambagana_analyse(check_fixture(input, "omit"), "paired_t")$table,
                   reference$table)
  expect_error(bambagana_read(path, na_strings = NA_character_), "without missing values")
  expect_error(bambagana_read(d, na_strings = "MISSING"), "for CSV files")
})

test_that("CSV missing codes do not silently remove declared categories or valid IDs", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  d <- paired_fixture()
  d$person[d$person == "04"] <- "NA"
  utils::write.csv(d, path, row.names = FALSE)
  expect_error(check_fixture(path, "omit"), "Missing participant ID")
  checked <- check_fixture(bambagana_read(path, na_strings = character()))
  expect_equal(checked$audit$n, c(pairs = 4L))
  d$person[1] <- NA_character_
  utils::write.csv(d, path, row.names = FALSE)
  expect_error(check_fixture(path, "omit"), "Missing participant ID")
  writeLines(c("group,event", "NA,NA", "NA,no", "B,NA", "B,no", "B,"), path)
  checked <- bambagana_check(path, "independent_proportions", "event", group = "group",
    groups = c("NA", "B"), event = "NA", non_event = "no", missing = "omit")
  expect_equal(checked$audit$n, c(group_1 = 2L, group_2 = 2L))
  expect_equal(checked$audit$exclusion_counts, c(inclusion_rule = 0L, missing_outcome = 1L))
  expect_equal(bambagana_analyse(checked, "newcombe")$table$estimate, 0)
})

test_that("pair and row exclusions are separate and reconcile without overlap", {
  fixture <- rbind(paired_fixture(), data.frame(
    person = "05", visit = c("before", "after"), score = c(90, 95)
  ))
  fixture <- fixture[-5, ]           # Participant 01 has no follow-up.
  fixture$score[c(1, 5)] <- NA_real_  # Orphan outcome and a matched missing outcome.
  check <- function(data, missing) bambagana_check(
    data, "paired_mean", "score", id = "person", time = "visit",
    occasions = c("before", "after"), missing = missing, include = data$person != "05",
    inclusion_rule = "Exclude flagged participant"
  )
  expect_error(check(fixture, "error"),
               "1 missing a visit; 1 with both visits but a missing outcome")
  fit <- bambagana_analyse(check(fixture, "omit"), "paired_t")
  audit <- fit$audit
  expect_equal(audit$excluded_pairs, c(missing_visit = 1L, missing_outcome = 1L))
  expect_equal(audit$exclusion_counts,
               c(inclusion_rule = 2L, missing_visit = 1L, missing_outcome = 2L))
  expect_equal(audit$incomplete_pairs, sum(audit$excluded_pairs))
  expect_equal(audit$excluded_after_rule, 3)
  expect_equal(audit$excluded, sum(audit$exclusion_counts))
  expect_equal(audit$read, audit$used + audit$excluded)
  expect_equal(audit$n, c(pairs = 2))
  expect_equal(fit$table$estimate, 3.5)
  shuffled <- check(fixture[rev(seq_len(nrow(fixture))), ], "omit")
  expect_equal(shuffled$audit$exclusion_counts, audit$exclusion_counts)
  expect_equal(shuffled$audit$excluded_pairs, audit$excluded_pairs)
})

test_that("independent data routes match the existing analysis functions", {
  d <- data.frame(g = rep(c("A", "B"), each = 4),
                  score = c(1, 6, 8, 9, 3, 4, 7, 9),
                  y = c(0, 1, 0, 1, 1, 1, 0, 0))
  m <- bambagana_analyse(bambagana_check(d, "independent_means", "score",
      group = "g", groups = c("B", "A")), "welch", compare = "pooled")
  direct <- mean_difference_ci(d$score[5:8], d$score[1:4])
  expect_equal(coef(m$result$welch), coef(direct))
  expect_equal(confint(m$result$welch), confint(direct))
  expect_identical(attr(m$result$welch, "console_groups")$Group, c("B", "A"))
  expect_warning(p <- bambagana_analyse(bambagana_check(d, "independent_proportions", "y",
      group = "g", groups = c("A", "B"), event = 1, non_event = 0),
      "newcombe", compare = "legacy"), "approximation")
  expect_equal(p$result$newcombe, proportion_difference_ci(2, 4, 2, 4, method = "newcombe"))
  individual <- bambagana_analyse(bambagana_check(d, "one_proportion", "y",
      event = 1, non_event = 0), "wilson", compare = "exact")
  expect_equal(individual$result$wilson, proportion_ci(4, 8))
  expect_error(bambagana_check(d, "one_proportion", "y", event = 1), "distinct")
})

test_that("sparse score intervals are nondegenerate, signed and bounded", {
  z <- proportion_difference_ci(0, 10, 0, 10, method = "newcombe")
  u <- qnorm(.975)^2 / (10 + qnorm(.975)^2)
  expect_equal(c(z$lower, z$upper), c(-u, u))
  w <- proportion_difference_ci(2, 10, 7, 12, method = "newcombe")
  r <- proportion_difference_ci(7, 12, 2, 10, method = "newcombe")
  expect_equal(c(w$lower, w$upper), -c(r$upper, r$lower))
  expect_true(w$lower >= -1 && w$upper <= 1)
  expect_error(proportion_difference_ci(0, 10, 0, 10), "use method = 'newcombe'")
  expect_error(proportion_difference_ci(10, 10, 10, 10), "use method = 'newcombe'")
  expect_error(two_proportion_test(0, 10, 0, 10), "undefined")
  expect_error(two_proportion_test(10, 10, 10, 10), "undefined")
})

test_that("paired binary tests use discordance and do not mislabel an interval", {
  d <- data.frame(i = rep(1:6, 2), w = rep(c("pre", "post"), each = 6),
                  y = c(1, 0, 0, 0, 1, 1, 0, 1, 1, 1, 1, 1))
  check <- function(d) bambagana_check(d, "paired_proportion", "y", id = "i",
       time = "w", occasions = c("pre", "post"), event = 1, non_event = 0)
  z <- bambagana_analyse(check(d), "exact_mcnemar", alpha = 0.01)
  expect_equal(z$table$p.value, stats::binom.test(3, 4)$p.value)
  expect_equal(z$table$estimate, 2 / 6)
  expect_equal(z$table$discordant_pairs, 4)
  expect_true(is.na(z$table$lower) && is.na(z$table$upper))
  expect_identical(z$table$decision, "do not reject")
  d$y[7:12] <- d$y[1:6]
  uninformative <- bambagana_analyse(check(d), "exact_mcnemar", alpha = 0.05)
  expect_identical(uninformative$table$status, "no discordant pairs")
  expect_true(is.na(uninformative$table$decision))
})

test_that("comparison shares draws and plotting does not change results or randomness", {
  d <- data.frame(x = c(1, 2, 3, 4, 6, 10, 13, 15, 18, 27))
  a <- bambagana_check(d, "one_mean", "x")
  set.seed(91)
  previous <- .Random.seed
  z <- bambagana_analyse(a, "t", compare = c("percentile", "basic"), B = 500, seed = 23)
  expect_identical(previous, .Random.seed)
  reference <- local({
    set.seed(23)
    compare_mean_ci(d$x, B = 500, methods = c("t", "percentile", "basic"))
  })
  expect_equal(z$table$lower, reference$lower)
  expect_equal(z$table$upper, reference$upper)
  expect_true(z$audit$bootstrap$shared_resamples)
  expect_identical(z$audit$bootstrap$engine, "boot::boot")
  expect_identical(z$result$basic$bootstrap_means, z$result$percentile$bootstrap_means)
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  before <- serialize(z, NULL)
  plotted <- plot(z, xlab = "Score points", ylab = "Method", xlim = c(0, 25))
  expect_error(plot(z, type = "l"), "controls type and yaxt")
  grDevices::dev.off()
  expect_true(file.info(file)$size > 0)
  unlink(file)
  expect_identical(serialize(plotted, NULL), before)
})

test_that("seeded workflow method results have a stable shape and do not depend on comparators", {
  values <- c(1, 2, 3, 4, 6, 10, 13, 15, 18, 27)
  checked <- bambagana_check(data.frame(x = values), "one_mean", "x")
  alone <- bambagana_analyse(checked, "percentile", B = 500, seed = 23)
  with_t <- bambagana_analyse(checked, "percentile", compare = "t", B = 500, seed = 23)
  both <- bambagana_analyse(checked, "basic", compare = c("percentile", "t"), B = 500, seed = 23)
  expect_s3_class(alone$result$percentile, "bootmean_ci")
  expect_identical(alone$result$percentile, with_t$result$percentile)
  expect_identical(alone$result$percentile, both$result$percentile)
  expect_false(alone$audit$bootstrap$shared_resamples)
  expect_false(with_t$audit$bootstrap$shared_resamples)
  expect_true(both$audit$bootstrap$shared_resamples)
  expect_identical(with_t$result$t, mean_t_ci(values))
  expect_identical(with_t$result$t, both$result$t)
  extreme <- bambagana_check(data.frame(x = values * 1e150), "one_mean", "x")
  scaled <- bambagana_analyse(extreme, "percentile", compare = "basic", B = 500, seed = 23)
  expect_true(scaled$result$percentile$diagnostics$rescaled)
  expect_equal(scaled$result$percentile$bootstrap_means / 1e150,
               alone$result$percentile$bootstrap_means)
  expect_equal(scaled$result$percentile$bootstrap_se / 1e150, alone$result$percentile$bootstrap_se)
})

test_that("interval and test controls cannot be silently ignored", {
  checked <- bambagana_check(data.frame(x = 1:7), "one_mean", "x")
  expect_error(bambagana_analyse(checked, "t", alpha = 0.01), "not to an interval")
  expect_error(bambagana_sensitivity(checked, checked, "t", alpha = 0.01), "not to an interval")
  d <- data.frame(id = rep(1:4, 2), visit = rep(c("a", "b"), each = 4),
                  y = c(0L, 0L, 0L, 1L, 1L, 1L, 0L, 0L))
  ch <- function(...) bambagana_check(d, "paired_proportion", "y", id = "id",
    time = "visit", occasions = c("a", "b"), event = 1L, non_event = 0L, ...)
  a <- ch()
  b <- ch(include = d$id != 4L, inclusion_rule = "Exclude the prespecified fourth pair")
  expect_error(bambagana_analyse(a, "exact_mcnemar", conf = 0.99), "does not apply")
  expect_error(bambagana_sensitivity(a, b, "exact_mcnemar", conf = 0.99), "does not apply")
  expect_equal(bambagana_sensitivity(a, b, "exact_mcnemar", alpha = 0.01)$table$threshold,
               c(0.01, 0.01))
})

test_that("optional reporting thresholds do not alter existing result objects", {
  z <- mean_test(1:10, 3)
  out <- capture.output(y <- bambagana_show(z, alpha = 0.01))
  expect_true(any(grepl("1% level", out, fixed = TRUE)))
  expect_identical(y, z)
  quiet <- capture.output(bambagana_show(z, alpha = NULL))
  expect_false(any(grepl("Conclusion:", quiet, fixed = TRUE)))
  expect_error(bambagana_show(z, alpha = 1), "alpha")
})

test_that("preflight reports the legacy boundary and rejects malformed input", {
  d <- data.frame(g = rep(c("one", "two"), each = 10), event = 0L)
  checked <- bambagana_check(d, "independent_proportions", "event",
    group = "g", groups = c("one", "two"), event = 1L, non_event = 0L)
  expect_identical(checked$methods$eligible, c(TRUE, FALSE))
  expect_match(checked$methods$reason[2L], "Zero pooled margin")
  expect_error(bambagana_analyse(checked, "legacy"), "eligible")
  expect_gt(bambagana_analyse(checked, "newcombe")$table$upper, 0)
  missing_header <- tempfile(fileext = ".csv")
  on.exit(unlink(missing_header))
  writeLines(c("id,outcome", "01,1,2"), missing_header)
  expect_error(bambagana_read(missing_header), "same number of fields")
  expect_error(bambagana_check(data.frame(id = c("a", "a"), y = 1:2),
                "one_mean", "y", id = "id"), "unique")
})

test_that("preflight shows sparse legacy cautions before running either method", {
  check <- function(n, events) {
    d <- data.frame(group = rep(c("A", "B"), n),
      event = c(rep(c(1, 0), c(events[1L], n[1L] - events[1L])),
                rep(c(1, 0), c(events[2L], n[2L] - events[2L]))))
    bambagana_check(d, "independent_proportions", "event", group = "group",
      groups = c("A", "B"), event = 1, non_event = 0)
  }
  for (events in list(c(1, 4), c(9, 36))) {
    # Pooled expected counts in the smaller group are one and nine.
    checked <- check(c(10, 40), events)
    expect_identical(checked$methods$eligible, c(TRUE, TRUE))
    expect_match(checked$methods$reason[2L], "expected cell count is below 5")
    expect_false(grepl("Caution", checked$methods$reason[1L], fixed = TRUE))
    expect_warning(bambagana_analyse(checked, "legacy"), "approximation")
  }
  boundary <- check(c(10, 40), c(5, 20))
  expect_identical(boundary$methods$reason[2L], "Input checks passed for the declared design")
  complete <- check(c(10, 40), c(10, 40))
  expect_identical(complete$methods$eligible, c(TRUE, FALSE))
  expect_match(complete$methods$reason[2L], "Zero pooled margin")
})

test_that("enumeration reproduces the sparse independent-binomial comparison", {
  n <- 10L; truth <- .01 - .05
  totals <- c(legacy = 0, newcombe = 0)
  for (s1 in 0:n) for (s2 in 0:n) {
    mass <- dbinom(s1, n, .01) * dbinom(s2, n, .05)
    # Benchmark the historic implementation, including its two degenerate margins.
    old <- suppressWarnings(stats::prop.test(c(s1, s2), c(n, n))$conf.int)
    modern <- proportion_difference_ci(s1, n, s2, n, method = "newcombe")
    totals["legacy"] <- totals["legacy"] + mass * (old[1] <= truth && truth <= old[2])
    totals["newcombe"] <- totals["newcombe"] + mass *
      (modern$lower <= truth && truth <= modern$upper)
  }
  expect_equal(unname(totals), c(0.458453994621, 0.999873974778), tolerance = 1e-10)
})

test_that("the legacy two-means display has one verdict at the requested level", {
  x <- 1:5; y <- x + 2.6
  output <- testthat::capture_messages(
    z <- bambagana("test two means", x, y, conf = .99))
  expect_equal(z$p.value, .03161781156453, tolerance = 1e-12)
  expect_equal(sum(grepl("Conclusion:", output, fixed = TRUE)), 1L)
  expect_true(any(grepl("Insufficient evidence that the population means differ at the 1% level", output)))
  expect_false(any(grepl("at the 5% level", output, fixed = TRUE)))
  expect_false(any(grepl("Conclusion:", capture.output(bambagana_show(z)), fixed = TRUE)))
})

test_that("sensitivity records different samples without exposing row identities", {
  d <- paired_fixture()
  x <- check_fixture(d)
  y <- bambagana_check(d, "paired_mean", "score", id = "person",
    time = "visit", occasions = c("before", "after"),
    include = d$person != "04", inclusion_rule = "Exclude flagged pair")
  out <- bambagana_sensitivity(x, y, "paired_t")
  expect_identical(x$audit$input_fingerprint, y$audit$input_fingerprint)
  expect_identical(unname(out$retained_rows), c(6L, 2L, 0L))
  expect_equal(out$table$rows_used, c(8, 6))
  expect_equal(out$table$rows_excluded, c(0, 2))
  expect_equal(unname(out$change["estimate"]), -.5)
  expect_true(all(nzchar(x$methods$assumptions)))
  expect_false("retained_rows" %in% names(out$primary$audit))
  d$score[8] <- 90
  expect_error(bambagana_sensitivity(x, check_fixture(d), "paired_t"), "same input data")
  expect_error(bambagana_check(d, "paired_mean", "score", id = "person",
    time = "visit", occasions = c("before", "after"), include = d$person != "04"),
    "inclusion rule")
})

test_that("Newcombe bounds agree with independent score inversion across designs", {
  grid <- data.frame(s1 = c(0, 0, 2, 10, 4, 7, 19, 110),
                     n1 = c(10, 10, 11, 10, 12, 25, 20, 500),
                     s2 = c(0, 2, 3, 10, 20, 14, 29, 190),
                     n2 = c(10, 17, 13, 10, 32, 25, 30, 1000))
  for (i in seq_len(nrow(grid))) for (cl in c(.90, .95, .99)) {
    z <- grid[i, ]; p <- z$s1/z$n1; q <- z$s2/z$n2
    a <- suppressWarnings(stats::prop.test(z$s1, z$n1, conf.level = cl,
                                           correct = FALSE)$conf.int)
    b <- suppressWarnings(stats::prop.test(z$s2, z$n2, conf.level = cl,
                                           correct = FALSE)$conf.int)
    ref <- p - q + c(-sqrt((p - a[1])^2 + (b[2] - q)^2),
                     sqrt((a[2] - p)^2 + (q - b[1])^2))
    res <- proportion_difference_ci(z$s1, z$n1, z$s2, z$n2, cl, method = "newcombe")
    expect_equal(c(res$lower, res$upper), ref, tolerance = 1e-12)
  }
})

test_that("checked estimates print the contrast and sample without empty test fields", {
  d <- data.frame(id = rep(1:4, 2), visit = rep(c("before", "after"), each = 4),
    score = c(50, 60, 70, 80, 52, 61, 73, 84))
  z <- bambagana_analyse(bambagana_check(d, "paired_mean", "score",
    id = "id", time = "visit", occasions = c("before", "after")), "paired_t")
  original <- serialize(z, NULL)
  old <- options(width = 56)
  on.exit(options(old), add = TRUE)
  out <- capture.output(returned <- print(z))
  expect_true(all(nchar(out, type = "width") <= 56))
  expect_match(out[1], "Mean change in score", fixed = TRUE)
  expect_true(any(grepl("Contrast: after minus before", out, fixed = TRUE)))
  expect_true(any(grepl("Sample: 4 pairs", out, fixed = TRUE)))
  expect_true(any(grepl("95% confidence interval", out, fixed = TRUE)))
  expect_false(any(grepl("p.value|threshold|<NA>", out)))
  expect_identical(serialize(returned, NULL), original)
})

test_that("checked proportions distinguish percent, percentage points and no test", {
  singles <- bambagana_check(data.frame(event = c(1, 1, 0, 0, 0)),
    "one_proportion", "event", event = 1, non_event = 0)
  p <- bambagana_analyse(singles, "wilson")
  expect_true(any(grepl("confidence interval (%)", capture.output(print(p)), fixed = TRUE)))
  expect_equal(p$table$estimate, 0.4)
  d <- data.frame(id = rep(1:4, 2), visit = rep(c("before", "after"), each = 4),
    event = c(0, 0, 1, 1, 0, 0, 1, 1))
  checked <- function(data) bambagana_check(data, "paired_proportion", "event",
    id = "id", time = "visit", occasions = c("before", "after"), event = 1, non_event = 0)
  zero <- bambagana_analyse(checked(d), "exact_mcnemar", alpha = .01)
  before <- capture.output(print(zero))
  expect_true(any(grepl("No discordant pairs; no informative test", before, fixed = TRUE)))
  expect_false(any(grepl("P-value:", before, fixed = TRUE)))
  expect_equal(zero$table$p.value, 1)
  d$event[5] <- 1
  z <- bambagana_analyse(checked(d), "exact_mcnemar", alpha = .01)
  out <- capture.output(print(z))
  expect_true(any(grepl("Observed change: 25 percentage points", out, fixed = TRUE)))
  expect_true(any(grepl("P-value: 1", out, fixed = TRUE)))
  expect_true(any(grepl("At alpha = 0.01: do not reject", out, fixed = TRUE)))
  expect_equal(z$table$estimate, 0.25)
})

test_that("the compact interval plot restores graphics settings and rejects panes too small to label", {
  values <- c(1, 2, 3, 4, 6, 10, 13, 15, 18, 27)
  z <- bambagana_analyse(bambagana_check(data.frame(score = values), "one_mean", "score"),
    "t", compare = c("normal", "percentile", "basic", "bca"), B = 2000, seed = 1998)
  original <- serialize(z, NULL)
  draw <- function(width, height, fn) {
    file <- tempfile(fileext = ".pdf")
    grDevices::pdf(file, width = width, height = height)
    on.exit({ grDevices::dev.off(); unlink(file) }, add = TRUE)
    fn()
  }
  draw(2.4, 1.8, function() {
    old <- graphics::par(c("mar", "mgp", "tcl"))
    expect_no_warning(returned <- plot(z))
    expect_identical(graphics::par(c("mar", "mgp", "tcl")), old)
    expect_identical(serialize(returned, NULL), original)
  })
  draw(1.2, 1.0, function() {
    expect_error(plot(z), "Plot pane is too small")
  })
})
