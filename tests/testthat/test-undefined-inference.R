test_that("undefined variance-based inference stops rather than returning NaN", {
  zero <- rep(0, 5)
  x <- 1:5
  expect_error(mean_test(zero), "positive, representable sample variation")
  expect_error(paired_mean_test(x, x), "positive, representable sample variation")
  expect_error(paired_mean_ci(x, x), "positive, representable sample variation")
  expect_error(two_mean_test(zero, zero), "variation in at least one group")
  expect_error(mean_difference_ci(zero, zero), "variation in at least one group")
  expect_error(variance_ratio_test(zero, zero), "positive, representable sample variation")
  expect_error(variance_ratio_ci(x, zero), "positive, representable sample variation")
  expect_error(variance_ratio_ci(zero, x), "positive, representable sample variation")
  expect_equal(two_mean_test(x, zero)$p.value, stats::t.test(x, zero)$p.value)
  expect_equal(mean_difference_ci(x, zero)$estimate, mean(x))
  expect_true(is.infinite(mean_test(x, alternative = "greater")$conf.int[2]))
  for (s in c(0, 10)) {
    expect_error(proportion_difference_ci(s, 10, s, 10), "legacy interval is undefined")
    expect_equal(proportion_ci(s, 10, method = "exact")$estimate, s / 10)
  }
})

test_that("correlation, ranks, and ANOVA give clear diagnostics with no information", {
  x <- 1:5
  zero <- rep(0, 5)
  expect_error(correlation_test(x, zero), "constant variable")
  expect_error(correlation_ci(x, zero), "constant variable")
  expect_error(wilcoxon_one_test(zero), "No nonzero differences")
  expect_error(wilcoxon_paired_test(x, x), "No nonzero paired differences")
  expect_error(wilcoxon_two_test(zero, zero), "No rank variation")
  g <- rep(c("a", "b"), each = 5)
  expect_error(anova_oneway(rep(c(0, 1), each = 5), g), "within-group variation")
  a <- stats::aov(rep(0, 10) ~ g)
  expect_error(anova_tukey(a), "residual variation")
  expect_equal(wilcoxon_two_test(x, x + 2, exact = FALSE)$p.value,
               stats::wilcox.test(x, x + 2, exact = FALSE)$p.value)
})

test_that("paired differences of representable integers use double precision", {
  x <- c(2147483647L, 100L, 600L, 1200L)
  y <- c(-1L, 90L, 580L, 1100L)
  direct <- stats::t.test(as.double(x) - as.double(y))
  expect_equal(paired_mean_test(x, y)$p.value, direct$p.value)
  expect_equal(unname(confint(paired_mean_ci(x, y))[1, ]), as.numeric(direct$conf.int))
})
