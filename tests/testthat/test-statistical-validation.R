test_that("ANOVA display reserves the one-way conclusion for a grouped model", {
  one <- anova_oneway(PlantGrowth$weight, PlantGrowth$group)
  msg <- paste(capture.output(bambagana_show(one, alpha = .05)), collapse = "\n")
  expect_match(msg, "One-way ANOVA", fixed = TRUE)
  expect_match(msg, "population means are not all equal", fixed = TRUE)

  multi <- stats::aov(mpg ~ factor(cyl) + factor(am), data = mtcars)
  trend <- stats::aov(mpg ~ wt, data = mtcars)
  for (model in list(multi, trend)) {
    msg <- paste(capture.output(bambagana_show(model, alpha = .05)), collapse = "\n")
    expect_match(msg, "tests by model term", fixed = TRUE)
    expect_false(grepl("One-way ANOVA|population means are not all equal", msg))
  }
})

test_that("summary does not report zero variance for nonconstant underflowed data", {
  expect_error(describe_numeric(c(1, 2, 4) * 1e-200), "underflow")
  expect_equal(describe_numeric(rep(1e-200, 3))$variance, 0)
  expect_equal(describe_numeric(c(1, 2, 4))$variance, stats::var(c(1, 2, 4)))
})

test_that("binomial interval boundary and exact coverage match the reference model", {
  at_zero <- proportion_ci(0, 10, method = "exact")
  expect_equal(at_zero$upper, 1 - 0.025^(1 / 10))
  z2 <- stats::qnorm(.975)^2
  expect_equal(proportion_ci(0, 10, method = "wilson")$upper, z2 / (10 + z2))
  p <- seq(.01, .99, .01)
  for (n in c(5, 10, 20)) {
    ci <- vapply(0:n, function(k) {
      ans <- proportion_ci(k, n, method = "exact")
      c(ans$lower, ans$upper)
    }, numeric(2))
    prob <- outer(0:n, p, function(k, theta) stats::dbinom(k, n, theta))
    covered <- outer(ci[1, ], p, "<=") & outer(ci[2, ], p, ">=")
    expect_true(all(colSums(prob * covered) >= .95 - 1e-12))
  }
})

test_that("individual prediction adds residual variance to mean-response uncertainty", {
  model <- ols_fit(dist ~ speed, data = datasets::cars)
  at <- data.frame(speed = 20)
  mean_ci <- ols_predict_ci(model, at, interval = "confidence")
  new_pi <- ols_predict_ci(model, at, interval = "prediction")
  expect_equal(mean_ci, stats::predict(model, at, interval = "confidence"))
  expect_equal(new_pi, stats::predict(model, at, interval = "prediction"))
  expect_equal(mean_ci[, "fit"], new_pi[, "fit"])
  expect_gt(new_pi[, "upr"] - new_pi[, "lwr"], mean_ci[, "upr"] - mean_ci[, "lwr"])
})
