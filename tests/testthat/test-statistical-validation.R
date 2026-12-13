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

test_that("the two-group ANOVA reduces to a squared pooled t statistic", {
  x <- c(12, 14, 18, 21, 29, 30)
  y <- c(9, 11, 14, 22, 19, 25, 17)
  groups <- rep(c("first", "second"), lengths(list(x, y)))
  f <- summary(anova_oneway(c(x, y), groups))[[1L]]
  t <- two_mean_test(x, y, var_equal = TRUE)
  expect_equal(f[["F value"]][1L], unname(t$statistic)^2)
  expect_equal(f[["Pr(>F)"]][1L], t$p.value)
})

test_that("recoding a group reference leaves estimable fitted means unchanged", {
  plants <- datasets::PlantGrowth
  original <- ols_fit(weight ~ group, plants)
  recoded <- plants
  recoded$group <- stats::relevel(recoded$group, ref = "trt2")
  alternative <- ols_fit(weight ~ group, recoded)
  expect_false(identical(names(stats::coef(original)), names(stats::coef(alternative))))
  expect_equal(unname(stats::fitted(original)), unname(stats::fitted(alternative)))
  at <- data.frame(group = c("ctrl", "trt1", "trt2"))
  expect_equal(ols_predict_ci(original, at), ols_predict_ci(alternative, at))
})

test_that("changing measurement origin and units transforms mean but not scale pivots", {
  x <- c(3, 5, 8, 9, 10, 15)
  y <- c(4, 6, 7, 8, 11, 13)
  for (level in c(.90, .95)) {
    mean_bounds <- function(z) c(z$estimate, z$lower, z$upper)
    expect_equal(mean_bounds(mean_t_ci(40 + 2 * x, level)),
                 40 + 2 * mean_bounds(mean_t_ci(x, level)))
    expect_equal(mean_bounds(variance_ratio_ci(40 + 2 * x, 40 + 2 * y, level)),
                 mean_bounds(variance_ratio_ci(x, y, level)))
  }
})

test_that("rank and variance tests show different inferential targets", {
  text <- function(x) paste(capture.output(bambagana_show(x)), collapse = "\n")
  x <- c(-3, -1, 0, 1, 2, 5)
  y <- c(1, 2, 4, 6, 8, 10)
  expect_match(text(sign_test(x)), "equally likely among non-ties", fixed = TRUE)
  expect_match(text(wilcoxon_one_test(x, exact = FALSE)), "symmetric deviations", fixed = TRUE)
  expect_match(text(wilcoxon_two_test(x, y, exact = FALSE)),
               "common-shape shift model", fixed = TRUE)
  expect_match(text(variance_test(x)), "Population variance", fixed = TRUE)
  expect_match(text(variance_ratio_test(x, y)), "Ratio of population variances", fixed = TRUE)
})

test_that("paired binary results print their null without implying a risk-difference interval", {
  d <- data.frame(id = rep(1:4, 2), visit = rep(c("before", "after"), each = 4),
                  response = c("yes", "no", "no", "yes", "yes", "yes", "yes", "no"))
  q <- bambagana_check(d, design = "paired_proportion", outcome = "response",
                       id = "id", time = "visit", occasions = c("before", "after"),
                       event = "yes", non_event = "no")
  result <- bambagana_analyse(q, method = "exact_mcnemar")
  text <- paste(capture.output(print(result)), collapse = "\n")
  expect_match(text, "equally likely among discordant pairs", fixed = TRUE)
  expect_match(text, "No confidence interval for the paired proportion difference", fixed = TRUE)
  expect_true(all(is.na(result$table$lower)))
  expect_true(all(is.na(result$table$upper)))
})
