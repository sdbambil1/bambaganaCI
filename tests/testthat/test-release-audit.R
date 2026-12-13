test_that("regression cannot borrow data from the formula environment", {
  x <- 1:4
  d <- data.frame(x = x, y = c(2, 6, 7, 11))
  expect_error(ols_fit(y ~ x, d["y"]), "data must contain.*x")
  model <- ols_fit(y ~ log(x), d)
  expect_error(ols_predict_ci(model, data.frame(unrelated = x)),
               "newdata must contain.*x")
  ref <- stats::lm(y ~ log(x), d)
  expect_equal(ols_predict_ci(model, d["x"]),
               stats::predict(ref, d["x"], interval = "confidence"))
  expect_equal(stats::coef(ols_fit(y ~ ., d)), stats::coef(stats::lm(y ~ ., d)))
  expect_equal(stats::coef(ols_fit(y ~ I(x^2), d)),
               stats::coef(stats::lm(y ~ I(x^2), d)))
})

test_that("classical intervals require nonzero, representable residual variance", {
  for (response in list(rep(0, 4), 2 * (1:4) + 3)) {
    model <- ols_fit(y ~ x, data.frame(x = 1:4, y = response))
    expect_s3_class(model, "lm")
    expect_error(ols_coef_ci(model), "positive, representable residual variance")
    expect_error(ols_predict_ci(model, data.frame(x = 2)),
                 "positive, representable residual variance")
    expect_error(ols_predict_ci(model, data.frame(x = 2), interval = "prediction"),
                 "positive, representable residual variance")
  }
})

test_that("binomial, sign and t displays use the right parameter labels", {
  b <- proportion_test(7, 10)
  expect_output(bambagana_show(b), "Number of successes:[[:space:]]+7")
  expect_output(bambagana_show(b), "Number of trials:[[:space:]]+10")
  expect_false(any(grepl("Degrees of freedom", capture.output(bambagana_show(b)))))
  expect_output(bambagana_show(mean_test(1:5)), "Degrees of freedom:[[:space:]]+4")
  expect_output(bambagana_show(mean_test(1:5)), "t-statistic:[[:space:]]+")
  s <- sign_test(c(-1, 0, 0, 1, 2, 3))
  ref <- stats::binom.test(3, 4)
  expect_identical(class(s), "htest")
  expect_identical(s$estimate, ref$estimate)
  expect_identical(s$conf.int, ref$conf.int)
  expect_identical(s$p.value, ref$p.value)
  target <- "probability of a positive sign among non-tied observations"
  expect_output(bambagana_show(s), paste0("Estimate (", target, ")"), fixed = TRUE)
  expect_output(bambagana_show(s), paste0("Confidence interval (", target, ")"), fixed = TRUE)
  expect_output(print(s), target, fixed = TRUE)
  expect_message(bambagana("sign test", c(-1, 0, 0, 1, 2, 3)), target)
})

test_that("Pearson perfect fits, constants and insufficient pairs are distinguished", {
  for (x in list(1:4, 1:5)) {
    expect_error(correlation_ci(x, 2 * x), "reaches \\+1.*Fisher-z")
    expect_error(correlation_ci(x, 100 - 2 * x), "reaches -1.*Fisher-z")
    expect_error(correlation_test(x, 2 * x), "reaches \\+1.*Pearson t statistic")
  }
  expect_error(correlation_ci(1:4, rep(1, 4)), "constant variable")
  expect_error(correlation_test(1:2, 2:1), "Pearson correlation test requires at least 3")
  expect_error(correlation_ci(1:3, c(1, 3, 2)), "Pearson correlation interval requires at least 4")
  expect_s3_class(correlation_test(1:2, 2:1, method = "kendall"), "htest")
  expect_equal(correlation_ci(1:4, c(1, 2, 3, 3.99))$upper,
               unname(stats::cor.test(1:4, c(1, 2, 3, 3.99))$conf.int[2L]))
})

test_that("power planning finds the first integer meeting the target", {
  target <- 0.908885
  p <- sample_size_mean(2, power = target)
  expect_equal(p$n, 6)
  expect_gte(p$achieved_power, target)
  expect_lt(mean_power(p$n - 1, 2)$power, target)
  expect_equal(sample_size_mean(15)$n, 2)
  expect_error(sample_size_mean(1e-10), "cannot be represented as a whole number")
  # When the solver lands on a whole-number boundary, do not over-round.
  expect_equal(sample_size_mean(2, power = mean_power(5, 2)$power)$n, 5)
})

test_that("CSV blank records are rejected without losing blank fields or quoted newlines", {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  utils::write.csv(data.frame(score = c(1, NA, 4)), f, na = "", row.names = FALSE)
  expect_error(bambagana_read(f), "blank record.*NA")
  writeLines(c("id,score", "01,1", "02,", "03,4"), f)
  input <- bambagana_read(f)
  expect_equal(nrow(input$data), 3L)
  expect_error(bambagana_check(input, "one_mean", "score"), "Missing outcomes")
  checked <- bambagana_check(input, "one_mean", "score", missing = "omit")
  expect_equal(checked$audit$read, 3)
  expect_equal(checked$audit$used, 2)
  expect_equal(checked$audit$excluded, 1)
  writeLines(c("note,score", '"two lines', "", 'with a break",1', "ordinary,4"), f)
  input <- bambagana_read(f)
  expect_equal(input$data$note, c("two lines\n\nwith a break", "ordinary"))
  expect_equal(bambagana_check(input, "one_mean", "score")$audit$read, 2L)
})

test_that("the friendly interface forwards interval methods and preserves contrast order", {
  a <- c(2, 20); b <- c(0, 20)
  expect_equal(bambagana("compare proportions", a, b, method = "newcombe", display = FALSE),
               proportion_difference_ci(2, 20, 0, 20, method = "newcombe"))
  expect_equal(bambagana("compare proportions", c(40, 100), c(25, 100), display = FALSE),
               proportion_difference_ci(40, 100, 25, 100))
  before <- c(50, 60, 70, 80); after <- c(52, 61, 73, 84)
  expect_equal(bambagana("paired", after, before, display = FALSE)$estimate, 2.5)
  expect_equal(bambagana("paired", before, after, display = FALSE)$estimate, -2.5)
})

test_that("invalid inputs identify the argument and the applicable requirement", {
  expect_error(two_mean_test(1:6, c(1, NA)), "y contains missing.*at least 2")
  expect_error(paired_mean_test(c(1, Inf), 1:2), "x contains non-finite")
  expect_error(mean_se(1), "x must contain at least 2")
  expect_error(anova_oneway(1:4, as.list(rep(c("A", "B"), each = 2))),
               "group must be a vector with one nonmissing")
  expect_error(wilcoxon_one_test(1:5, exact = "yes"), "exact must be NULL, TRUE or FALSE")
  expect_error(wilcoxon_two_test(1:5, 3:7, exact = "yes"), "exact must be NULL, TRUE or FALSE")
  expect_error(wilcoxon_paired_test(1:5, c(2, 3, 5, 8, 13), exact = "yes"),
               "exact must be NULL, TRUE or FALSE")
  expect_s3_class(wilcoxon_one_test(1:5, exact = NULL), "htest")
})

test_that("display methods keep units, assumptions, details and unrounded results", {
  p <- proportion_ci(40, 100)
  expect_identical(capture.output(bambagana_show(p)), capture.output(print(p)))
  expect_output(bambagana_show(p), "Estimate: 40%", fixed = TRUE)
  expect_output(bambagana_show(p), "Assumptions:", fixed = TRUE)
  expect_equal(as.data.frame(p)$estimate, 0.4)
  m <- mean_t_ci(1:5)
  expect_output(bambagana_show(m, details = TRUE), "Degrees of freedom: 4", fixed = TRUE)
  expect_output(bambagana_show(m, details = TRUE), "Assumptions:", fixed = TRUE)
  expect_no_error(capture.output(print(m, digits = 22)))
  expect_error(print(p, digits = 23), "digits must")
  expect_equal(unname(coef(m)), m$estimate)
  expect_equal(as.numeric(confint(m)), c(m$lower, m$upper))
  test <- mean_test(1:5)
  expect_equal(test$p.value, stats::t.test(1:5)$p.value)
})
