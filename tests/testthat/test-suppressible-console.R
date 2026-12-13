test_that("bambagana dispatches console summaries via messages, never stdout", {
  scores <- c(65, 72, 68, 75, 70, 78, 74, 69)
  after <- scores + c(1, 3, 1, 4, 2, 3, -1, 1)
  reg <- data.frame(score = scores, week = seq_along(scores))
  calls <- list(
    function() bambagana("methods"),
    function() bambagana("all functions"),
    function() bambagana("describe", scores),
    function() bambagana("confidence interval", scores),
    function() bambagana("compare means", after, scores),
    function() bambagana("test mean", scores, mu = 70),
    function() bambagana("test two means", after, scores),
    function() bambagana("proportion", c(40, 100)),
    function() bambagana("compare proportions", c(40, 100), c(25, 100)),
    function() bambagana("standard error", scores),
    function() bambagana("sign test", c(-2, -1, 0, 2, 4, 5)),
    function() bambagana("regression", score ~ week, data = reg),
    function() bambagana("anova", scores, rep(c("A", "B"), each = 4))
  )

  for (run in calls) {
    messages <- character()
    stdout <- utils::capture.output(value <- withCallingHandlers(run(),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }))
    expect_length(stdout, 0L)
    expect_true(length(messages) > 0L && any(nzchar(trimws(messages))))
    stdout <- utils::capture.output(result <- suppressMessages(run()))
    expect_length(stdout, 0L)
    expect_identical(result, value)
  }
})

test_that("suppression preserves warnings and the structured result contract", {
  scores <- c(65, 72, 68, 75, 70, 78, 74, 69)
  quiet <- utils::capture.output(
    x <- bambagana("confidence interval", scores, display = FALSE)
  )
  expect_length(quiet, 0L)
  expect_identical(x, mean_t_ci(scores))
  expect_true(withVisible(bambagana("confidence interval", scores,
                                    display = FALSE))$visible)
  expect_warning(
    expect_length(utils::capture.output(
      result <- suppressMessages(bambagana("compare proportions",
                                           c(1, 20), c(2, 20)))
    ), 0L),
    "approximation may be incorrect"
  )
  expect_s3_class(result, "bambagana_interval")
})

test_that("calculation is quiet and explicit display still prints cleanly", {
  scores <- c(65, 72, 68, 75, 70, 78, 74, 69)
  quiet <- utils::capture.output(suppressMessages({
    catalog <- bambagana_catalog()
    x <- proportion_ci(40, 100)
    path <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(score = scores), path, row.names = FALSE)
    input <- bambagana_read(path)
    unlink(path)
    checked <- bambagana_check(input, "one_mean", "score")
    result <- bambagana_analyse(checked, "t")
    table <- as.data.frame(x)
    invisible(NULL)
  }))
  expect_length(quiet, 0L)
  expect_equal(table$estimate, 0.4)
  expect_output(print(x), "Wilson confidence interval")
  expect_output(bambagana_show(x), "Estimate: 40%", fixed = TRUE)
  expect_output(print(result), "95% confidence interval")
  expect_equal(nrow(catalog), 40)
})
