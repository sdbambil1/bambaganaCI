
.bc_console_label <- function(expr, fallback) {
  if (!is.symbol(expr)) return(fallback)
  label <- gsub('_', ' ', as.character(expr), fixed = TRUE)
  paste0(toupper(substr(label, 1, 1)), substring(label, 2))
}

.bc_console_groups <- function(x, y, first, second) {
  data.frame(
    Group = c(.bc_console_label(first, 'group 1'),
              .bc_console_label(second, 'group 2')),
    Observations = c(length(x), length(y)),
    Average = c(mean(x), mean(y))
  )
}

.bc_original_two_mean_test <- two_mean_test
.bc_original_mean_difference_ci <- mean_difference_ci

two_mean_test <- function(x, y, mu = 0, alternative = 'two.sided',
                          conf = 0.95, var_equal = FALSE) {
  result <- .bc_original_two_mean_test(
    x, y, mu, alternative, conf, var_equal
  )
  attr(result, 'console_groups') <- .bc_console_groups(
    x, y, substitute(x), substitute(y)
  )
  class(result) <- c('bambagana_comparison_test', class(result))
  result
}

mean_difference_ci <- function(x, y, conf = 0.95, var_equal = FALSE) {
  result <- .bc_original_mean_difference_ci(x, y, conf, var_equal)
  attr(result, 'console_groups') <- .bc_console_groups(
    x, y, substitute(x), substitute(y)
  )
  class(result) <- c('bambagana_comparison_ci', class(result))
  result
}

.bc_console_print <- function(x, digits) {
  groups <- attr(x, "console_groups")
  fmt <- function(v) format(v, digits = digits, trim = TRUE)
  display <- groups
  display$Average <- fmt(groups$Average)

  cat("COMPARISON OF MEANS\n\n")
  print(display, row.names = FALSE)
  cat("\nDifference (", groups$Group[1L], " minus ", groups$Group[2L], "): ",
      fmt(x$estimate), "\n", sep = "")
  cat(fmt(100 * x$conf), "% confidence interval: [",
      fmt(x$lower), ", ", fmt(x$upper), "]\n", sep = "")
  cat("Method: ", x$method, "\n", sep = "")
  cat("Assumptions: ", x$assumptions, "\n", sep = "")
  cat("For technical details, use print(result, details = TRUE).\n")
  invisible(x)
}

#' @export
#' @noRd
print.bambagana_comparison_test <- function(x, digits = 4L, details = FALSE, ...) {
  .bc_display_details(details)
  .bc_display_digits(digits)
  if (details) NextMethod("print", digits = digits, ...)
  else bambagana_show(x, digits = digits)
  invisible(x)
}

#' @export
#' @noRd
print.bambagana_comparison_ci <- function(x, digits = 4L, details = FALSE, ...) {
  .bc_display_details(details)
  .bc_display_digits(digits)
  if (details) NextMethod("print", digits = digits, ...)
  else .bc_console_print(x, digits)
  invisible(x)
}
