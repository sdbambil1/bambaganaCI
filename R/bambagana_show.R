# Shared validation for display only; numerical objects are never rounded.
.bc_display_digits <- function(digits) {
  if (!is.numeric(digits) || is.complex(digits) || length(digits) != 1L ||
      !is.finite(digits) || digits != floor(digits) || digits < 1L || digits > 22L)
    stop("digits must be a whole number between 1 and 22.", call. = FALSE)
}

.bc_display_details <- function(details, null_default = FALSE) {
  if (is.null(details) && null_default) return(FALSE)
  if (!is.logical(details) || length(details) != 1L || is.na(details))
    stop("details must be TRUE or FALSE.", call. = FALSE)
  details
}

# Private interactive renderer. The dispatcher captures this output before
# using it as a message.
.bc_show_table <- function(x) {
  print(x, row.names = FALSE, right = FALSE)
  invisible(x)
}

#' Display a statistical result
#'
#' Print a result without changing its stored values. Use `capture.output()`
#' to collect this display as text. [bambagana()] emits its summaries as
#' messages that can be suppressed.
#' @param result A statistical result object.
#' @param details Logical. Show the original technical output.
#' @param digits Number of significant digits, from 1 to 22.
#' @param title Optional character heading.
#' @param alpha Optional significance threshold. NULL omits the test verdict.
#' @return The original result, returned invisibly.
#' @details Supports confidence intervals, hypothesis tests, linear models,
#' analysis of variance, numeric estimates and the method catalogue.
#'
#' Standard R print methods are not overwritten. Statistical calculations
#' and original result structures are unchanged.
#'
#' Set `alpha` to give a test conclusion at that significance level. Omit it
#' to display the p-value without a decision. The test is not recalculated.
#' @examples
#' x <- c(65, 72, 68, 75, 70, 78, 74, 69, 73, 76)
#' result <- mean_t_ci(x)
#' bambagana_show(result)
#' bambagana_show(result, details = TRUE)
#' @export
bambagana_show <- function(result, details = FALSE,
                           digits = 4L, title = NULL, alpha = NULL) {

  if (!is.null(alpha)) .bc_scalar(alpha, "alpha", probability = TRUE)
  level_text <- if (!is.null(alpha)) paste0(format(100 * alpha, trim = TRUE), "%")

  .bc_display_details(details)
  .bc_display_digits(digits)

  if (!is.null(title) &&
      (!is.character(title) || length(title) != 1L ||
       is.na(title) || !nzchar(title))) {
    stop("title must be NULL or a nonempty string.")
  }

  number <- function(z) {
    if (length(z) != 1L || is.na(z)) return("NA")
    if (is.infinite(z)) {
      return(if (z > 0) "Inf" else "-Inf")
    }
    format(signif(as.numeric(z), digits),
           trim = TRUE, scientific = FALSE)
  }

  p_value <- function(p) {
    if (length(p) != 1L || is.na(p)) return("NA")
    if (p < 0.0001) return("< 0.0001")
    sprintf("%.4f", p)
  }

  interval <- function(lower, upper) {
    paste0("[", number(lower), ", ", number(upper), "]")
  }

  field <- function(label, value) {
    cat(sprintf("%-24s %s\n", paste0(label, ":"), value))
  }

  heading <- function(label) {
    label <- toupper(label)
    cat("\n", label, "\n", sep = "")
    cat(strrep("-", nchar(label)), "\n", sep = "")
  }

  if (inherits(result, "bambagana_interval")) {
    if (!is.null(title)) heading(title)
    return(invisible(print.bambagana_interval(result, digits)))
  }

  is_aov <- inherits(result, "aov")
  is_one_way <- FALSE
  if (is_aov) {
    trm <- stats::terms(result)
    classes <- attr(trm, "dataClasses", exact = TRUE)
    is_one_way <- length(attr(trm, "term.labels", exact = TRUE)) == 1L &&
      isTRUE(attr(trm, "intercept", exact = TRUE) == 1L) &&
      length(classes) == 2L &&
      classes[[2L]] %in% c("factor", "ordered", "character", "logical")
  }

  if (is.null(title)) {
    title <- if (is_aov) {
      if (is_one_way) "One-way ANOVA" else "Analysis of variance by model term"
    } else if (inherits(result, "lm")) {
      "Linear regression"
    } else if (inherits(result, "htest")) {
      result$method
    } else if (inherits(result, "bootmean_ci")) {
      "Bootstrap confidence interval"
    } else if (inherits(result, "mean_ci")) {
      "Confidence interval"
    } else if (is.data.frame(result) &&
               "function_name" %in% names(result)) {
      "Statistical method catalogue"
    } else {
      "Statistical result"
    }
  }

  heading(title)

  # Technical mode preserves standard object printing.
  if (details) {
    if (inherits(result, "aov") ||
        inherits(result, "lm")) {
      print(summary(result))
    } else if (
      inherits(result, "bambagana_comparison_test") ||
      inherits(result, "mean_ci")
    ) {
      print(result, digits = digits, details = TRUE)
    } else {
      print(result)
    }
    return(invisible(result))
  }

  # ANOVA must be checked before lm: aov inherits lm.
  if (inherits(result, "aov")) {

    tab <- summary(result)[[1L]]

    cat("\nAnalysis of variance:\n\n")

    values <- data.frame(
      Source = rownames(tab),
      Df = as.character(tab[["Df"]]),
      Sum_Sq = vapply(
        tab[["Sum Sq"]], number, character(1)
      ),
      Mean_Sq = vapply(
        tab[["Mean Sq"]], number, character(1)
      ),
      F = vapply(
        tab[["F value"]], function(z) {
          if (is.na(z)) "" else number(z)
        }, character(1)
      ),
      P_value = vapply(
        tab[["Pr(>F)"]], function(z) {
          if (is.na(z)) "" else p_value(z)
        }, character(1)
      ),
      check.names = FALSE
    )

    .bc_show_table(values)

    if (!is_one_way) {
      cat("\nThe table reports tests by model term, not a one-way comparison of means.\n")
      return(invisible(result))
    }

    p <- tab[["Pr(>F)"]][1L]

    cat("\n")
    field("F-statistic", number(tab[["F value"]][1L]))
    field("P-value", p_value(p))
    field("Method", "One-way ANOVA")

    if (!is.null(alpha) && is.finite(p)) {
      cat("\nConclusion: ")
      if (p <= alpha) {
        cat("Evidence that the population means",
            "are not all equal at the", level_text, "level.\n")
      } else {
        cat("Insufficient evidence that the population",
            "means differ at the", level_text, "level.\n")
      }
    }

    return(invisible(result))
  }

  # Regression
  if (inherits(result, "lm")) {

    s <- summary(result)
    coefs <- s$coefficients

    cat("\nCoefficient estimates:\n\n")

    values <- data.frame(
      Term = rownames(coefs),
      Estimate = vapply(
        coefs[, 1L], number, character(1)
      ),
      SE = vapply(
        coefs[, 2L], number, character(1)
      ),
      t = vapply(
        coefs[, 3L], number, character(1)
      ),
      P_value = vapply(
        coefs[, 4L], p_value, character(1)
      ),
      check.names = FALSE
    )

    .bc_show_table(values)

    cat("\nModel fit:\n")
    field("Observations", as.character(stats::nobs(result)))
    field("R-squared", number(s$r.squared))
    field("Adjusted R-squared", number(s$adj.r.squared))
    field("Residual SE", number(s$sigma))
    field("Residual df", as.character(result$df.residual))

    return(invisible(result))
  }

  # Hypothesis tests
  if (inherits(result, "htest")) {

    est <- result$estimate
    sign_test <- identical(result$method, "Sign test (ties at mu excluded)")
    sign_target <- "probability of a positive sign among non-tied observations"

    if (length(est)) {
      for (i in seq_along(est)) {
        label <- names(est)[i]

        if (length(label) == 0L || is.na(label) ||
            !nzchar(label)) {
          label <- paste("Estimate", i)
        }

        if (sign_test) label <- paste0("Estimate (", sign_target, ")")
        field(label, number(est[i]))
      }
    }

    if (length(est) == 2L &&
        grepl("Two Sample", result$method,
              ignore.case = TRUE)) {
      field("Difference (first - second)",
            number(est[1L] - est[2L]))
    }

    if (length(result$null.value)) {
      field("Null value",
            paste(vapply(result$null.value,
                         number, character(1)),
                  collapse = ", "))
    }

    if (length(result$alternative)) {
      field("Alternative", result$alternative)
    }

    if (length(result$conf.int) == 2L) {
      level <- attr(result$conf.int, "conf.level")

      if (!is.null(level)) {
        field("Confidence level",
              paste0(number(level * 100), "%"))
      }

      ci_label <- if (sign_test) paste0("Confidence interval (", sign_target, ")")
                  else "Confidence interval"
      field(ci_label, interval(result$conf.int[1L], result$conf.int[2L]))
    }

    named_fields <- function(values, fallback) {
      labels <- names(values)
      for (i in seq_along(values)) {
        label <- labels[i]
        if (!length(label) || is.na(label) || !nzchar(label)) label <- fallback
        label <- switch(label,
          t = "t-statistic",
          df = "Degrees of freedom",
          `num df` = "Numerator degrees of freedom",
          `denom df` = "Denominator degrees of freedom",
          paste0(toupper(substr(label, 1L, 1L)), substring(label, 2L)))
        field(label, number(values[i]))
      }
    }
    named_fields(result$statistic, "Test statistic")
    named_fields(result$parameter, "Parameter")

    field("P-value", p_value(result$p.value))
    field("Method", result$method)

    if (sign_test) {
      field("Null hypothesis", "Positive and negative signs are equally likely among non-ties.")
    } else if (grepl("Wilcoxon.*signed rank", result$method, ignore.case = TRUE)) {
      field("Location inference", "Assumes symmetric deviations, using within-pair differences for paired data.")
    } else if (grepl("Wilcoxon.*rank sum", result$method, ignore.case = TRUE)) {
      field("Location inference", "Independent groups; a median comparison needs a common-shape shift model.")
    } else if (identical(result$method, "Normal-model chi-square variance test")) {
      field("Test target", "Population variance; exact under independent normal sampling.")
    } else if (identical(result$method, "F test to compare two variances")) {
      field("Test target", "Ratio of population variances; exact for independent normal groups.")
    }

    if (!is.null(alpha) && is.finite(result$p.value)) {
      cat("\nConclusion: ")

      difference_test <- inherits(result, "bambagana_comparison_test") &&
        identical(result$alternative, "two.sided") &&
        length(result$null.value) == 1L && isTRUE(result$null.value == 0)
      target <- if (difference_test) "that the population means differ"
        else "against the null hypothesis"
      prefix <- if (result$p.value <= alpha) "Evidence"
        else "Insufficient evidence"
      cat(prefix, target, "at the", level_text, "level.\n")
    }

    return(invisible(result))
  }

  # Confidence intervals
  if (inherits(result, "mean_ci")) {

    if (!is.null(result$estimate)) {
      field("Estimate", number(result$estimate[1L]))
    }

    if (!is.null(result$lower) &&
        !is.null(result$upper)) {
      field("Confidence interval",
            interval(result$lower[1L],
                     result$upper[1L]))
    }

    if (!is.null(result$conf)) {
      field("Confidence level",
            paste0(number(result$conf[1L] * 100), "%"))
    }

    if (!is.null(result$standard_error)) {
      field("Standard error",
            number(result$standard_error))
    }

    if (!is.null(result$bootstrap_se)) {
      field("Bootstrap SE",
            number(result$bootstrap_se))
    }

    if (!is.null(result$n)) {
      field("Sample size", as.character(result$n))
    }

    if (!is.null(result$B)) {
      field("Bootstrap resamples", as.character(result$B))
    }

    if (!is.null(result$method)) {
      field("Method", as.character(result$method[1L]))
    }

    return(invisible(result))
  }

  # Function catalog
  if (is.data.frame(result) &&
      all(c("function_name", "category", "description") %in%
          names(result))) {

    field("Available methods", as.character(nrow(result)))

    categories <- unique(result$category)

    for (category in categories) {
      methods <- result$function_name[
        result$category == category
      ]

      cat("\n", category, " (", length(methods),
          ")\n", sep = "")

      cat(
        paste0("  ", methods, collapse = "\n"),
        "\n"
      )
    }

    return(invisible(result))
  }

  # Ordinary numeric estimates
  if (is.numeric(result) && length(result) == 1L) {
    field("Estimate", number(result))
    return(invisible(result))
  }

  # Other data frames and objects
  print(result)

  invisible(result)
}

