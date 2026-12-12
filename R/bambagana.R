# Console output helpers. Statistical calculations and returned objects are unchanged.
# Informational output uses message() and can be suppressed with suppressMessages().
.bc_emit <- function(..., sep = " ") {
  values <- paste(..., sep = sep, collapse = sep)
  message(sub("\n$", "", values))
  invisible(NULL)
}

.bc_emit_print <- function(x, ...) {
  lines <- utils::capture.output(print(x, ...))
  if (length(lines)) message(paste(lines, collapse = "\n"))
  invisible(x)
}

.bc_emit_view <- function(expr) {
  lines <- utils::capture.output(force(expr))
  if (length(lines)) message(paste(lines, collapse = "\n"))
  invisible(NULL)
}


# bambaganaCI simple input interface v1
# Usability revision: contextual errors and automatic display.

.bc_core_bambagana <- function(task, x = NULL, y = NULL, ...,
                      conf = 0.95, display = TRUE) {

  available <- c(
    "describe",
    "mean",
    "compare means",
    "paired",
    "proportion",
    "compare proportions",
    "bootstrap",
    "test mean",
    "test two means",
    "regression",
    "anova",
    "correlation"
  )

  fail <- function(message, example = NULL) {
    if (!is.null(example)) {
      message <- paste0(
        message,
        "\nExample: ",
        example
      )
    }
    stop(message, call. = FALSE)
  }

  if (!is.character(task) ||
      length(task) != 1L ||
      is.na(task) ||
      !nzchar(trimws(task))) {
    fail(
      "Provide one analysis name.",
      "bambagana('mean', scores)"
    )
  }

  task <- tolower(trimws(task))
  task <- gsub("[_-]+", " ", task)
  task <- gsub("[[:space:]]+", " ", task)

  aliases <- c(
    "descriptive statistics" = "describe",
    "descriptives" = "describe",
    "summary" = "describe",
    "mean ci" = "mean",
    "two means" = "compare means",
    "mean difference" = "compare means",
    "paired mean" = "paired",
    "paired ci" = "paired",
    "proportion ci" = "proportion",
    "two proportions" = "compare proportions",
    "proportion difference" = "compare proportions",
    "bootstrap mean" = "bootstrap",
    "mean test" = "test mean",
    "one sample test" = "test mean",
    "two mean test" = "test two means",
    "two sample test" = "test two means",
    "linear regression" = "regression",
    "one way anova" = "anova",
    "cor" = "correlation"
  )

  if (task %in% names(aliases)) {
    task <- unname(aliases[[task]])
  }

  if (task %in% c("help", "methods")) {

    if (!display) return(invisible(available))

    .bc_emit("\nBAMBAGANACI - AVAILABLE ANALYSES\n")
    .bc_emit("--------------------------------\n")

    examples <- c(
      "describe" =
        "bambagana('describe', scores)",
      "mean" =
        "bambagana('mean', scores)",
      "compare means" =
        "bambagana('compare means', group_A, group_B)",
      "paired" =
        "bambagana('paired', before, after)",
      "proportion" =
        "bambagana('proportion', c(65, 100))",
      "compare proportions" =
        paste0(
          "bambagana('compare proportions', ",
          "c(65, 100), c(45, 100))"
        ),
      "bootstrap" =
        "bambagana('bootstrap', scores, B = 999)",
      "test mean" =
        "bambagana('test mean', scores, mu = 70)",
      "test two means" =
        "bambagana('test two means', group_A, group_B)",
      "regression" =
        "bambagana('regression', salary ~ experience, data = df)",
      "anova" =
        "bambagana('anova', scores, treatment)",
      "correlation" =
        "bambagana('correlation', group_A, group_B)"
    )

    for (name in names(examples)) {
      .bc_emit(
        sprintf("\n%-21s %s\n", name, examples[[name]])
      )
    }

    .bc_emit(
      "\nFor proportions, c(65, 100) means ",
      "65 successes out of 100 trials.\n",
      sep = ""
    )

    .bc_emit(
      "Use display = FALSE to suppress console output.\n"
    )

    return(invisible(available))
  }

  if (!(task %in% available)) {
    fail(
      paste0(
        "Unknown analysis: '", task, "'. ",
        "Run bambagana('methods') to see available analyses."
      ),
      "bambagana('mean', scores)"
    )
  }

  if (is.null(x)) {
    fail(
      paste0("Missing input data for '", task, "'."),
      switch(
        task,
        "regression" =
          "bambagana('regression', y ~ x, data = df)",
        "proportion" =
          "bambagana('proportion', c(65, 100))",
        "compare proportions" =
          paste0(
            "bambagana('compare proportions', ",
            "c(65, 100), c(45, 100))"
          ),
        "bambagana('mean', scores)"
      )
    )
  }

  if (!is.numeric(conf) ||
      length(conf) != 1L ||
      !is.finite(conf) ||
      conf <= 0 || conf >= 1) {
    fail(
      "conf must be a single number between 0 and 1.",
      "bambagana('mean', scores, conf = 0.99)"
    )
  }

  if (!is.logical(display) ||
      length(display) != 1L ||
      is.na(display)) {
    fail(
      "display must be TRUE or FALSE.",
      "bambagana('mean', scores, display = FALSE)"
    )
  }

  extra <- list(...)

  if (length(extra)) {
    nm <- names(extra)

    if (is.null(nm) ||
        anyNA(nm) ||
        any(!nzchar(nm)) ||
        anyDuplicated(nm)) {
      fail(
        "Additional options must have unique names.",
        "bambagana('bootstrap', scores, B = 999)"
      )
    }
  }

  allowed <- switch(
    task,
    "describe" = character(),
    "mean" = character(),
    "compare means" = "var_equal",
    "paired" = character(),
    "proportion" = "method",
    "compare proportions" = "correct",
    "bootstrap" = c("B", "method"),
    "test mean" = c("mu", "alternative"),
    "test two means" = c("mu", "alternative", "var_equal"),
    "regression" = "data",
    "anova" = character(),
    "correlation" = "method"
  )

  unknown <- setdiff(names(extra), allowed)

  if (length(unknown)) {
    message <- paste0(
      "Unsupported option for '", task, "': ",
      paste(unknown, collapse = ", "), "."
    )

    if (length(allowed)) {
      message <- paste0(
        message,
        "\nAllowed options: ",
        paste(allowed, collapse = ", "), "."
      )
    } else {
      message <- paste0(
        message,
        "\nThis analysis has no additional options."
      )
    }

    fail(message)
  }

  count_pair <- function(z, label) {

    valid <- is.numeric(z) &&
      length(z) == 2L &&
      all(is.finite(z)) &&
      all(z == floor(z)) &&
      z[1L] >= 0 &&
      z[2L] > 0 &&
      z[1L] <= z[2L]

    if (!valid) {
      fail(
        paste0(
          label,
          " must contain successes followed by trials. ",
          "Successes cannot exceed trials."
        ),
        "c(65, 100)"
      )
    }

    unname(z)
  }

  second_group <- function() {

    if (is.null(y)) {

      example <- switch(
        task,
        "compare means" =
          "bambagana('compare means', group_A, group_B)",
        "paired" =
          "bambagana('paired', before, after)",
        "compare proportions" =
          paste0(
            "bambagana('compare proportions', ",
            "c(65, 100), c(45, 100))"
          ),
        "test two means" =
          "bambagana('test two means', group_A, group_B)",
        "anova" =
          "bambagana('anova', scores, treatment)",
        "correlation" =
          "bambagana('correlation', group_A, group_B)"
      )

      fail("This analysis requires two inputs.", example)
    }
  }

  if (task %in% c("describe", "mean", "bootstrap", "test mean") &&
      !is.null(y)) {
    fail(
      "This analysis uses one data vector; remove the second input."
    )
  }

  # All calculations are delegated to existing functions.

  result <- switch(
    task,

    "describe" = describe_numeric(x),

    "mean" = do.call(
      mean_t_ci,
      c(list(x = x, conf = conf), extra)
    ),

    "compare means" = {
      second_group()
      do.call(
        mean_difference_ci,
        c(list(x = x, y = y, conf = conf), extra)
      )
    },

    "paired" = {
      second_group()
      if (length(x) != length(y)) {
        fail(
          "Paired samples must have the same length.",
          "bambagana('paired', before, after)"
        )
      }
      do.call(
        paired_mean_ci,
        c(list(x = x, y = y, conf = conf), extra)
      )
    },

    "proportion" = {
      if (!is.null(y)) {
        fail(
          "A single proportion needs only one count pair.",
          "bambagana('proportion', c(65, 100))"
        )
      }

      counts <- count_pair(x, "Proportion input")

      do.call(
        proportion_ci,
        c(
          list(
            successes = counts[1L],
            trials = counts[2L],
            conf = conf
          ),
          extra
        )
      )
    },

    "compare proportions" = {
      second_group()

      a <- count_pair(x, "Group 1")
      b <- count_pair(y, "Group 2")

      do.call(
        proportion_difference_ci,
        c(
          list(
            successes1 = a[1L],
            trials1 = a[2L],
            successes2 = b[1L],
            trials2 = b[2L],
            conf = conf
          ),
          extra
        )
      )
    },

    "bootstrap" = do.call(
      bootstrap_mean_ci,
      c(list(x = x, conf = conf), extra)
    ),

    "test mean" = do.call(
      mean_test,
      c(list(x = x, conf = conf), extra)
    ),

    "test two means" = {
      second_group()
      do.call(
        two_mean_test,
        c(list(x = x, y = y, conf = conf), extra)
      )
    },

    "regression" = {
      if (!inherits(x, "formula")) {
        fail(
          "Regression requires a formula.",
          "bambagana('regression', salary ~ experience, data = df)"
        )
      }

      if (!("data" %in% names(extra))) {
        fail(
          "Provide the data frame with data =.",
          "bambagana('regression', salary ~ experience, data = df)"
        )
      }

      if (!is.null(y)) {
        fail(
          "Regression uses a formula and data =, not a second vector."
        )
      }

      do.call(
        ols_fit,
        c(list(formula = x), extra)
      )
    },

    "anova" = {
      second_group()
      anova_oneway(x, y)
    },

    "correlation" = {
      second_group()
      do.call(
        correlation_estimate,
        c(list(x = x, y = y), extra)
      )
    }
  )



  # bambaganaCI v0.3.2 interface improvements
  # All formatting operates on completed statistical results.

  display_number <- function(value, digits = 5L) {

    if (length(value) == 0L) return("NA")

    value <- value[1L]

    if (is.numeric(value) && is.finite(value)) {
      return(
        format(
          signif(value, digits),
          scientific = FALSE,
          trim = TRUE
        )
      )
    }

    as.character(value)
  }

  display_row <- function(label, value) {
    .bc_emit(sprintf("%-25s %s\n", paste0(label, ":"), value))
  }

  display_descriptives <- function(z) {

    labels <- c(
      n = "Observations",
      mean = "Mean",
      median = "Median",
      sd = "Standard deviation",
      variance = "Variance",
      minimum = "Minimum",
      maximum = "Maximum",
      q1 = "First quartile",
      q3 = "Third quartile"
    )

    .bc_emit("\nDESCRIPTIVE STATISTICS\n")
    .bc_emit("----------------------\n")

    for (key in names(labels)) {

      if (key %in% names(z)) {

        display_row(
          labels[[key]],
          display_number(z[[key]])
        )
      }
    }

    invisible(z)
  }

  display_proportions <- function(z, task, x, y, conf) {

    pct <- function(value) {
      display_number(100 * as.numeric(value))
    }

    if (task == "proportion") {

      .bc_emit("\nPROPORTION CONFIDENCE INTERVAL\n")
      .bc_emit("------------------------------\n")

      display_row(
        "Successes / trials",
        paste0(x[1L], " / ", x[2L])
      )

      display_row(
        "Estimated proportion",
        paste0(pct(z$estimate), "%")
      )

      display_row(
        paste0(display_number(conf * 100), "% confidence interval"),
        paste0(
          "[", pct(z$lower), "%, ",
          pct(z$upper), "%]"
        )
      )

    } else {

      .bc_emit("\nDIFFERENCE IN PROPORTIONS\n")
      .bc_emit("-------------------------\n")

      display_row(
        "Group 1",
        paste0(
          x[1L], " / ", x[2L],
          " (", pct(x[1L] / x[2L]), "%)"
        )
      )

      display_row(
        "Group 2",
        paste0(
          y[1L], " / ", y[2L],
          " (", pct(y[1L] / y[2L]), "%)"
        )
      )

      display_row(
        "Estimated difference",
        paste0(pct(z$estimate), " percentage points")
      )

      display_row(
        paste0(display_number(conf * 100), "% confidence interval"),
        paste0(
          "[", pct(z$lower), ", ",
          pct(z$upper), "] percentage points"
        )
      )
    }

    if ("method" %in% names(z)) {
      display_row(
        "Method",
        as.character(z$method[1L])
      )
    }

    if ("assumptions" %in% names(z)) {

      assumptions <- as.character(z$assumptions[1L])

      if (length(assumptions) &&
          !is.na(assumptions) &&
          nzchar(assumptions)) {
        .bc_emit("\nAssumptions:\n")
        .bc_emit(assumptions, "\n")
      }
    }

    invisible(z)
  }

  display_mean_comparison_interpretation <- function(z, conf) {

    estimates <- as.numeric(z$estimate)

    if (length(estimates) < 2L ||
        any(!is.finite(estimates[1:2]))) {
      return(invisible(z))
    }

    difference <- estimates[1L] - estimates[2L]
    magnitude <- display_number(abs(difference))

    .bc_emit("\nInterpretation:\n")

    if (difference > 0) {

      .bc_emit(
        "Group 1 has a sample mean ",
        magnitude,
        " units higher than Group 2.\n",
        sep = ""
      )

    } else if (difference < 0) {

      .bc_emit(
        "Group 2 has a sample mean ",
        magnitude,
        " units higher than Group 1.\n",
        sep = ""
      )

    } else {

      .bc_emit("The two groups have equal sample means.\n")
    }

    alpha <- 1 - conf
    p <- as.numeric(z$p.value)[1L]

    if (length(p) != 1L || !is.finite(p)) {
      return(invisible(z))
    }

    if (identical(z$alternative, "two.sided")) {

      if (p < alpha) {

        .bc_emit(
          "The test provides evidence that the ",
          "population means differ.\n",
          sep = ""
        )

      } else {

        .bc_emit(
          "The test does not provide sufficient ",
          "evidence that the population means differ.\n",
          sep = ""
        )
      }

    } else {

      .bc_emit(
        "The statistical conclusion concerns the ",
        "specified one-sided alternative.\n",
        sep = ""
      )
    }

    invisible(z)
  }


  # Return the original statistical object.
  # Formatting happens independently of calculations.

  if (!display) {
    return(result)
  }

  if (task == "describe") {

    display_descriptives(result)

  } else if (task %in% c("proportion", "compare proportions")) {

    display_proportions(result, task, x, y, conf)

  } else if (task %in% c(
    "test mean", "regression", "anova", "correlation"
  )) {

    display_title <- if (task == "correlation") {
      "CORRELATION"
    } else {
      NULL
    }

    .bc_emit_view(
      bambagana_show(result, title = display_title)
    )

  } else {

    # Preserve specialized count, percentage-point,
    # comparison, and bootstrap displays.
    .bc_emit_print(result)
  }

  if (task == "test two means") {
    display_mean_comparison_interpretation(result, conf)
  }

  invisible(result)
}




# BEGIN BAMBAGANA COMPLETE FRIENDLY INTERFACE

# Public interface: one exported definition and an explicit internal core.
#' Simple Statistical Analysis Interface
#'
#' Runs common statistical procedures using readable analysis names.
#' All calculations are delegated to existing bambaganaCI functions.
#' @param task Character string identifying the analysis or its readable alias.
#' @param ... Analysis-specific arguments forwarded to the selected function.
#' For example, x and y supply data vectors and conf specifies the
#' confidence level for interval methods. Use bambagana("all functions")
#' to inspect the available functions and arguments.
#' @param display Logical. If TRUE, emit the formatted informational messages.
#' If FALSE, emit no informational messages.
#' @return For statistical analyses, the original result is returned invisibly
#' when display = TRUE and visibly when display = FALSE.
#' The methods and help commands return an invisible character vector;
#' the all functions command returns an invisible data frame of signatures.
#' @details Readable analysis names include "confidence interval", "standard error",
#' and "linear regression". The confidence interval alias selects a mean interval;
#' it does not automatically choose a statistical method. Descriptive statistics,
#' proportion units, and group comparisons are formatted for interactive use.
#'
#' Use bambagana("methods") or bambagana("help") for common analyses.
#' For proportions, c(65, 100) represents 65 successes in 100 trials.
#' For paired observations, supply vectors in corresponding order.
#'
#' Use display = FALSE to suppress interface messages while retrieving results.
#' Alternatively, suppressMessages() suppresses informational messages but
#' retains warnings and errors. Explicit printing or automatic printing of a
#' visible result at the R console is separate from interface messages.
#' @examples
#' x <- c(65, 72, 68, 75, 70, 78, 74, 69, 73, 76)
#' y <- c(71, 79, 75, 82, 77, 85, 80, 74, 78, 81)
#' bambagana("describe", x)
#' bambagana("mean", x)
#' bambagana("compare means", x, y)
#' bambagana("proportion", c(65, 100))
#' bambagana("compare proportions", c(65, 100), c(45, 100))
#' bambagana("test mean", x, mu = 70)
#' result <- bambagana("mean", x, display = FALSE)
#' result$estimate
#' methods <- bambagana("methods", display = FALSE)
#' @export
bambagana <- function(task, ..., display = TRUE) {
  original_bambagana <- .bc_core_bambagana

  normalize_task <- function(task) {

    task <- tolower(trimws(task))

    task <- gsub("_", " ", task, fixed = TRUE)
    task <- gsub("-", " ", task, fixed = TRUE)
    task <- gsub("[[:space:]]+", " ", task)

    trimws(task)
  }

  friendly_function_names <- function() {

    exports <- getNamespaceExports("bambaganaCI")

    statistical <- sort(
      setdiff(
        exports,
        c(
          "bambagana",
          "bambagana_show",
          "bambagana_catalog"
        )
      )
    )

    aliases <- gsub("_", " ", statistical, fixed = TRUE)

    names(statistical) <- aliases

    statistical
  }

  special_aliases <- c(
    "confidence interval" = "mean",
    "confidence intervals" = "mean",
    "ci" = "mean",
    "mean confidence interval" = "mean",
    "confidence interval for mean" = "mean",
    "confidence interval for a mean" = "mean",
    "average confidence interval" = "mean",

    "descriptive statistics" = "describe",
    "descriptives" = "describe",
    "summary statistics" = "describe",
    "describe data" = "describe",

    "standard error" = "mean_se",
    "standard error of mean" = "mean_se",

    "compare averages" = "compare means",
    "difference between means" = "compare means",
    "difference in means" = "compare means",
    "confidence interval for two means" = "compare means",

    "paired confidence interval" = "paired",
    "paired means" = "paired",

    "confidence interval for proportion" = "proportion",
    "proportion confidence interval" = "proportion",

    "difference between proportions" = "compare proportions",
    "difference in proportions" = "compare proportions",
    "confidence interval for two proportions" =
      "compare proportions",

    "bootstrap confidence interval" = "bootstrap",
    "bootstrap interval" = "bootstrap",

    "hypothesis test" = "test mean",
    "one sample t test" = "test mean",
    "test average" = "test mean",

    "two sample t test" = "test two means",
    "compare mean test" = "test two means",

    "linear regression" = "regression",
    "regression analysis" = "regression",

    "analysis of variance" = "anova",
    "one way anova" = "anova",

    "pearson correlation" = "correlation"
  )

  original_commands <- c(
    "describe",
    "mean",
    "compare means",
    "paired",
    "proportion",
    "compare proportions",
    "bootstrap",
    "test mean",
    "test two means",
    "regression",
    "anova",
    "correlation",
    "methods",
    "help"
  )

  # Validate and normalize once before dispatching the task.

    if (!is.character(task) ||
        length(task) != 1L ||
        is.na(task) ||
        !nzchar(trimws(task))) {

      stop(
        "Enter an analysis name, for example ",
        "bambagana('confidence interval', scores).",
        call. = FALSE
      )
    }

    if (!is.logical(display) ||
        length(display) != 1L ||
        is.na(display)) {

      stop(
        "display must be TRUE or FALSE.",
        call. = FALSE
      )
    }

    requested <- normalize_task(task)
    function_map <- friendly_function_names()

    # --------------------------------------------------------
    # Show all available statistical functions.
    # --------------------------------------------------------

    if (requested %in% c(
      "all functions",
      "functions",
      "function list",
      "all analyses",
      "full catalog"
    )) {

      technical_names <- unname(function_map)

      signatures <- vapply(
        technical_names,
        function(name) {

          fun <- getExportedValue(
            "bambaganaCI", name
          )

          arguments <- names(formals(fun))

          if (length(arguments) == 0L) {
            arguments <- character()
          }

          paste0(
            name, "(",
            paste(arguments, collapse = ", "),
            ")"
          )
        },
        character(1)
      )

      inventory <- data.frame(
        Command = names(function_map),
        R_function = technical_names,
        Arguments = unname(signatures),
        stringsAsFactors = FALSE
      )

      if (display) {

        .bc_emit("\nBAMBAGANACI - ALL STATISTICAL FUNCTIONS\n")
        .bc_emit("--------------------------------------\n")
        .bc_emit(
          "Use the readable command in bambagana().\n",
          "Additional arguments depend on the function.\n\n",
          sep = ""
        )

        .bc_emit_print(
          inventory,
          row.names = FALSE,
          right = FALSE
        )

        .bc_emit(
          "\nExample:\n",
          "bambagana('confidence interval', scores)\n\n",
          "To suppress output, use display = FALSE.\n",
          sep = ""
        )
      }

      return(invisible(inventory))
    }

    # --------------------------------------------------------
    # Check predefined beginner-friendly aliases.
    # --------------------------------------------------------

    if (requested %in% names(special_aliases)) {

      requested <- normalize_task(
        unname(special_aliases[[requested]])
      )
    }

    # --------------------------------------------------------
    # Preserve existing validated commands.
    # --------------------------------------------------------

    if (requested %in% original_commands) {

      return(
        original_bambagana(
          requested,
          ...,
          display = display
        )
      )
    }

    # --------------------------------------------------------
    # Route every statistical export through bambagana().
    # --------------------------------------------------------

    if (requested %in% names(function_map)) {

      technical_name <- unname(
        function_map[[requested]]
      )

      statistical_function <- getExportedValue(
        "bambaganaCI",
        technical_name
      )

      # Forward arguments without modifying their meaning,
      # order, defaults, or numerical computation.
      result <- statistical_function(...)

      if (display) {

        .bc_emit(
          "\n",
          toupper(requested),
          "\n",
          paste(
            rep("-", nchar(requested)),
            collapse = ""
          ),
          "\n",
          sep = ""
        )

        .bc_emit(
          "Function: ",
          technical_name,
          "\n\n",
          sep = ""
        )

        # Preserve any function-specific print methods.
        .bc_emit_print(result)
      }

      if (!display) return(result)
      return(invisible(result))
    }

    # --------------------------------------------------------
    # Unknown commands: show practical help.
    # --------------------------------------------------------

    stop(
      paste0(
        "Unknown analysis: '", task, "'.\n",
        "Run bambagana('methods') for common analyses, ",
        "or bambagana('all functions') to see ",
        "all available commands.\n",
        "Example: bambagana('confidence interval', scores)"
      ),
      call. = FALSE
    )
}

# END BAMBAGANA COMPLETE FRIENDLY INTERFACE


