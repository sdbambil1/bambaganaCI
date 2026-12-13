
.bc_vector <- function(x, arg, minimum = 2L) {
  requirement <- paste0("at least ", minimum, " finite observations")
  if (!is.numeric(x) || is.complex(x) || !is.null(dim(x)))
    stop(arg, " must be a real numeric vector with ", requirement, ".", call. = FALSE)
  if (anyNA(x))
    stop(arg, " contains missing observations (NA or NaN); supply ", requirement, ".", call. = FALSE)
  if (any(!is.finite(x)))
    stop(arg, " contains non-finite observations; supply ", requirement, ".", call. = FALSE)
  if (length(x) < minimum)
    stop(arg, " must contain ", requirement, ".", call. = FALSE)
  x
}
.bc_scalar <- function(x, label, positive = FALSE, probability = FALSE) {
  if (!is.numeric(x) || is.complex(x) || length(x) != 1L || !is.finite(x) ||
      (positive && x <= 0) || (probability && (x <= 0 || x >= 1)))
    stop(paste("Invalid", label), call. = FALSE)
  x
}
.bc_conf <- function(conf) .bc_scalar(conf, "conf (strictly between 0 and 1)", probability = TRUE)
.bc_flag <- function(x) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) stop("Flag must be TRUE or FALSE.")
  x
}
.bc_counts <- function(successes, trials) {
  .bc_scalar(trials, "trials", positive = TRUE); .bc_scalar(successes, "successes")
  if (trials != floor(trials) || successes != floor(successes) ||
      successes < 0 || successes > trials) stop("Require integer counts: 0 <= successes <= trials.")
}
.bc_pair <- function(x, y, minimum = 2L, too_short = NULL) {
  if (!is.null(too_short) && length(x) == length(y) && length(x) < minimum &&
      is.numeric(x) && is.numeric(y) && !is.complex(x) && !is.complex(y) &&
      is.null(dim(x)) && is.null(dim(y)) &&
      all(is.finite(x)) && all(is.finite(y)))
    stop(too_short, call. = FALSE)
  .bc_vector(x, "x", minimum); .bc_vector(y, "y", minimum)
  if (length(x) != length(y)) stop("Paired samples must have equal lengths.", call. = FALSE)
}
.bc_exact <- function(exact) {
  if (!is.null(exact) && (!is.logical(exact) || length(exact) != 1L ||
      !is.null(dim(exact)) || is.na(exact)))
    stop("exact must be NULL, TRUE or FALSE.", call. = FALSE)
}
.bc_require_variation <- function(x, method) {
  v <- stats::var(x)
  if (!is.finite(v) || v <= 0)
    stop(method, " requires positive, representable sample variation.", call. = FALSE)
}
.bc_require_two_mean_variation <- function(x, y) {
  v <- c(stats::var(x), stats::var(y))
  if (any(!is.finite(v)) || !any(v > 0))
    stop("Two-sample t inference requires representable sample variation in at least one group.",
         call. = FALSE)
}
.bc_require_pair_variation <- function(x, y) {
  # Subtract as doubles to avoid overflowing the integer range.
  .bc_require_variation(as.double(x) - as.double(y), "Paired t inference")
}
.bc_test_result <- function(result, method) {
  p <- result$p.value
  if (length(p) != 1L || !is.finite(p) || p < 0 || p > 1 ||
      any(!is.finite(result$statistic)))
    stop(method, " is undefined for these data; check variation, ties and scale.",
         call. = FALSE)
  result
}
.bc_ci <- function(estimate, endpoints, conf, method, assumptions,
                   context = NULL, parameter = "estimate", scale = "number") {
  if (anyNA(c(estimate, endpoints)) || length(endpoints) != 2L ||
      endpoints[1] > endpoints[2] || !is.finite(estimate)) stop("Invalid numerical interval result.")
  result <- data.frame(estimate = unname(estimate), lower = unname(endpoints[1]),
    upper = unname(endpoints[2]), conf = conf, method = method,
    assumptions = assumptions, stringsAsFactors = FALSE)
  attr(result, "context") <- context
  attr(result, "parameter") <- parameter
  attr(result, "display_scale") <- scale
  class(result) <- c("bambagana_interval", "data.frame")
  result
}
.bc_lm <- function(model) {
  if (!inherits(model, "lm") || inherits(model, "glm") ||
      model$rank != length(stats::coef(model)) || stats::df.residual(model) <= 0)
    stop("Require a full-rank linear model with positive residual degrees of freedom.")
}

.bc_model_variables <- function(required, data, arg) {
  absent <- setdiff(required, names(data))
  if (length(absent))
    stop(arg, " must contain the formula variable", if (length(absent) > 1L) "s",
         ": ", paste(absent, collapse = ", "), ".", call. = FALSE)
}

.bc_lm_interval <- function(model) {
  .bc_lm(model)
  r <- model$residuals
  f <- model$fitted.values
  w <- model$weights
  rss <- if (is.null(w)) sum(r^2) else sum(w * r^2)
  mse <- rss / stats::df.residual(model)
  # A numerically exact fit can have tiny nonzero residuals from QR rounding.
  if (!is.null(w)) {
    r <- r[w > 0]
    f <- f[w > 0]
  }
  f <- f[is.finite(f)]
  r <- r[is.finite(r)]
  fitted_spread <- if (length(f)) max(abs(f - (min(f) / 2 + max(f) / 2))) else 0
  if (!is.finite(mse) || mse <= 0 || !length(r) ||
      max(abs(r)) <= 8 * .Machine$double.eps * fitted_spread)
    stop("Classical regression intervals require positive, representable residual variance; the fit may be exact.",
         call. = FALSE)
}

# Affine normalisation preserves Pearson correlation and permits computation
# when the original second moments would underflow or overflow.
.bc_pearson_unit <- function(z) {
  shifted <- z - (min(z) / 2 + max(z) / 2)
  span <- max(abs(shifted))
  list(values = shifted / span, span = span)
}

.bc_pearson_inputs <- function(x, y, ux = .bc_pearson_unit(x), uy = .bc_pearson_unit(y)) {
  spans <- c(ux$span, uy$span)
  n <- length(x)
  lower <- sqrt(n * .Machine$double.xmin)
  upper <- sqrt(.Machine$double.xmax / n) / 2
  if (all(spans >= lower & spans <= upper)) return(list(x = x, y = y))
  if (any(!is.finite(c(ux$values, uy$values))) ||
      length(unique(ux$values)) != length(unique(x)) ||
      length(unique(uy$values)) != length(unique(y)))
    stop("Correlation rescaling would lose numerical distinctions between observations.",
         call. = FALSE)
  list(x = ux$values, y = uy$values)
}

.bc_correlation_data <- function(x, y, method, interval = FALSE) {
  if (method == "pearson") {
    minimum <- if (interval) 4L else 3L
    what <- if (interval) "interval" else "test"
    .bc_pair(x, y, minimum,
      paste0("Pearson correlation ", what, " requires at least ", minimum, " complete pairs."))
  } else .bc_pair(x, y)
  if (all(x == x[1L]) || all(y == y[1L]))
    stop("Correlation inference is undefined for a constant variable.", call. = FALSE)
  if (method == "pearson") {
    # Detect an affine relationship within rounding precision, even when
    # the computed correlation lands one unit below the numerical boundary.
    ux <- .bc_pearson_unit(x)
    uy <- .bc_pearson_unit(y)
    u <- ux$values; v <- uy$values
    i <- which.max(abs(u))
    direction <- if (u[i] * v[i] < 0) -1 else 1
    rho <- stats::cor(u, v)
    if (is.finite(rho) && (abs(rho) >= 1 ||
        max(abs(u - direction * v)) <= 4 * .Machine$double.eps))
      stop("Pearson correlation reaches ", if (rho < 0) "-1" else "+1",
           " at numerical precision (perfect linear association). ",
           if (interval) "The Fisher-z interval is not informative at this boundary."
           else "The usual Pearson t statistic is not finite at this boundary.",
           call. = FALSE)
    return(.bc_pearson_inputs(x, y, ux, uy))
  }
  list(x = x, y = y)
}

#' Summarise a numeric sample
#'
#' @details Finite real observations; sample variance uses denominator n - 1. Missing values are rejected.
#' If the variance of nonconstant observations is too small to represent, rescale the data.
#' @param x Real numeric vector of finite observations.
#' @return A one-row data frame with sample size, mean, median, SD, variance, extrema and quartiles.
#' @examples
#' describe_numeric(1:10)
#' @family descriptive statistics
#' @export
describe_numeric <- function(x) {
  x <- .bc_vector(x, "x")
  v <- stats::var(x); s <- stats::sd(x)
  if (any(!is.finite(c(mean(x), v, s)))) stop("Summary overflow; rescale your data.")
  if (v == 0 && any(x != x[1L]))
    stop("Sample variance underflow; rescale your data.", call. = FALSE)
  data.frame(n = length(x), mean = mean(x), median = stats::median(x),
    sd = s, variance = v, minimum = min(x), maximum = max(x),
    q1 = unname(stats::quantile(x, .25)), q3 = unname(stats::quantile(x, .75)))
}

#' Standard error of a sample mean
#'
#' @details Estimated standard error of an independent sample mean. Finite population variance is assumed. This is not a robust estimator.
#' @param x Real numeric vector of finite observations.
#' @return A numeric scalar: the sample SD divided by the square root of the sample size.
#' @examples
#' mean_se(1:10)
#' @family descriptive statistics
#' @export
mean_se <- function(x) {
  x <- .bc_vector(x, "x"); se <- stats::sd(x) / sqrt(length(x))
  if (!is.finite(se) || (se == 0 && !all(x == x[1]))) stop("Standard-error numerical failure; rescale x.")
  se
}

#' Monte Carlo standard error
#'
#' @details Binomial Monte Carlo plug-in standard error. A value of zero at a boundary does not mean the true coverage is known exactly.
#' @param successes Integer number of successes.
#' @param trials Positive integer number of trials.
#' @return A numeric scalar: the binomial plug-in Monte Carlo standard error of the observed proportion.
#' @examples
#' mc_se(950, 1000)
#' @family descriptive statistics
#' @export
mc_se <- function(successes, trials) {
  .bc_counts(successes, trials)
  sqrt((successes / trials) * (1 - successes / trials) / trials)
}

#' Width of a confidence interval
#'
#' @details Width of a finite ordered interval, in the original measurement units.
#' @param lower Finite lower interval endpoint.
#' @param upper Finite upper interval endpoint.
#' @return A numeric scalar: `upper - lower`, in the original measurement units.
#' @examples
#' ci_width(18, 42)
#' @family planning and utilities
#' @export
ci_width <- function(lower, upper) {
  .bc_scalar(lower, "lower"); .bc_scalar(upper, "upper")
  if (lower > upper || !is.finite(upper - lower)) stop("Invalid endpoints or width overflow.")
  upper - lower
}

#' Check whether a confidence interval contains a value
#'
#' @details Inclusive containment of a scalar value in a finite interval.
#' @param lower Finite lower interval endpoint.
#' @param upper Finite upper interval endpoint.
#' @param value Finite scalar to check for inclusion.
#' @return A logical scalar, true if `lower <= value <= upper`.
#' @examples
#' ci_contains(18, 42, 30)
#' @family planning and utilities
#' @export
ci_contains <- function(lower, upper, value) {
  .bc_scalar(lower, "lower"); .bc_scalar(upper, "upper"); .bc_scalar(value, "value")
  if (lower > upper) stop("Endpoints are reversed.")
  lower <= value && value <= upper
}

#' Confidence interval for a mean with known standard deviation
#'
#' @details sigma must be the known population SD, not an estimated sample SD.
#' Centre or rescale the data if distinct limits cannot be represented.
#' @param x Real numeric vector of finite observations.
#' @param sigma Known positive population standard deviation.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for a population mean with known population SD.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' mean_z_ci(1:10, sigma = 3)
#' @family confidence intervals
#' @export
mean_z_ci <- function(x, sigma, conf = 0.95) {
  x <- .bc_vector(x, "x"); .bc_scalar(sigma, "sigma", positive = TRUE); .bc_conf(conf)
  centre <- mean(x)
  critical <- stats::qnorm((1 - conf) / 2, lower.tail = FALSE)
  margin <- sigma * (critical / sqrt(length(x)))
  endpoints <- centre + c(-margin, margin)
  if (any(!is.finite(endpoints))) stop("Interval overflow; rescale x and sigma.")
  if (margin <= 0 || endpoints[1L] >= centre || endpoints[2L] <= centre)
    stop("The known-sigma interval cannot be represented accurately at this scale; centre x or rescale x and sigma.",
         call. = FALSE)
  .bc_ci(centre, endpoints, conf, "known-sigma z",
    "Exact for independent normal observations with known positive population SD; otherwise approximate.",
    context = c("Sample size" = length(x)), parameter = "mean")
}

#' Confidence interval for a population median
#'
#' @details Uses binomial order-statistic bounds, not bootstrap resampling. For discrete distributions, continuity-based coverage statements need qualification. Small samples may require unbounded intervals.
#' @param x Real numeric vector of finite observations.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for the population median, including `minimum_coverage` under continuous sampling and possibly unbounded limits.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' median_ci(1:20)
#' @family confidence intervals
#' @export
median_ci <- function(x, conf = 0.95) {
  x <- sort(.bc_vector(x, "x")); .bc_conf(conf); n <- length(x)
  k <- seq_len(floor(n / 2)); achieved <- 1 - 2 * stats::pbinom(k - 1, n, .5)
  allowed <- k[achieved >= conf]
  if (!length(allowed)) {
    warning("This sample is too small for a bounded distribution-free interval at this confidence level.", call. = FALSE)
    endpoints <- c(-Inf, Inf); coverage <- 1
  } else {
    k <- max(allowed); endpoints <- c(x[k], x[n - k + 1]); coverage <- 1 - 2 * stats::pbinom(k - 1, n, .5)
  }
  result <- .bc_ci(stats::median(x), endpoints, conf, "order-statistic median",
    "Independent observations from a continuous distribution with a unique median; nominal coverage is conservative.",
    context = c("Sample size" = n), parameter = "median")
  result$minimum_coverage <- coverage; result
}

#' Confidence interval for a population variance
#'
#' @details Chi-square variance interval relies on normality, and can be sensitive to departures from normality.
#' @param x Real numeric vector of finite observations.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for the population variance, in squared measurement units.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' variance_ci(1:10)
#' @family confidence intervals
#' @export
variance_ci <- function(x, conf = 0.95) {
  x <- .bc_vector(x, "x"); .bc_conf(conf); df <- length(x) - 1; v <- stats::var(x)
  if (!is.finite(v) || v <= 0) stop("Require positive representable sample variance.")
  a <- (1 - conf) / 2
  endpoints <- df * v / c(stats::qchisq(a, df, lower.tail = FALSE), stats::qchisq(a, df))
  if (any(!is.finite(endpoints))) stop("Variance interval overflow; rescale x.")
  .bc_ci(v, endpoints, conf, "chi-square variance", "Exact for independent normal observations with positive variance.",
    context = c("Sample size" = length(x)), parameter = "variance")
}

#' Confidence interval for a population standard deviation
#'
#' @details Square-root transformation of variance_ci; inherits its normality assumption.
#' @param x Real numeric vector of finite observations.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for the population standard deviation, in the original units.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' sd_ci(1:10)
#' @family confidence intervals
#' @export
sd_ci <- function(x, conf = 0.95) {
  v <- variance_ci(x, conf); v[c("estimate", "lower", "upper")] <- sqrt(v[c("estimate", "lower", "upper")])
  v$method <- "chi-square SD"; attr(v, "parameter") <- "standard deviation"; v
}

#' Confidence interval for a binomial proportion
#'
#' @details Wilson score interval without continuity correction, or exact Clopper-Pearson binomial interval. Neither is a Wald interval.
#' @param successes Integer number of successes.
#' @param trials Positive integer number of trials.
#' @param conf Confidence level strictly between zero and one.
#' @param method Method selected from the choices in the function signature.
#' @return A one-row `bambagana_interval` table for the success probability. Values are stored on the 0-to-1 scale.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' proportion_ci(40, 100)
#' @family confidence intervals
#' @export
proportion_ci <- function(successes, trials, conf = 0.95, method = c("wilson", "exact")) {
  .bc_counts(successes, trials); .bc_conf(conf); method <- match.arg(method)
  interval <- if (method == "exact") stats::binom.test(successes, trials, conf.level = conf)$conf.int else {
    phat <- successes / trials; z <- stats::qnorm((1 - conf) / 2, lower.tail = FALSE)
    den <- 1 + z^2 / trials; center <- (phat + z^2 / (2 * trials)) / den
    half <- z * sqrt(phat * (1 - phat) / trials + z^2 / (4 * trials^2)) / den
    pmax(0, pmin(1, center + c(-half, half)))
  }
  .bc_ci(successes / trials, interval, conf, method,
    "Independent Bernoulli trials with common success probability; Wilson approximate, exact binomial conservative.",
    context = c("Successes" = successes, "Trials" = trials), parameter = "proportion", scale = "percent")
}

#' Confidence interval for a difference between independent means
#'
#' @details Estimates mean(x) minus mean(y) from independent groups, with
#' independent observations within each group. The default Welch interval uses
#' approximate degrees of freedom and does not assume equal variances. With
#' small groups, strong skew or outliers can make either t interval unreliable.
#' Pooled t inference is exact under normal sampling with equal positive variances.
#' @param x Real numeric vector of finite observations.
#' @param y Real numeric vector of observations from the second independent group.
#' @param conf Confidence level strictly between zero and one.
#' @param var_equal Logical; assume equal variances for pooled t inference.
#' @return A one-row `bambagana_interval` table for mean(x) minus mean(y), with both group sizes in its display context.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' mean_difference_ci(1:10, 3:14)
#' @family confidence intervals
#' @export
mean_difference_ci <- function(x, y, conf = 0.95, var_equal = FALSE) {
  x <- .bc_vector(x, "x"); y <- .bc_vector(y, "y"); .bc_conf(conf); .bc_flag(var_equal)
  .bc_require_two_mean_variation(x, y)
  a <- .bc_test_result(stats::t.test(x, y, var.equal = var_equal, conf.level = conf),
                       "Two-sample t inference")
  .bc_ci(mean(x) - mean(y), a$conf.int, conf,
    if (var_equal) "pooled t difference" else "Welch t difference",
    "Independent groups; pooled t assumes normality and equal positive variances; Welch uses approximate degrees of freedom.",
    context = c("Group 1 size" = length(x), "Group 2 size" = length(y)),
    parameter = "mean difference (group 1 minus group 2)")
}

#' Confidence interval for a mean paired difference
#'
#' @details Pairs are matched by vector position. Differences are x minus y.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for the mean of the position-matched differences `x - y`.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' paired_mean_ci(1:10, c(2, 4, 3, 6, 5, 8, 7, 10, 9, 12))
#' @family confidence intervals
#' @export
paired_mean_ci <- function(x, y, conf = 0.95) {
  .bc_pair(x, y); .bc_conf(conf); .bc_require_pair_variation(x, y)
  a <- .bc_test_result(stats::t.test(as.double(x), as.double(y), paired = TRUE, conf.level = conf),
                       "Paired t inference")
  .bc_ci(a$estimate, a$conf.int, conf, "paired t difference",
    "Independent pairs; exact for normally distributed differences with positive variance.",
    context = c("Number of pairs" = length(x)), parameter = "mean paired difference (x minus y)")
}

#' Confidence interval for a difference between independent proportions
#'
#' @details The default retains the asymptotic R interval with optional
#' continuity correction. It requires at least one pooled event and one pooled
#' non-event. The Newcombe alternative combines two uncorrected Wilson score
#' intervals, including at these boundaries, but is not exact. Both methods
#' assume independent binomial groups. Only the legacy method uses continuity
#' correction.
#' @param successes1 Success count for group one.
#' @param trials1 Trial count for group one.
#' @param successes2 Success count for group two.
#' @param trials2 Trial count for group two.
#' @param conf Confidence level strictly between zero and one.
#' @param correct Logical; request continuity correction where applicable.
#' @param method Interval method: legacy R or Newcombe's score method.
#' @return A one-row `bambagana_interval` table for the first success probability minus the second, on the proportion scale.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' proportion_difference_ci(40, 100, 25, 100)
#' @family confidence intervals
#' @export
proportion_difference_ci <- function(successes1, trials1, successes2, trials2,
                                     conf = 0.95, correct = TRUE,
                                     method = c("legacy", "newcombe")) {
  .bc_counts(successes1, trials1); .bc_counts(successes2, trials2); .bc_conf(conf); .bc_flag(correct)
  method <- match.arg(method)
  p <- successes1 / trials1; q <- successes2 / trials2; d <- p - q
  if (method == "newcombe") {
    u <- proportion_ci(successes1, trials1, conf, "wilson")
    v <- proportion_ci(successes2, trials2, conf, "wilson")
    bounds <- c(max(-1, d - sqrt((p - u$lower)^2 + (v$upper - q)^2)),
                min(1, d + sqrt((u$upper - p)^2 + (q - v$lower)^2)))
    name <- "Newcombe score difference"
    assumptions <- "Independent binomial groups; Newcombe combines two Wilson score intervals. Coverage is approximate."
  } else {
    if ((successes1 == 0 && successes2 == 0) ||
        (successes1 == trials1 && successes2 == trials2))
      stop("The legacy interval is undefined when the pooled sample has no events or no non-events; use method = 'newcombe'.",
           call. = FALSE)
    a <- stats::prop.test(c(successes1, successes2), c(trials1, trials2), conf.level = conf, correct = correct)
    bounds <- a$conf.int
    name <- "R two-proportion difference"
    assumptions <- "Independent binomial groups; asymptotic interval from stats::prop.test; inspect small-count warnings."
  }
  .bc_ci(d, bounds, conf, name, assumptions,
    context = c("Group 1 successes" = successes1, "Group 1 trials" = trials1,
      "Group 2 successes" = successes2, "Group 2 trials" = trials2),
    parameter = "proportion difference (group 1 minus group 2)", scale = "percentage points")
}

#' Confidence interval for a ratio of variances
#'
#' @details Variance(x) divided by variance(y); exact F inference under independent normal sampling.
#' @param x Real numeric vector of finite observations.
#' @param y Real numeric vector of observations from the second independent group.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for variance(x) divided by variance(y).
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' variance_ratio_ci(1:10, 3:14)
#' @family confidence intervals
#' @export
variance_ratio_ci <- function(x, y, conf = 0.95) {
  x <- .bc_vector(x, "x"); y <- .bc_vector(y, "y"); .bc_conf(conf)
  .bc_require_variation(x, "Variance-ratio inference")
  .bc_require_variation(y, "Variance-ratio inference")
  a <- .bc_test_result(stats::var.test(x, y, conf.level = conf), "Variance-ratio inference")
  .bc_ci(a$estimate, a$conf.int, conf, "F variance ratio", "Independent normal groups with positive variances.",
    context = c("Group 1 size" = length(x), "Group 2 size" = length(y)),
    parameter = "variance ratio (group 1 divided by group 2)")
}

#' One-sample t test for a mean
#'
#' @details One-sample t test. Exact for independent normal observations with positive variance; otherwise approximate.
#' @param x Real numeric vector of finite observations.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @return An `htest` with t statistic, degrees of freedom, p-value, sample mean and interval for the population mean.
#' @examples
#' mean_test(1:10, mu = 5)
#' @family hypothesis tests
#' @export
mean_test <- function(x, mu = 0, alternative = "two.sided", conf = 0.95) {
  x <- .bc_vector(x, "x"); .bc_scalar(mu, "mu"); .bc_conf(conf)
  .bc_require_variation(x, "One-sample t inference")
  .bc_test_result(stats::t.test(x, mu = mu, alternative = alternative, conf.level = conf),
                  "One-sample t inference")
}

#' Paired t test for a mean difference
#'
#' @details Paired t test of mean(x - y). Exact for independent normally distributed pair differences.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @return An `htest` with t statistic, p-value, estimated mean paired difference and its interval.
#' @examples
#' paired_mean_test(1:10, c(2, 4, 3, 6, 5, 8, 7, 10, 9, 12))
#' @family hypothesis tests
#' @export
paired_mean_test <- function(x, y, mu = 0, alternative = "two.sided", conf = 0.95) {
  .bc_pair(x, y); .bc_scalar(mu, "mu"); .bc_conf(conf)
  .bc_require_pair_variation(x, y)
  x <- as.double(x); y <- as.double(y)
  .bc_test_result(stats::t.test(x, y, paired = TRUE, mu = mu,
                              alternative = alternative, conf.level = conf),
                  "Paired t inference")
}

#' Two-sample t test for a mean difference
#'
#' @details Tests whether mean(x) minus mean(y) equals `mu`. Observations
#' must be independent within and between groups. Welch's default reference
#' distribution is approximate and does not assume equal variances. For small
#' groups, strong skew or outliers can make the t approximation unreliable.
#' The pooled test is exact for normal groups with equal positive variances.
#' @param x Real numeric vector of finite observations.
#' @param y Real numeric vector of observations from the second independent group.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @param var_equal Logical; assume equal variances for pooled t inference.
#' @return An `htest` (with a package display subclass) with the t statistic, p-value, group means and interval for their population mean difference.
#' @examples
#' two_mean_test(1:10, 3:14)
#' @family hypothesis tests
#' @export
two_mean_test <- function(x, y, mu = 0, alternative = "two.sided", conf = 0.95, var_equal = FALSE) {
  .bc_vector(x, "x"); .bc_vector(y, "y"); .bc_scalar(mu, "mu"); .bc_conf(conf); .bc_flag(var_equal)
  .bc_require_two_mean_variation(x, y)
  .bc_test_result(stats::t.test(x, y, mu = mu, alternative = alternative,
                              conf.level = conf, var.equal = var_equal),
                  "Two-sample t inference")
}

#' Exact binomial test for a proportion
#'
#' @details Exact binomial test for independent Bernoulli trials with a common success probability.
#' @param successes Integer number of successes.
#' @param trials Positive integer number of trials.
#' @param p Null success probability strictly between zero and one.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @return An `htest` with the success and trial counts, exact p-value, observed success proportion and binomial interval.
#' @examples
#' proportion_test(40, 100)
#' @family hypothesis tests
#' @export
proportion_test <- function(successes, trials, p = 0.5, alternative = "two.sided", conf = 0.95) {
  .bc_counts(successes, trials); .bc_scalar(p, "p", probability = TRUE); .bc_conf(conf)
  stats::binom.test(successes, trials, p = p, alternative = alternative, conf.level = conf)
}

#' Test for a difference between independent proportions
#'
#' @details Asymptotic two-proportion test for independent binomial groups. R warnings for small expected counts are retained.
#' @param successes1 Success count for group one.
#' @param trials1 Trial count for group one.
#' @param successes2 Success count for group two.
#' @param trials2 Trial count for group two.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @param correct Logical; request continuity correction where applicable.
#' @return An `htest` with chi-square statistic, p-value, observed proportions and interval for their difference.
#' @examples
#' two_proportion_test(40, 100, 25, 100)
#' @family hypothesis tests
#' @export
two_proportion_test <- function(successes1, trials1, successes2, trials2, alternative = "two.sided", conf = 0.95, correct = TRUE) {
  .bc_counts(successes1, trials1); .bc_counts(successes2, trials2); .bc_conf(conf); .bc_flag(correct)
  if ((successes1 == 0 && successes2 == 0) ||
      (successes1 == trials1 && successes2 == trials2)) {
    stop("Two-proportion chi-square test is undefined: the pooled sample has no events or no non-events.",
         call. = FALSE)
  }
  stats::prop.test(c(successes1, successes2), c(trials1, trials2), alternative = alternative, conf.level = conf, correct = correct)
}

#' Chi-square test for a population variance
#'
#' @details Exact chi-square test of a positive population variance under independent normal observations.
#' @param x Real numeric vector of finite observations.
#' @param sigma2 Positive population variance under the null hypothesis.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @return An `htest` with chi-square statistic, degrees of freedom, sample variance and p-value.
#' @examples
#' variance_test(1:10, sigma2 = 9)
#' @family hypothesis tests
#' @export
variance_test <- function(x, sigma2 = 1, alternative = c("two.sided", "less", "greater")) {
  x <- .bc_vector(x, "x"); .bc_scalar(sigma2, "sigma2", positive = TRUE); alternative <- match.arg(alternative)
  df <- length(x) - 1; v <- stats::var(x)
  if (!is.finite(v) || v <= 0) stop("Require positive representable sample variance.")
  statistic <- df * (v / sigma2)
  if (!is.finite(statistic)) stop("Test statistic overflow; rescale x and sigma2.")
  lo <- stats::pchisq(statistic, df); hi <- stats::pchisq(statistic, df, lower.tail = FALSE)
  pv <- switch(alternative, two.sided = min(1, 2 * min(lo, hi)), less = lo, greater = hi)
  structure(list(statistic = c(chisq = statistic), parameter = c(df = df),
    p.value = pv, estimate = c(variance = v), null.value = c(variance = sigma2),
    alternative = alternative, method = "Normal-model chi-square variance test",
    data.name = deparse(substitute(x))), class = "htest")
}

#' F test for a ratio of variances
#'
#' @details Exact F test for a variance ratio under independent normal groups with positive variances.
#' @param x Real numeric vector of finite observations.
#' @param y Real numeric vector of observations from the second independent group.
#' @param ratio Positive null variance ratio.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @return An `htest` with F statistic, both degrees of freedom, p-value, estimated variance ratio and its interval.
#' @examples
#' variance_ratio_test(1:10, 3:14)
#' @family hypothesis tests
#' @export
variance_ratio_test <- function(x, y, ratio = 1, alternative = "two.sided", conf = 0.95) {
  .bc_vector(x, "x"); .bc_vector(y, "y"); .bc_scalar(ratio, "ratio", positive = TRUE); .bc_conf(conf)
  .bc_require_variation(x, "Variance-ratio inference")
  .bc_require_variation(y, "Variance-ratio inference")
  .bc_test_result(stats::var.test(x, y, ratio = ratio, alternative = alternative, conf.level = conf),
                  "Variance-ratio inference")
}

#' Test for correlation
#'
#' @details The Pearson t test tests zero population linear correlation
#' for independent, bivariate normal pairs. For Spearman and Kendall,
#' the reference null is independence of the two variables: for independently
#' and identically distributed pairs, the second ranks are exchangeable across the first
#' ranks under that null. A zero rank coefficient alone does not establish
#' independence. Exact or asymptotic calculations and tie warnings follow
#' R's `cor.test()`. Constant variables and a Pearson correlation that
#' reaches +1 or -1 at numerical precision are rejected.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @param method Method selected from the choices in the function signature.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @return An `htest` with the selected correlation estimate, test statistic and p-value. Only Pearson returns an interval, when there are at least four pairs.
#' @examples
#' correlation_test(1:10, c(2, 4, 3, 6, 5, 8, 7, 10, 9, 12))
#' @family hypothesis tests
#' @export
correlation_test <- function(x, y, method = c("pearson", "spearman", "kendall"), alternative = "two.sided", conf = 0.95) {
  .bc_conf(conf); method <- match.arg(method)
  data <- .bc_correlation_data(x, y, method)
  x <- data$x; y <- data$y
  .bc_test_result(stats::cor.test(x, y, method = method, alternative = alternative, conf.level = conf),
                  "Correlation inference")
}

#' Chi-square test of independence
#'
#' @details Chi-square test of independence for count tables from independent units. Sparse-table approximation warnings are retained.
#' @param counts Matrix of nonnegative integer counts with positive row and column margins.
#' @param correct Logical; request continuity correction where applicable.
#' @return An `htest` with chi-square statistic, degrees of freedom, p-value and observed and fitted counts.
#' @examples
#' chisq_independence_test(matrix(c(20, 30, 35, 15), 2))
#' @family hypothesis tests
#' @export
chisq_independence_test <- function(counts, correct = TRUE) {
  .bc_flag(correct)
  if (!is.matrix(counts) || !is.numeric(counts) || is.complex(counts) ||
      any(!is.finite(counts)) || any(counts < 0) || any(counts != floor(counts)) ||
      any(dim(counts) < 2) || any(rowSums(counts) == 0) || any(colSums(counts) == 0))
    stop("Require a nonnegative integer contingency matrix with positive margins.")
  .bc_test_result(stats::chisq.test(counts, correct = correct), "Chi-square independence test")
}

#' Sign test
#'
#' @details Tests equal probabilities of a positive and negative difference among non-tied observations. For a continuous population this tests the median; the returned interval is for the conditional positive-sign probability, not for the median.
#' @param x Real numeric vector of finite observations.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param conf Confidence level strictly between zero and one.
#' @return An `htest` with sign counts, exact p-value, and an estimate and interval for the positive-sign probability among non-ties.
#' @examples
#' sign_test(1:10, mu = 5)
#' @family hypothesis tests
#' @export
sign_test <- function(x, mu = 0, alternative = "two.sided", conf = 0.95) {
  x <- .bc_vector(x, "x"); .bc_scalar(mu, "mu"); .bc_conf(conf); d <- x - mu; d <- d[d != 0]
  if (!length(d)) stop("No nonzero differences remain after removing ties at mu.")
  a <- stats::binom.test(sum(d > 0), length(d), .5, alternative = alternative, conf.level = conf)
  a$method <- "Sign test (ties at mu excluded)"
  a$data.name <- paste0(deparse1(substitute(x)),
    " (interval for the probability of a positive sign among non-tied observations)")
  a
}

#' One-sample Wilcoxon signed-rank test
#'
#' @details The signed-rank test assumes independent observations and a
#' distribution symmetric about the location under the null hypothesis.
#' Without symmetry, this is not a general test of the median.
#' @param x Real numeric vector of finite observations.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param exact NULL uses the R default. With ties, exact calculations depend on the R version: R 4.6.0 added conditional exact inference with ties.
#' @return An `htest` with signed-rank statistic and p-value for one sample.
#' @examples
#' wilcoxon_one_test(1:10, mu = 5)
#' @family hypothesis tests
#' @export
wilcoxon_one_test <- function(x, mu = 0, alternative = "two.sided", exact = NULL) {
  .bc_exact(exact)
  .bc_vector(x, "x"); .bc_scalar(mu, "mu")
  if (all(x == mu)) stop("No nonzero differences from mu remain for the signed-rank test.", call. = FALSE)
  .bc_test_result(stats::wilcox.test(x, mu = mu, alternative = alternative, exact = exact),
                  "Wilcoxon signed-rank test")
}

#' Wilcoxon rank-sum test for two independent groups
#'
#' @details Rank-sum test for independent groups. A location-shift or median interpretation requires additional distributional assumptions, such as common shape.
#' @param x Real numeric vector of finite observations.
#' @param y Real numeric vector of observations from the second independent group.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param exact NULL uses the R default. With ties, exact calculations depend on the R version: R 4.6.0 added conditional exact inference with ties.
#' @return An `htest` with rank-sum statistic and p-value for independent groups.
#' @examples
#' wilcoxon_two_test(1:10, 13:24)
#' @family hypothesis tests
#' @export
wilcoxon_two_test <- function(x, y, mu = 0, alternative = "two.sided", exact = NULL) {
  .bc_exact(exact)
  .bc_vector(x, "x"); .bc_vector(y, "y"); .bc_scalar(mu, "mu")
  if (all(as.double(x) - mu == y[1L]) && all(y == y[1L]))
    stop("No rank variation remains under the null shift for the Wilcoxon rank-sum test.", call. = FALSE)
  .bc_test_result(stats::wilcox.test(x, y, mu = mu, alternative = alternative, exact = exact),
                  "Wilcoxon rank-sum test")
}

#' Paired Wilcoxon signed-rank test
#'
#' @details Paired signed-rank test: independent pairs with symmetric differences. Ties and zero-difference warnings are retained.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @param mu Hypothesised mean, location, or difference, as specified in Details.
#' @param alternative Alternative hypothesis accepted by the delegated R test.
#' @param exact NULL uses the R default. With ties, exact calculations depend on the R version: R 4.6.0 added conditional exact inference with ties.
#' @return An `htest` with signed-rank statistic and p-value for the position-matched differences.
#' @examples
#' wilcoxon_paired_test(1:10, 2 * (1:10))
#' @family hypothesis tests
#' @export
wilcoxon_paired_test <- function(x, y, mu = 0, alternative = "two.sided", exact = NULL) {
  .bc_exact(exact)
  .bc_pair(x, y); .bc_scalar(mu, "mu")
  d <- as.double(x) - as.double(y)
  if (any(!is.finite(d))) stop("Paired differences overflow; rescale the observations.", call. = FALSE)
  if (all(d == mu)) stop("No nonzero paired differences from mu remain for the signed-rank test.", call. = FALSE)
  x <- as.double(x); y <- as.double(y)
  .bc_test_result(stats::wilcox.test(x, y, paired = TRUE, mu = mu,
                                   alternative = alternative, exact = exact),
                  "Paired Wilcoxon signed-rank test")
}

#' Estimate sample covariance
#'
#' @details Sample covariance, denominator n - 1. Units are the product of the two variable units.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @return A numeric scalar: sample covariance in the product of the variable units.
#' @examples
#' covariance_estimate(1:10, 2 * (1:10))
#' @family descriptive statistics
#' @export
covariance_estimate <- function(x, y) {
  .bc_pair(x, y); a <- stats::cov(x, y)
  if (!is.finite(a)) stop("Covariance overflow; rescale observations.")
  a
}

#' Estimate sample correlation
#'
#' @details Pearson linear correlation or Spearman/Kendall rank association. Correlation does not establish causation.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @param method Method selected from the choices in the function signature.
#' @return A numeric scalar: the requested sample correlation or rank association.
#' @examples
#' correlation_estimate(1:10, 2 * (1:10))
#' @family descriptive statistics
#' @export
correlation_estimate <- function(x, y, method = c("pearson", "spearman", "kendall")) {
  .bc_pair(x, y); method <- match.arg(method)
  if (all(x == x[1L]) || all(y == y[1L]))
    stop("Correlation is undefined for a constant variable.", call. = FALSE)
  if (method == "pearson") {
    data <- .bc_pearson_inputs(x, y)
    x <- data$x; y <- data$y
  }
  a <- stats::cor(x, y, method = method)
  if (!is.finite(a)) stop("Correlation numerical failure; rescale observations.")
  a
}

#' Confidence interval for Pearson correlation
#'
#' @details Approximate Fisher-z interval for Pearson correlation with
#' independent bivariate normal pairs. It requires at least four pairs.
#' Constant variables and correlations that reach +1 or -1 at numerical
#' precision do not give an informative interval. A rank-correlation
#' interval is not substituted.
#' @param x Real numeric vector of finite observations.
#' @param y Second real numeric vector; paired functions match observations by position.
#' @param conf Confidence level strictly between zero and one.
#' @return A one-row `bambagana_interval` table for Pearson correlation, using Fisher-z limits transformed back to the correlation scale.
#' Columns include `estimate`, `lower`, `upper`, `conf`, `method` and
#' `assumptions`. `as.data.frame()` gives the stored numerical table.
#' @examples
#' correlation_ci(1:10, c(2, 4, 3, 6, 5, 8, 7, 10, 9, 12))
#' @family confidence intervals
#' @export
correlation_ci <- function(x, y, conf = 0.95) {
  .bc_conf(conf)
  data <- .bc_correlation_data(x, y, "pearson", interval = TRUE)
  x <- data$x; y <- data$y
  a <- .bc_test_result(stats::cor.test(x, y, conf.level = conf, method = "pearson"),
                       "Pearson correlation interval")
  .bc_ci(a$estimate, a$conf.int, conf, "Fisher-z Pearson correlation",
    "Approximate Fisher-z interval for independent bivariate normal observations.",
    context = c("Number of pairs" = length(x)), parameter = "Pearson correlation")
}

#' Fit an ordinary least-squares model
#'
#' @details Fits a full-rank ordinary least-squares model. All response and
#' predictor variables must be columns of `data`; transformations such as
#' `log(x)` and `I(x^2)` are allowed. Missing values, multivariate responses,
#' rank deficiency and no residual degrees of freedom are rejected. Classical
#' inference needs a correctly specified linear mean, independent errors and
#' constant positive variance. Normal errors give exact finite-sample inference.
#' @param formula Linear-model formula.
#' @param data Data frame containing model variables.
#' @return A full-rank `lm` object, including the saved design matrix and response.
#' @examples
#' ols_fit(mpg ~ wt, mtcars)
#' @family regression and ANOVA
#' @export
ols_fit <- function(formula, data) {
  if (!inherits(formula, "formula") || !is.data.frame(data))
    stop("Provide a formula and data frame.", call. = FALSE)
  .bc_model_variables(all.vars(stats::terms(formula, data = data)), data, "data")
  model <- stats::lm(formula, data = data, na.action = stats::na.fail, x = TRUE, y = TRUE)
  .bc_lm(model)
  if (!is.numeric(model$y) || !is.null(dim(model$y)) || any(!is.finite(model$x)) || any(!is.finite(model$y)))
    stop("Require one finite numeric response and a finite design matrix.")
  model
}

#' Confidence intervals for regression coefficients
#'
#' @details Classical coefficient t intervals for a full-rank linear model
#' with positive, representable residual variance. These are not robust to
#' heteroscedasticity or clustering.
#' @param model Fitted linear or ANOVA model as appropriate.
#' @param conf Confidence level strictly between zero and one.
#' @return A matrix of lower and upper limits with one row per regression coefficient.
#' @examples
#' ols_coef_ci(ols_fit(mpg ~ wt, mtcars))
#' @family regression and ANOVA
#' @export
ols_coef_ci <- function(model, conf = 0.95) {
  .bc_conf(conf); .bc_lm_interval(model)
  stats::confint(model, level = conf)
}

#' Confidence and prediction intervals for a linear model
#'
#' @details A confidence interval estimates the mean response; a prediction
#' interval concerns one future observation under the same error variance.
#' Both require positive, representable residual variance, and the predictor
#' variables must be columns in `newdata`. Transformations in the fitted
#' formula are applied to those columns.
#' @param model Fitted linear or ANOVA model as appropriate.
#' @param newdata Data frame of predictor values for predictions.
#' @param conf Confidence level strictly between zero and one.
#' @param interval Mean-response confidence interval or future-observation prediction interval.
#' @return A matrix with fitted value and lower and upper limits for each row of `newdata`.
#' @examples
#' ols_predict_ci(ols_fit(mpg ~ wt, mtcars), data.frame(wt = c(2, 3)))
#' @family regression and ANOVA
#' @export
ols_predict_ci <- function(model, newdata, conf = 0.95, interval = c("confidence", "prediction")) {
  .bc_conf(conf); interval <- match.arg(interval)
  if (!is.data.frame(newdata)) stop("newdata must be a data frame.", call. = FALSE)
  .bc_lm_interval(model)
  .bc_model_variables(all.vars(stats::delete.response(stats::terms(model))), newdata, "newdata")
  a <- stats::predict(model, newdata = newdata, interval = interval, level = conf, na.action = stats::na.fail)
  if (any(!is.finite(a))) stop("Prediction contains nonfinite results.")
  a
}

#' One-way analysis of variance
#'
#' @details One-way classical ANOVA with independent normal errors and common positive variance. For heterogeneous variances use a suitable alternative rather than treating this as robust ANOVA.
#' @param x Real numeric vector of finite observations.
#' @param group Group labels, one per observation.
#' @return An `aov` object for the one-way model; `summary()` gives its ANOVA table.
#' @examples
#' anova_oneway(c(1:5, 3:7), rep(c("A", "B"), each = 5))
#' @family regression and ANOVA
#' @export
anova_oneway <- function(x, group) {
  x <- .bc_vector(x, "x")
  if (!(is.character(group) || is.factor(group) || is.logical(group) ||
        (is.numeric(group) && !is.complex(group))) || !is.null(dim(group)) ||
      length(group) != length(x) || anyNA(group) ||
      (is.numeric(group) && any(!is.finite(group))))
    stop("group must be a vector with one nonmissing, finite label per observation.", call. = FALSE)
  group <- factor(group)
  if (nlevels(group) < 2L || length(x) <= nlevels(group)) stop("Require at least two groups and positive residual degrees of freedom.")
  if (!any(vapply(split(x, group), function(z) any(z != z[1L]), logical(1L))))
    stop("ANOVA requires positive within-group variation.", call. = FALSE)
  stats::aov(response ~ group, data = data.frame(response = x, group = group))
}

#' Tukey pairwise comparisons after ANOVA
#'
#' @details Tukey simultaneous pairwise comparisons using a single-stratum aov model. Inherits ANOVA assumptions; R adjustments for unbalanced designs have limits.
#' @param model Fitted linear or ANOVA model as appropriate.
#' @param conf Confidence level strictly between zero and one.
#' @return A `TukeyHSD` object with pairwise differences, simultaneous interval limits and adjusted p-values.
#' @examples
#' anova_tukey(anova_oneway(c(1:5, 3:7), rep(c("A", "B"), each = 5)))
#' @family regression and ANOVA
#' @export
anova_tukey <- function(model, conf = 0.95) {
  .bc_conf(conf)
  if (!inherits(model, "aov") || inherits(model, "aovlist")) stop("Provide a single-stratum aov model.")
  residuals <- stats::residuals(model)
  mse <- sum(residuals^2) / stats::df.residual(model)
  if (!is.finite(mse) || mse <= 0)
    stop("Tukey comparisons require positive, representable residual variation.", call. = FALSE)
  out <- stats::TukeyHSD(model, conf.level = conf)
  if (any(!is.finite(unlist(out, use.names = FALSE))))
    stop("Tukey comparisons are undefined for this fitted model.", call. = FALSE)
  out
}

#' Power for a t test of a mean or mean difference
#'
#' @details Normal-model t-test power. For two samples, `n` is per group
#' and the planning model assumes equal group sizes and variances. For a
#' paired design, use the SD of within-pair differences. With
#' `alternative = "two.sided"`, rejection in either tail counts towards
#' power. With `alternative = "one.sided"`, a positive `delta` is in the
#' planned rejection direction and a negative value is in the opposite direction.
#' @param n Whole number of observations, or observations per group, at least two.
#' @param delta Planned mean difference, in the measurement units.
#' @param sd Positive planning standard deviation; for paired designs use the SD of differences.
#' @param alpha Significance level strictly between zero and one.
#' @param type One-sample, two-sample, or paired t-test design.
#' @param alternative Either `two.sided` or `one.sided` for power planning.
#' @return A `power.htest` object with calculated power and the planning inputs.
#' @examples
#' mean_power(30, delta = 0.5)
#' @family planning and utilities
#' @export
mean_power <- function(n, delta, sd = 1, alpha = 0.05, type = c("one.sample", "two.sample", "paired"), alternative = c("two.sided", "one.sided")) {
  .bc_scalar(n, "n", positive = TRUE); .bc_scalar(delta, "delta"); .bc_scalar(sd, "sd", positive = TRUE); .bc_scalar(alpha, "alpha", probability = TRUE)
  if (n < 2 || n != floor(n)) stop("n must be a whole number at least 2.")
  type <- match.arg(type); alternative <- match.arg(alternative)
  stats::power.t.test(n = n, delta = delta, sd = sd, sig.level = alpha,
    type = type, alternative = alternative, strict = TRUE)
}

#' Sample size for a t test of a mean or mean difference
#'
#' @details Finds the smallest whole number (at least two) whose
#' model-based t-test power attains the target. Two-sample sizes are per group;
#' for paired designs, `sd` describes within-pair differences. Use a positive
#' effect magnitude, in the planned rejection direction for a one-sided test.
#' These calculations do not guarantee power under arbitrary distributions.
#' @param delta Planned mean difference, in the measurement units.
#' @param sd Positive planning standard deviation; for paired designs use the SD of differences.
#' @param power Target power strictly between alpha and one.
#' @param alpha Significance level strictly between zero and one.
#' @param type One-sample, two-sample, or paired t-test design.
#' @param alternative Either `two.sided` or `one.sided` for power planning.
#' @return A one-row data frame with the minimum `n`, target and achieved power, and the planning inputs.
#' @examples
#' sample_size_mean(delta = 0.5)
#' @family planning and utilities
#' @export
sample_size_mean <- function(delta, sd = 1, power = 0.8, alpha = 0.05, type = c("one.sample", "two.sample", "paired"), alternative = c("two.sided", "one.sided")) {
  .bc_scalar(delta, "delta", positive = TRUE); .bc_scalar(sd, "sd", positive = TRUE)
  .bc_scalar(power, "power", probability = TRUE); .bc_scalar(alpha, "alpha", probability = TRUE)
  if (power <= alpha) stop("Target power must exceed alpha.")
  type <- match.arg(type); alternative <- match.arg(alternative)
  # Two adjacent candidate sizes must be distinguishable as doubles.
  limit <- 2^.Machine$double.digits - 1
  no_size <- function()
    stop("The required sample size cannot be represented as a whole number at this effect size and target power.",
         call. = FALSE)
  power_at <- function(n) {
    p <- mean_power(n, delta, sd, alpha, type, alternative)$power
    if (!is.finite(p)) no_size()
    p
  }
  p2 <- power_at(2)
  if (p2 >= power) {
    n <- 2
    achieved <- p2
  } else {
    a <- tryCatch(stats::power.t.test(delta = delta, sd = sd, power = power, sig.level = alpha,
      type = type, alternative = alternative, strict = TRUE), error = function(e) NULL)
    n <- if (is.null(a) || !is.finite(a$n)) limit else min(limit, max(3, ceiling(a$n)))
    achieved <- power_at(n)
    if (achieved < power) {
      if (n == limit) no_size()
      lo <- n
      hi <- n + 1
      achieved <- power_at(hi)
      if (achieved < power) {
        lo <- hi
        hi <- limit
        achieved <- power_at(hi)
        if (achieved < power) no_size()
      }
    } else {
      lo <- 2
      hi <- n
      if (n > 3 && power_at(n - 1) < power) lo <- n - 1
    }
    # Maintain an insufficient lower bound and a sufficient upper bound.
    while (hi - lo > 1) {
      mid <- lo + floor((hi - lo) / 2)
      candidate <- power_at(mid)
      if (candidate >= power) {
        hi <- mid
        achieved <- candidate
      } else lo <- mid
    }
    n <- hi
  }
  data.frame(n = n, target_power = power, achieved_power = achieved,
    delta = delta, sd = sd, alpha = alpha, type = type, alternative = alternative)
}
