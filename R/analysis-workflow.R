#' Read tabular data
#'
#' @param input A data frame or the path to a local CSV file.
#' @param source Optional short dataset label for reports.
#' @param na_strings CSV-only character vector of missing-value codes in
#'   addition to blank fields. The default `NULL` recognises `"NA"`;
#'   use `character()` to treat only blank fields as missing.
#' @details CSV fields remain text until the data check assigns column roles.
#' A declared group, occasion or outcome label takes precedence over a
#' missing-value code with the same spelling. Use a separate code for missing
#' values if a participant ID matches a code in `na_strings`.
#' Remove blank separator lines. To record a missing value in a one-column
#' file, enter an explicit code such as `NA`. Blank fields in a row with
#' other entries are treated as missing.
#' @return A tabular input object. No rows are omitted.
#' @examples
#' file <- tempfile(fileext = ".csv")
#' utils::write.csv(data.frame(id = c("01", "02"), score = c(8, NA)),
#'                  file, row.names = FALSE)
#' input <- bambagana_read(file, na_strings = "NA")
#' input
#' unlink(file)
#' @export
bambagana_read <- function(input, source = NULL, na_strings = NULL) {
  from_file <- is.character(input) && length(input) == 1L &&
    !is.na(input) && nzchar(input)
  if (!is.null(na_strings) && (!is.character(na_strings) ||
        !is.null(dim(na_strings)) || anyNA(na_strings))) {
    stop("na_strings must be a character vector without missing values.", call. = FALSE)
  }
  if (from_file) {
    if (tolower(tools::file_ext(input)) != "csv" ||
        !file.exists(input) || dir.exists(input)) {
      stop("Provide a data frame or an existing local CSV file.", call. = FALSE)
    }
    input <- path.expand(input)
    label <- basename(input)
    widths <- utils::count.fields(input, sep = ",", quote = '"',
                                 comment.char = "", blank.lines.skip = FALSE)
    # count.fields() gives NA for physical lines continued inside a quote,
    # and zero for a blank record outside quotes.
    widths <- widths[!is.na(widths)]
    if (any(widths == 0L))
      stop("CSV contains a blank record. Remove blank separator lines or mark the missing value explicitly, for example with NA.",
           call. = FALSE)
    if (length(widths) < 2L || any(widths != widths[1L])) {
      stop("CSV header and rows must have the same number of fields.", call. = FALSE)
    }
    # Read CSV fields as text so identifiers such as 001 are not silently
    # changed before their roles are known.
    d <- utils::read.csv(input, check.names = FALSE, colClasses = "character",
                         row.names = NULL, na.strings = "", fill = FALSE,
                         blank.lines.skip = FALSE, fileEncoding = "UTF-8-BOM")
    na_strings <- if (is.null(na_strings)) "NA" else setdiff(unique(na_strings), "")
  } else if (is.data.frame(input)) {
    if (!is.null(na_strings))
      stop("Use R NA values in data frames; na_strings is for CSV files.", call. = FALSE)
    d <- as.data.frame(input)
    label <- "R data frame"
  } else stop("Provide a data frame or an existing local CSV file.", call. = FALSE)
  nm <- names(d)
  if (!nrow(d) || !length(nm) || anyNA(nm) || any(!nzchar(trimws(nm))) ||
      anyDuplicated(nm)) stop("Require rows and unique, nonempty column names.", call. = FALSE)
  if (!is.null(source)) {
    if (!is.character(source) || length(source) != 1L ||
        is.na(source) || !nzchar(trimws(source))) {
      stop("source must be a nonempty dataset label.", call. = FALSE)
    }
    label <- source
  }
  structure(list(data = d, source = label, csv = from_file, na_strings = na_strings),
            class = "bambagana_data")
}

# The md5 is a content identifier, not a security credential. Only the
# digest leaves this function; no observations appear in the audit.
.bc_input_fingerprint <- function(x) {
  path <- tempfile("bambagana-fingerprint-")
  on.exit(unlink(path))
  writeBin(serialize(x, NULL, version = 2L), path)
  unname(as.character(tools::md5sum(path)))
}

.bc_workflow_assumptions <- function(method) {
  switch(method,
    t = "Independent observations; exact under normal sampling with positive variance",
    percentile = "Independent, identically distributed observations; resampling must represent the sample variation",
    basic = "Independent, identically distributed observations; resampling must represent the sample variation",
    normal = "Independent, identically distributed observations; assess the normal approximation to the sampling distribution",
    bca = "Independent, identically distributed observations with a nondegenerate bootstrap and jackknife",
    welch = "Observations must be independent within and between groups. Welch's method allows unequal variances and uses approximate degrees of freedom.",
    pooled = "Independent normal groups with a common positive variance for exact inference",
    paired_t = "Independent pairs; exact under normal sampling of the within-pair differences with positive variance",
    wilson = "Independent Bernoulli trials with a common event probability. Coverage is approximate.",
    exact = "Independent Bernoulli trials with a common event probability; conservative exact interval",
    newcombe = "Two independent binomial groups; approximate score interval for the risk difference",
    legacy = "Two independent binomial groups and adequate counts for a normal approximation",
    exact_mcnemar = "Independent pairs; under the null the two directions of discordance are equally likely")
}

.bc_workflow_methods <- function(design) {
  switch(design,
    one_mean = c(t = "One-sample t interval",
      percentile = "Percentile bootstrap interval", basic = "Basic bootstrap interval",
      normal = "Normal bootstrap interval", bca = "BCa bootstrap interval"),
    independent_means = c(welch = "Welch interval", pooled = "Pooled t interval (equal variances)"),
    paired_mean = c(paired_t = "t interval for within-participant differences"),
    one_proportion = c(wilson = "Wilson score interval", exact = "Clopper-Pearson interval"),
    independent_proportions = c(newcombe = "Newcombe score interval",
      legacy = "Asymptotic interval with continuity correction"),
    paired_proportion = c(exact_mcnemar = "Exact conditional test of discordant pairs"))
}

#' Check data against a declared study design
#'
#' @param data A data frame or the result of bambagana_read().
#' @param design One of one_mean, independent_means, paired_mean, one_proportion,
#'   independent_proportions or paired_proportion.
#' @param outcome Name of the measurement or binary outcome column.
#' @param group Name of the independent-group column, when applicable.
#' @param groups Two group labels in contrast order (first minus second).
#' @param id Participant ID column for paired data. Optional unique
#'   observation ID column for independent data.
#' @param time Name of the occasion column for paired data in long format.
#' @param occasions Two occasion labels in order (second minus first).
#' @param event,non_event Distinct declared labels for binary outcomes.
#' @param missing Whether to stop or explicitly omit incomplete cases or pairs.
#' @param include Optional logical vector with one nonmissing value per input row.
#'   FALSE marks a row excluded by the declared inclusion rule.
#' @param inclusion_rule Description of the inclusion rule, required when
#'   include excludes any row.
#' @param sampling Declare independent units (independent pairs for paired data).
#'   Clustered, survey and other repeated-measure designs are not supported.
#' @return Checked inputs, an eligibility table with method-specific cautions,
#'   and an audit record. For paired data the audit counts pairs with a missing
#'   visit separately from matched pairs with a missing outcome, and reports
#'   how many rows were excluded for each reason.
#' @examples
#' scores <- data.frame(group = rep(c("A", "B"), each = 3),
#'                      score = c(4, 7, 8, 3, 4, 6))
#' checked <- bambagana_check(scores, "independent_means", "score",
#'   group = "group", groups = c("A", "B"))
#' checked$methods
#' @seealso [bambagana_read()], [bambagana_analyse()]
#' @export
bambagana_check <- function(data, design, outcome, group = NULL, groups = NULL,
                            id = NULL, time = NULL, occasions = NULL,
                            event = NULL, non_event = NULL, missing = c("error", "omit"),
                            sampling = c("independent_units", "clustered", "survey", "repeated"),
                            include = NULL, inclusion_rule = NULL) {
  designs <- c("one_mean", "independent_means", "paired_mean", "one_proportion",
               "independent_proportions", "paired_proportion")
  if (length(design) != 1L || is.na(design) || !design %in% designs) {
    stop("Declare a supported study design.", call. = FALSE)
  }
  missing <- match.arg(missing)
  sampling <- match.arg(sampling)
  if (sampling != "independent_units") {
    stop("This workflow does not support that sampling design.", call. = FALSE)
  }
  if (!inherits(data, "bambagana_data")) data <- bambagana_read(data)
  d <- data$data
  read <- nrow(d)
  fingerprint <- .bc_input_fingerprint(d)
  if (is.null(include)) include <- rep(TRUE, read)
  if (!is.logical(include) || !is.null(dim(include)) || length(include) != read || anyNA(include))
    stop("include must contain one nonmissing logical value per input row.", call. = FALSE)
  if (is.null(inclusion_rule) && all(include)) inclusion_rule <- "All input rows"
  if (!is.character(inclusion_rule) || length(inclusion_rule) != 1L ||
      is.na(inclusion_rule) || !nzchar(trimws(inclusion_rule)))
    stop("Describe the inclusion rule explicitly.", call. = FALSE)
  positions <- which(include)
  d <- d[positions, , drop = FALSE]
  paired <- design %in% c("paired_mean", "paired_proportion")
  grouped <- design %in% c("independent_means", "independent_proportions")
  binary <- endsWith(design, "proportion") || endsWith(design, "proportions")
  one_label <- function(z) length(z) == 1L && !is.na(z) && nzchar(trimws(as.character(z)))
  col <- function(z, role) {
    if (!is.character(z) || !one_label(z) || !z %in% names(d))
      stop("Name an existing column for ", role, ".", call. = FALSE)
    x <- d[[z]]
    if (!is.atomic(x) || !is.null(dim(x))) {
      stop("Column for ", role, " must be a vector.", call. = FALSE)
    }
    x
  }
  labels <- function(z, arg) {
    if (length(z) != 2L || anyNA(z) || any(!nzchar(trimws(as.character(z)))) ||
        anyDuplicated(as.character(z))) stop("Declare two distinct ", arg, " labels.", call. = FALSE)
    as.character(z)
  }
  is_missing <- function(x, declared = NULL) {
    x_text <- as.character(x)
    is.na(x) | !nzchar(trimws(x_text)) |
      (isTRUE(data$csv) & x_text %in% data$na_strings & !x_text %in% declared)
  }
  if (!paired && (!is.null(time) || !is.null(occasions)))
    stop("Time and occasions require a paired design.", call. = FALSE)
  if (!grouped && (!is.null(group) || !is.null(groups)))
    stop("Group and groups require an independent-group design.", call. = FALSE)
  if (!binary && (!is.null(event) || !is.null(non_event)))
    stop("Event labels require a binary outcome design.", call. = FALSE)
  roles <- c(outcome, id, if (paired) time, if (grouped) group)
  if (!paired && !is.null(id)) {
    keys <- col(id, "observation ID")
    if (any(is_missing(keys)) || anyDuplicated(as.character(keys)))
      stop("Independent observation IDs must be nonmissing and unique; check any CSV missing-value codes.",
           call. = FALSE)
  }
  if (anyDuplicated(roles)) stop("Use a different column for each role.", call. = FALSE)
  y <- col(outcome, "outcome")
  if (binary) {
    if (!one_label(event) || !one_label(non_event) || as.character(event) == as.character(non_event))
      stop("Declare distinct event and non_event labels.", call. = FALSE)
    raw <- as.character(y)
    no_y <- is_missing(y, c(as.character(event), as.character(non_event)))
    if (any(!no_y & !raw %in% c(as.character(event), as.character(non_event))))
      stop("Outcome contains a value outside the declared binary labels.", call. = FALSE)
    y <- as.integer(raw == as.character(event))
  } else {
    no_y <- is_missing(y)
    if (is.character(y) && isTRUE(data$csv)) {
      y[no_y] <- NA_character_
      y <- suppressWarnings(as.numeric(y))
      if (any(!no_y & is.na(y))) stop("CSV outcome has a nonnumeric value.", call. = FALSE)
    }
    if (!is.numeric(y) || is.complex(y) || inherits(y, c("Date", "POSIXt", "difftime")) ||
        any(!is.finite(y[!no_y]))) stop("Outcome must contain finite numeric measurements.", call. = FALSE)
    y <- as.double(y)
  }
  y[no_y] <- NA
  dropped <- 0L
  incomplete <- 0L
  excluded_pairs <- NULL
  contrast <- NULL
  if (paired) {
    key <- col(id, "participant ID")
    visit <- col(time, "occasion")
    lev <- labels(occasions, "occasion")
    if (any(is_missing(key) | is_missing(visit, lev))) {
      stop("Missing participant ID or occasion: pairs cannot be identified. Check any CSV missing-value codes.",
           call. = FALSE)
    }
    key <- as.character(key); visit <- as.character(visit)
    if (any(!visit %in% lev)) stop("Unexpected occasion; subset or correct the data.", call. = FALSE)
    if (anyDuplicated(data.frame(key, visit)))
      stop("Duplicate participant ID and occasion.", call. = FALSE)
    first <- which(visit == lev[1L]); second <- which(visit == lev[2L])
    ids <- unique(c(key[first], key[second]))
    ia <- first[match(ids, key[first])]; ib <- second[match(ids, key[second])]
    matched <- !is.na(ia) & !is.na(ib)
    missing_outcome <- matched & (is.na(y[ia]) | is.na(y[ib]))
    keep <- matched & !missing_outcome
    excluded_pairs <- c(missing_visit = sum(!matched),
                        missing_outcome = sum(missing_outcome))
    incomplete <- sum(excluded_pairs)
    if (incomplete && missing == "error")
      stop("Incomplete or unmatched pairs (", excluded_pairs[["missing_visit"]],
        " missing a visit; ", excluded_pairs[["missing_outcome"]],
        " with both visits but a missing outcome). Correct the data or use missing = 'omit'.",
        call. = FALSE)
    a <- y[ib[keep]]; b <- y[ia[keep]]
    retained <- positions[c(ia[keep], ib[keep])]
    dropped <- nrow(d) - 2 * length(a)
    contrast <- paste(lev[2], "minus", lev[1])
  } else if (grouped) {
    g <- col(group, "group")
    lev <- labels(groups, "group")
    if (any(is_missing(g, lev)))
      stop("Group labels cannot be missing; check any CSV missing-value codes.", call. = FALSE)
    g <- as.character(g)
    if (any(!g %in% lev)) stop("Unexpected group; subset or correct the data.", call. = FALSE)
    dropped <- sum(no_y)
    retained <- positions[!no_y]
    a <- y[!no_y & g == lev[1]]
    b <- y[!no_y & g == lev[2]]
    contrast <- paste(lev[1], "minus", lev[2])
  } else {
    a <- y[!no_y]; b <- NULL
    dropped <- sum(no_y)
    retained <- positions[!no_y]
  }
  if (!paired && dropped && missing == "error")
    stop("Missing outcomes; correct the data or use missing = 'omit'.", call. = FALSE)
  minimum <- if (binary) 1L else 2L
  if (length(a) < minimum || ((paired || grouped) && length(b) < minimum))
    stop("Too few usable observations for the declared analysis.", call. = FALSE)
  m <- .bc_workflow_methods(design)
  allowed <- rep(TRUE, length(m))
  reasons <- rep("Input checks passed for the declared design", length(m))
  if (design == "one_mean") {
    constant <- all(a == a[1])
    allowed[names(m) == "t"] <- !constant
    allowed[names(m) == "bca"] <- length(a) >= 3L && !constant
    if (constant) reasons[names(m) == "t"] <- "Requires positive sample variation"
    if (!allowed[names(m) == "bca"]) reasons[names(m) == "bca"] <- "Requires three or more observations and positive sample variation"
    # Extreme numerical cases remain subject to checks by the original routines.
  }
  if (design == "paired_mean") {
    differences <- a - b
    if (any(!is.finite(differences))) stop("Paired differences overflow; rescale the measurements.", call. = FALSE)
    spread <- stats::var(differences)
    if (!is.finite(spread) || spread <= 0) {
      allowed[] <- FALSE
      reasons[] <- "The paired differences require positive, representable sample variation"
    }
  }
  if (design == "independent_means") {
    spreads <- c(stats::var(a), stats::var(b))
    if (any(!is.finite(spreads)) || !any(spreads > 0)) {
      allowed[] <- FALSE
      reasons[] <- "The two-sample t method requires representable variation in at least one group"
    }
  }
  if (design == "independent_proportions") {
    legacy <- names(m) == "legacy"
    group_sizes <- c(length(a), length(b))
    events <- sum(a) + sum(b)
    total <- sum(group_sizes)
    if (events == 0 || events == total) {
      allowed[legacy] <- FALSE
      reasons[legacy] <- "Zero pooled margin: the legacy interval degenerates"
    } else {
      # Expected event and non-event counts under the common-proportion model.
      pooled <- events / total
      expected_counts <- cbind(group_sizes * pooled, group_sizes * (1 - pooled))
      if (any(expected_counts < 5)) {
        reasons[legacy] <- paste(
          "Caution: an expected cell count is below 5;",
          "the legacy normal approximation may be unreliable"
        )
      }
    }
  }
  used <- if (paired) 2L * length(a) else length(a) + length(b)
  # A missing visit leaves one observed row; a missing outcome removes both
  # rows of an otherwise matched pair. Apply the inclusion rule first.
  excluded_rows <- if (paired) {
    excluded_pairs * c(missing_visit = 1L, missing_outcome = 2L)
  } else c(missing_outcome = dropped)
  audit <- list(source = data$source, input_fingerprint = fingerprint,
    fingerprint_algorithm = "MD5 of R serialization version 2",
    design = design, sampling = sampling,
    columns = list(outcome = outcome, group = if (grouped) group, id = id,
                   time = if (paired) time),
    group_order = if (grouped) as.character(groups),
    occasions = if (paired) as.character(occasions),
    event = if (binary) event, non_event = if (binary) non_event,
    csv_missing_codes = if (isTRUE(data$csv)) c("", data$na_strings) else NULL,
    missing_policy = missing, read = read, used = used, excluded = read - used,
    inclusion_rule = inclusion_rule, excluded_by_rule = sum(!include),
    excluded_after_rule = dropped,
    missing_outcomes_after_rule = sum(no_y), incomplete_pairs = incomplete,
    excluded_pairs = excluded_pairs,
    exclusion_counts = c(inclusion_rule = sum(!include), excluded_rows),
    n = if (paired) c(pairs = length(a)) else if (grouped)
      c(group_1 = length(a), group_2 = length(b)) else c(observations = length(a)),
    contrast = contrast,
    assumptions_to_review = c(
      if (paired) "Pairs must be independent of one another" else "Observations must be independent",
      if (binary) "Check event coding and the binomial model" else "Check the sampling and distributional assumptions of the chosen method",
      if (grouped) "The groups must be independent"))
  structure(list(a = a, b = b, retained_rows = sort(retained),
    methods = data.frame(method = names(m), description = unname(m),
      eligible = allowed, reason = reasons,
      assumptions = vapply(names(m), .bc_workflow_assumptions, character(1L))),
    audit = audit),
    class = "bambagana_checked")
}

.bc_workflow_seed <- function(seed, expr) {
  if (is.null(seed)) return(force(expr))
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed != floor(seed) || seed < 0 || seed > .Machine$integer.max)
    stop("seed must be a nonnegative integer.", call. = FALSE)
  present <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (present) old <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (present) assign(".Random.seed", old, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(seed)
  force(expr)
}

.bc_workflow_method <- function(a, b, design, method, conf, B) {
  switch(design,
    one_mean = mean_t_ci(a, conf),
    independent_means = mean_difference_ci(a, b, conf, var_equal = method == "pooled"),
    paired_mean = paired_mean_ci(a, b, conf),
    one_proportion = proportion_ci(sum(a), length(a), conf, method = method),
    independent_proportions = proportion_difference_ci(sum(a), length(a),
      sum(b), length(b), conf, method = method),
    paired_proportion = {
      up <- sum(a == 1L & b == 0L); down <- sum(a == 0L & b == 1L)
      d <- up + down
      list(estimate = mean(a - b), discordant = d, up = up, down = down,
           p.value = if (d) stats::binom.test(up, d, p = 0.5)$p.value else 1,
           status = if (d) "tested" else "no discordant pairs",
           method = "Exact conditional McNemar test")
    })
}

.bc_workflow_controls <- function(design, conf, alpha, explicit_conf) {
  if (design == "paired_proportion") {
    if (explicit_conf && !is.null(conf))
      stop("conf does not apply to the paired binary test; use alpha for a test verdict.",
           call. = FALSE)
    if (!is.null(alpha)) .bc_scalar(alpha, "alpha", probability = TRUE)
  } else {
    .bc_conf(conf)
    if (!is.null(alpha))
      stop("alpha applies to a hypothesis test, not to an interval; use conf.",
           call. = FALSE)
  }
}

.bc_workflow_boot_result <- function(bootstrap, method, n, B, conf) {
  row <- bootstrap$table[match(method, bootstrap$table$method), , drop = FALSE]
  structure(list(estimate = row$estimate, lower = row$lower, upper = row$upper,
                 bootstrap_means = bootstrap$draws, n = n, B = B,
                 conf = conf, method = method, bootstrap_se = bootstrap$se,
                 diagnostics = list(constant_data = bootstrap$se == 0,
                                    degenerate_interval = row$lower == row$upper,
                                    expected_tail_resamples = B * (1 - conf) / 2,
                                    rescaled = bootstrap$rescaled)),
            class = c("bootmean_ci", "mean_ci"))
}

#' Run a method on checked data
#'
#' @param checked Result of bambagana_check().
#' @param method One of the eligible method names shown by the check.
#' @param conf Confidence level for intervals. Omit for the paired binary test.
#' @param alpha Optional significance threshold for the paired binary test.
#'   Omit when estimating a confidence interval.
#' @param B Number of bootstrap resamples, when relevant.
#' @param seed Optional bootstrap seed; preserves the caller's RNG state.
#' @param compare Optional alternative method names to run on these same data.
#' @return An analysis with a numerical table, a named list of method results
#'   and an audit record. A paired binary test has no risk-difference interval.
#' @details The checked analysis uses ordinary resampling with
#' `boot::boot()`. Bootstrap methods share resamples when compared.
#' With the same data and seed, adding a method leaves existing results
#' unchanged. Direct calls to [bootstrap_mean_ci()] use that function's
#' own resampling procedure.
#' @examples
#' scores <- data.frame(score = c(2, 4, 5, 6, 8, 11, 15))
#' checked <- bambagana_check(scores, "one_mean", "score")
#' fit <- bambagana_analyse(checked, "t", compare = "percentile",
#'                          B = 499, seed = 1998)
#' fit$table
#' @seealso [bambagana_check()], [compare_mean_ci()]
#' @export
bambagana_analyse <- function(checked, method, conf = 0.95, alpha = NULL,
                              B = 2000, seed = NULL, compare = NULL) {
  if (!inherits(checked, "bambagana_checked"))
    stop("Run bambagana_check() before analysing.", call. = FALSE)
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      (!is.null(compare) && !is.character(compare)) || anyNA(compare)) {
    stop("Supply one primary method and optional alternative method names.", call. = FALSE)
  }
  methods <- unique(c(method, compare))
  eligible <- checked$methods$method[checked$methods$eligible]
  if (any(!methods %in% eligible)) stop("Select eligible methods from the data check.", call. = FALSE)
  design <- checked$audit$design
  .bc_workflow_controls(design, conf, alpha, !missing(conf))
  a <- checked$a; b <- checked$b
  boot_methods <- if (design == "one_mean") setdiff(methods, "t") else character()
  is_boot <- length(boot_methods) > 0L
  shared <- length(boot_methods) > 1L
  tabrow <- function(z, label, binary_test = FALSE) {
    p <- if (binary_test) z$p.value else NA_real_
    status <- if (binary_test) z$status else "estimated"
    data.frame(method = label, estimate = unname(z$estimate),
      lower = if (binary_test) NA_real_ else unname(z$lower),
      upper = if (binary_test) NA_real_ else unname(z$upper),
      p.value = p, confidence_level = if (binary_test) NA_real_ else conf,
      threshold = if (is.null(alpha) || !binary_test) NA_real_ else alpha,
      decision = if (!is.null(alpha) && binary_test && status == "tested")
        if (p <= alpha) "reject" else "do not reject" else NA_character_,
      status = status)
  }
  boot_result <- if (is_boot) .bc_workflow_seed(seed,
    .bc_compare_mean_ci(a, B, conf, boot_methods, keep_bootstrap = TRUE)) else NULL
  if (is_boot && !all(a == a[1L]) && any(boot_result$table$width == 0))
    warning("An empirical bootstrap interval has zero width for nonconstant data; inspect the resamples.",
            call. = FALSE)
  raw <- stats::setNames(lapply(methods, function(m) {
    if (m %in% boot_methods) .bc_workflow_boot_result(boot_result, m, length(a), B, conf)
    else .bc_workflow_method(a, b, design, m, conf, B)
  }), methods)
  if (design == "independent_means") raw <- lapply(raw, function(x) {
    group_table <- attr(x, "console_groups", exact = TRUE)
    if (is.data.frame(group_table) && nrow(group_table) == 2L) {
      group_table$Group <- checked$audit$group_order
      attr(x, "console_groups") <- group_table
    }
    x
  })
  tbl <- do.call(rbind, lapply(seq_along(methods), function(i)
    tabrow(raw[[i]], methods[i], design == "paired_proportion")))
  rownames(tbl) <- NULL
  if (design == "paired_proportion") {
    z <- raw[[1L]]
    tbl$switched_to_event <- z$up
    tbl$switched_from_event <- z$down
    tbl$discordant_pairs <- z$discordant
  }
  audit <- checked$audit
  audit$primary_method <- method; audit$compared_methods <- setdiff(methods, method)
  audit$confidence_level <- if (design != "paired_proportion") conf else NULL
  audit$significance_threshold <- if (design == "paired_proportion") alpha else NULL
  audit$units <- if (endsWith(design, "proportion") ||
                    endsWith(design, "proportions")) "proportion scale" else "measurement units"
  audit$package_version <- as.character(utils::packageVersion("bambaganaCI"))
  audit$r_version <- paste(R.version$major, R.version$minor, sep = ".")
  audit$bootstrap <- if (is_boot) list(replicates = B, supplied_seed = seed,
    rng_kind = RNGkind(), engine = "boot::boot", simulation = "ordinary",
    simple = TRUE, shared_resamples = shared) else NULL
  if (design == "paired_proportion") audit$test_null <-
    "The two directions of change are equally likely among discordant pairs"
  audit$method_assumptions <- stats::setNames(
    vapply(methods, .bc_workflow_assumptions, character(1L)), methods)
  structure(list(table = tbl, audit = audit, result = raw), class = "bambagana_analysis")
}

.bc_workflow_display <- function(x) {
  a <- x$audit
  labels <- c(t = "Student t", percentile = "Percentile", basic = "Basic",
    normal = "Normal", bca = "BCa", welch = "Welch t", pooled = "Pooled t",
    paired_t = "Paired t", wilson = "Wilson", exact = "Exact binomial",
    newcombe = "Newcombe", legacy = "Normal approx.", exact_mcnemar = "Exact McNemar")
  target <- switch(a$design,
    one_mean = paste("Mean of", a$columns$outcome),
    independent_means = paste("Difference in mean", a$columns$outcome),
    paired_mean = paste("Mean change in", a$columns$outcome),
    one_proportion = paste("Proportion for event", a$event),
    independent_proportions = paste("Difference in proportions for event", a$event),
    paired_proportion = paste("Change in proportion for event", a$event))
  n <- unname(a$n)
  sample <- if ("pairs" %in% names(a$n)) {
    paste(n, if (n == 1L) "pair" else "pairs")
  } else if (length(n) == 2L) {
    paste(paste0(a$group_order, ": n = ", n), collapse = "; ")
  } else paste(n, if (n == 1L) "observation" else "observations")
  proportions <- a$design %in% c("one_proportion", "independent_proportions", "paired_proportion")
  list(target = target, sample = sample, contrast = a$contrast,
    labels = unname(labels[x$table$method]), proportions = proportions,
    level = if (!is.null(a$confidence_level))
      paste0(format(100 * a$confidence_level, trim = TRUE), "%"))
}

#' @export
print.bambagana_analysis <- function(x, ...) {
  t <- x$table
  a <- x$audit
  d <- .bc_workflow_display(x)
  say <- function(s) writeLines(strwrap(s, width = max(20L, getOption("width"))))
  say(d$target)
  if (!is.null(d$contrast)) say(paste0("Contrast: ", d$contrast))
  say(paste0("Sample: ", d$sample))
  binary <- !is.null(a$test_null)
  dots <- list(...)
  if (binary) {
    digits <- if (is.null(dots$digits)) 4L else dots$digits
    number <- function(value) format(value, trim = TRUE, digits = digits)
    say(paste0("Observed change: ", number(100 * t$estimate), " percentage points"))
    say(paste0("Switches: ", t$switched_to_event, " to the event, ",
      t$switched_from_event, " away (", t$discordant_pairs, " discordant pairs)"))
    say(paste0("Null hypothesis: ", a$test_null, "."))
    if (t$status == "tested") {
      say(paste0("P-value: ", number(t$p.value), " (exact McNemar test)"))
      if (!is.na(t$decision))
        say(paste0("At alpha = ", number(t$threshold), ": ", t$decision, " the null hypothesis."))
      else say("No significance threshold supplied; no test decision given.")
    } else say("No discordant pairs; no informative test or decision.")
    say("No confidence interval for the paired proportion difference is calculated.")
  } else {
    scale <- if (d$proportions) 100 else 1
    unit <- if (d$proportions) {
      if (is.null(d$contrast)) "%" else "percentage points"
    } else a$units
    say(paste0(d$level, " confidence ", if (nrow(t) == 1L) "interval" else "intervals",
      " (", unit, ")"))
    shown <- data.frame(Method = d$labels, Estimate = t$estimate * scale,
      Lower = t$lower * scale, Upper = t$upper * scale)
    if (length(dots) == 0L || (!is.null(names(dots)) && all(nzchar(names(dots))))) {
      if (!("digits" %in% names(dots))) dots$digits <- 4L
      if (!("row.names" %in% names(dots))) dots$row.names <- FALSE
    }
    do.call(print, c(list(shown), dots))
    if (nrow(t) == 1L) say(paste0("Assumptions: ", a$method_assumptions[[1L]]))
    else say("See $audit$method_assumptions for the assumptions of each method.")
  }
  invisible(x)
}

#' @export
plot.bambagana_analysis <- function(x, ..., xlab = x$audit$units, ylab = "", xlim = NULL) {
  t <- x$table
  if (!all(is.finite(t$lower)) || !all(is.finite(t$upper)))
    stop("No finite confidence intervals to plot.", call. = FALSE)
  dots <- list(...)
  if (any(c("type", "yaxt") %in% names(dots)))
    stop("The interval plot controls type and yaxt; use xlab, ylab or xlim to customise the axes.",
         call. = FALSE)
  d <- .bc_workflow_display(x)
  if (missing(xlab)) {
    xlab <- if (!d$proportions) x$audit$columns$outcome else
      if (is.null(d$contrast)) "Proportion" else "Difference in proportions"
  }
  main <- if ("main" %in% names(dots)) dots$main else d$target
  dots$main <- NULL
  has_ylim <- "ylim" %in% names(dots)
  k <- rev(seq_len(nrow(t)))
  limits <- if (is.null(xlim)) range(c(t$lower, t$upper, t$estimate)) else xlim
  if (!is.numeric(limits) || is.complex(limits) || length(limits) != 2L ||
      any(!is.finite(limits)))
    stop("xlim must contain two finite numerical bounds.", call. = FALSE)
  if (limits[1L] == limits[2L]) {
    pad <- max(1e-8, abs(limits[1L]) * 0.05)
    if (!all(is.finite(limits + c(-pad, pad)))) stop("Plot range overflow.", call. = FALSE)
    limits <- limits + c(-pad, pad)
  }
  if (!has_ylim) dots$ylim <- c(0.5, nrow(t) + 0.5)
  size <- graphics::par("fin")
  compact <- size[1L] < 4 || size[2L] < 2.8
  label_cex <- if (compact) 0.73 else 0.9
  left <- max(graphics::strwidth(d$labels, units = "inches", cex = label_cex)) +
    if (length(ylab) && any(nzchar(as.character(ylab)))) 0.40 else 0.16
  stacked <- compact && length(x$audit$n) == 2L
  bottom <- if (compact) 0.48 else 0.61
  top <- if (stacked) 0.63 else if (compact) 0.49 else 0.63
  right <- 0.12
  if (size[1L] - left - right < 0.6 ||
      size[2L] - bottom - top < max(0.36, 0.145 * nrow(t))) {
    stop("Plot pane is too small to label every interval; enlarge it or use the result table.",
      call. = FALSE)
  }
  old <- graphics::par(c("mar", "mgp", "tcl"))
  on.exit(graphics::par(old), add = TRUE)
  graphics::par(mai = c(bottom, left, top, right), mgp = c(1.5, 0.53, 0),
    tcl = -0.25)
  if (!("cex.axis" %in% names(dots))) dots$cex.axis <- label_cex
  do.call(graphics::plot, c(list(x = t$estimate, y = k, type = "n", xlim = limits,
    main = "", xlab = "", ylab = "", yaxt = "n"), dots))
  usr <- graphics::par("usr")
  if (!is.null(d$contrast) && !graphics::par("xlog") &&
      min(usr[1:2]) <= 0 && max(usr[1:2]) >= 0)
    graphics::abline(v = 0, lty = 2, col = "grey55")
  graphics::axis(2, at = k, labels = d$labels, las = 1, cex.axis = label_cex,
    gap.axis = -1)
  graphics::segments(t$lower, k, t$upper, k)
  cap <- min(0.075, abs(diff(usr[3:4])) * 0.045 / graphics::par("pin")[2L])
  graphics::segments(t$lower, k - cap, t$lower, k + cap)
  graphics::segments(t$upper, k - cap, t$upper, k + cap)
  graphics::points(t$estimate, k, pch = 19, cex = if (compact) 0.72 else 0.9)
  # Fit explanatory text to the device, not just the plotting region.
  annotate <- function(label, side, line, cex, font = 1, margin = 0.16) {
    if (length(label) == 0L) return(invisible(NULL))
    hint <- max(graphics::strwidth(label, units = "inches", cex = cex, font = font))
    available <- size[if (side %in% c(1L, 3L)) 1L else 2L] - margin
    if (is.finite(hint) && hint > available) {
      if (cex * available / hint < 0.66 && is.character(label) && length(label) == 1L) {
        label <- substr(label, 1L, max(4L, floor(nchar(label) * available / hint * cex / 0.66)))
        while (nchar(label) > 4L &&
               graphics::strwidth(paste0(label, "..."), units = "inches",
                 cex = 0.66, font = font) > available)
          label <- substr(label, 1L, nchar(label) - 1L)
        label <- paste0(label, "...")
        cex <- 0.66
      } else cex <- cex * available / hint
    }
    graphics::mtext(label, side = side, line = line, outer = FALSE,
      at = if (side %in% c(1L, 3L)) {
        graphics::grconvertX(0.5, from = "nfc", to = "user")
      } else NA_real_,
      font = font, cex = cex)
  }
  annotate(main, 3L, if (stacked) 2.12 else if (compact) 1.35 else 1.6,
    if (compact) 0.83 else 1.08, font = 2)
  subtitle <- if (stacked) {
    annotate(d$contrast, 3L, 1.20, 0.73)
    paste0(d$level, " CI | n = ", paste(unname(x$audit$n), collapse = " and "))
  } else paste0(d$level, " CI",
    if (!is.null(d$contrast)) paste0(" | ", d$contrast),
    " | ", d$sample)
  annotate(subtitle, 3L, 0.28, if (compact) 0.72 else 0.85)
  annotate(xlab, 1L, if (compact) 1.25 else 1.68, if (compact) 0.75 else 0.95)
  annotate(ylab, 2L, if (compact) 3 else 3.5, label_cex)
  invisible(x)
}

#' Compare prespecified inclusion rules
#'
#' @param primary,alternative Two results of bambagana_check() for the same
#'   input data, design, column roles and contrast.
#' @param method One method eligible under both rules.
#' @param conf Confidence level for intervals. Omit for the paired binary test.
#' @param alpha Optional significance threshold for the paired binary test.
#' @param B Number of resamples for a bootstrap comparison.
#' @param seed Explicit seed required for a bootstrap comparison.
#' @return A list with both analyses, a comparison table, differences (second
#'   rule minus first), and counts of rows retained by each rule. No row
#'   identities or row positions appear in the returned comparison.
#' @details Compare how specified inclusion and missing-data rules affect
#' the results. Use a seed to reproduce the bootstrap draws. Analyses that
#' retain different rows need not resample the same observations.
#' @examples
#' scores <- data.frame(score = c(3, 4, 7, 8, 10, 12))
#' all_scores <- bambagana_check(scores, "one_mean", "score")
#' restricted <- bambagana_check(scores, "one_mean", "score",
#'   include = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
#'   inclusion_rule = "Exclude the prespecified flagged row")
#' bambagana_sensitivity(all_scores, restricted, "t")$table
#' @seealso [bambagana_check()], [bambagana_analyse()]
#' @export
bambagana_sensitivity <- function(primary, alternative, method, conf = 0.95,
                                   alpha = NULL, B = 2000, seed = NULL) {
  if (!inherits(primary, "bambagana_checked") ||
      !inherits(alternative, "bambagana_checked")) {
    stop("Check both analyses before comparing inclusion rules.", call. = FALSE)
  }
  a <- primary$audit; b <- alternative$audit
  fields <- c("input_fingerprint", "design", "sampling", "columns", "group_order",
              "occasions", "event", "non_event", "contrast")
  if (!identical(a[fields], b[fields])) {
    stop("Comparisons require the same input data, design, column roles and contrast.", call. = FALSE)
  }
  paired_test <- identical(a$design, "paired_proportion")
  .bc_workflow_controls(a$design, conf, alpha, !missing(conf))
  if (identical(a$inclusion_rule, b$inclusion_rule) &&
      identical(a$missing_policy, b$missing_policy) &&
      !identical(primary$retained_rows, alternative$retained_rows)) {
    stop("Supply distinct descriptions for the different inclusion rules.", call. = FALSE)
  }
  if (identical(a$design, "one_mean") && is.character(method) && length(method) == 1L &&
      !is.na(method) && method != "t" && is.null(seed)) {
    stop("Supply a seed for sensitivity comparisons using the bootstrap.", call. = FALSE)
  }
  run <- function(checked) {
    if (paired_test) bambagana_analyse(checked, method, alpha = alpha)
    else bambagana_analyse(checked, method, conf = conf, B = B, seed = seed)
  }
  pa <- run(primary)
  pb <- run(alternative)
  table <- rbind(pa$table, pb$table)
  table$analysis <- c("primary", "alternative")
  table$rule <- c(a$inclusion_rule, b$inclusion_rule)
  table$missing_policy <- c(a$missing_policy, b$missing_policy)
  table$rows_used <- c(a$used, b$used)
  table$rows_excluded <- c(a$excluded, b$excluded)
  nc <- c("estimate", "lower", "upper", "p.value")
  change <- vapply(table[nc], function(y) y[2L] - y[1L], numeric(1L))
  counts <- c(both = length(intersect(primary$retained_rows, alternative$retained_rows)),
     primary_only = length(setdiff(primary$retained_rows, alternative$retained_rows)),
     alternative_only = length(setdiff(alternative$retained_rows, primary$retained_rows)))
  verdict_changed <- if (anyNA(table$decision)) NA else table$decision[1L] != table$decision[2L]
  list(table = table, change = change, retained_rows = counts, verdict_changed = verdict_changed,
       primary = pa, alternative = pb)
}
