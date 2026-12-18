#' Standardize the estimates of a specification curve
#'
#' @description Converts the estimates of all specifications into a comparable
#'    effect size, so that curves across variables with different scales (e.g.,
#'    dependent variables measured on a 5-point and on a 100-point scale) can be
#'    interpreted. The result can be used like the original one, i.e. it can be passed to
#'    [summary()][summary.specr.object], [plot()][plot.specr.object],
#'    [explore_curve()], or [report_curve()].
#'
#' @param x A `specr.object`, resulting from running [specr()] (or the tibble
#'    that [specr()] returns when it is given a tibble of specifications).
#' @param data The data set that was used to fit the specifications, or the
#'    `specr.setup` object created by [setup()] (whose data set is then used). Not
#'    needed for `method = "r"`.
#' @param method The effect size: `"beta"` (standardized regression coefficient,
#'    the default), `"d"` (standardized mean difference, for independent variables
#'    with two values), or `"r"` (partial correlation). See details.
#'
#' @details \bold{Effect sizes}
#'
#'    All quantities are computed separately for each specification, based on the
#'    observations used in it (i.e., its subset, without rows with missing values):
#'
#'    \describe{
#'      \item{`"beta"`}{The estimate multiplied by SD(x) / SD(y): the expected
#'        difference in y, in standard deviations, per standard deviation of x.}
#'      \item{`"d"`}{The estimate multiplied by the difference between the two values
#'        of x, divided by the pooled standard deviation of y within the two groups.
#'        Without control variables, this is Cohen's d. With control variables, it is the
#'        adjusted mean difference, divided by the same (unadjusted) standard deviation.}
#'      \item{`"r"`}{The partial correlation between x and y given all other
#'        predictors, computed from the test statistic as t / sqrt(t^2 + df). The
#'        (residual) degrees of freedom are taken from the results (column `df` or
#'        `fit_df.residual`). It is exact for `lm`. For other models, it is an approximation
#'        that should be interpreted with care, particularly for multilevel models, whose
#'        residual degrees of freedom may ignore the clustering.}
#'    }
#'
#'    \bold{Confidence intervals}
#'
#'    The limits of the confidence intervals and the standard errors are converted in the
#'    same way as the estimates. Intervals exclude zero if and only if those of the
#'    original estimates do, and p-values remain the same. The uncertainty in the standard
#'    deviations used for standardizing is ignored, as is common for standardized
#'    coefficients, so that intervals around large effects are slightly too narrow.
#'
#'    \bold{Requirements}
#'
#'    `"beta"` and `"d"` require models that are linear in the dependent variable
#'    and numeric variables. For all models other than `lm`, this is checked by refitting
#'    each specification once with rescaled variables; the function stops if the estimate
#'    does not change as expected (e.g., for logistic regressions). If another
#'    estimate than that of `x` was extracted (see `term` in [setup()]), only `"r"` is
#'    available. Estimates that were transformed (e.g., exponentiated) cannot be standardized.
#'
#'    [infer_curve()] requires the original, unstandardized results.
#'
#' @return The same type of object as `x`, with standardized values in the columns
#'    `estimate`, `std.error`, `conf.low`, and `conf.high`. The original values
#'    are kept in `estimate_raw`, `std.error_raw`, `conf.low_raw`, and `conf.high_raw`. The
#'    column `effect_size` contains the `method`.
#'
#' @seealso [specr()], [report_curve()], `vignette("standardization")`
#'
#' @export
#'
#' @examples
#' # y1 is measured on a different scale than y2
#' d <- example_data
#' d$y1 <- d$y1 * 100
#'
#' specs <- setup(data = d,
#'    y = c("y1", "y2"),
#'    x = c("x1", "x2"),
#'    model = "lm",
#'    controls = c("c1", "c2"))
#' results <- specr(specs)
#'
#' # Standardized regression coefficients
#' results_std <- standardize_curve(results, specs)
#' summary(results_std, type = "curve", group = "y")
#' plot(results_std)
#'
#' # Partial correlations
#' standardize_curve(results, method = "r")
standardize_curve <- function(x,
                              data = NULL,
                              method = c("beta", "d", "r")) {

  method <- match.arg(method)

  if (inherits(x, "specr.object")) {
    results <- x$data
  } else if (inherits(x, "data.frame")) {
    results <- x
  } else {
    stop("`x` must be the result of `specr()`.")
  }

  if ("estimate_raw" %in% names(results)) {
    stop("The estimates are already standardized. Please use the original results of `specr()`.")
  }

  required <- c("x", "y", "formula", "estimate")
  missing_cols <- setdiff(required, names(results))
  if (length(missing_cols) > 0) {
    stop("`x` lacks the column(s) ", paste(missing_cols, collapse = ", "),
         ". Please provide the result of `specr()`.")
  }

  if (method == "r") {

    convert <- partial_r(results)

  } else {

    if (inherits(data, "specr.setup")) data <- data$data
    if (!inherits(data, "data.frame")) {
      stop("For method = \"", method, "\", you must provide the data set used in the analysis ",
           "(or the `specr.setup` object created by `setup()`).")
    }

    factors <- scale_factors(results, as.data.frame(data), method)
    convert <- function(v) v * factors
  }

  # All values are converted in the same way
  cols <- intersect(c("estimate", "std.error", "conf.low", "conf.high"), names(results))
  raw <- results[cols]
  for (col in cols) results[[col]] <- convert(raw[[col]])

  # ... except the standard error of r, which is chosen so that the test statistic
  # (estimate / std.error) and thus the p-value remain the same
  if (method == "r") {
    results$std.error <- results$estimate / (raw$estimate / raw$std.error)
  }

  names(raw) <- paste0(cols, "_raw")
  results$effect_size <- rep(method, nrow(results))
  results <- dplyr::bind_cols(results, raw)

  if (inherits(x, "specr.object")) {
    x$data <- results
    return(x)
  }

  results
}


# Returns the function that converts estimates (and limits of confidence
# intervals) into partial correlations
partial_r <- function(results) {

  if (!all(c("std.error", "statistic") %in% names(results))) {
    stop("method = \"r\" requires the columns `std.error` and `statistic` in the results (see `fun1` in setup()).")
  }

  # t-value and limits of the interval can only be expressed in standard errors if the
  # estimates are on the scale of the model
  t <- results$estimate / results$std.error
  if (any(abs(t - results$statistic) > 1e-3 * pmax(1, abs(t)), na.rm = TRUE)) {
    stop("The test statistics do not equal estimate / std.error. ",
         "Transformed (e.g., exponentiated) estimates cannot be standardized.")
  }

  df <- rep(NA_real_, nrow(results))
  for (col in intersect(c("df", "fit_df.residual"), names(results))) {
    if (is.numeric(results[[col]])) df <- dplyr::coalesce(df, as.numeric(results[[col]]))
  }
  unknown <- !is.na(results$estimate) & (is.na(df) | df <= 0)
  if (any(unknown)) {
    stop("method = \"r\" requires the residual degrees of freedom, which are not available for ",
         sum(unknown), " specification(s). They are taken from the column `df` (see `fun1` in setup()) ",
         "or `fit_df.residual` (see `fun2`).")
  }

  function(v) {
    t <- v / results$std.error
    # infinite limits correspond to a correlation of -1 or 1
    ifelse(is.infinite(t), sign(t), t / sqrt(t^2 + df))
  }
}


# Factor by which the estimate of each specification has to be multiplied
scale_factors <- function(results, data, method) {

  if ("op" %in% names(results)) {
    stop("Structural equation models (lavaan) can only be standardized when they are fitted, ",
         "e.g. by extracting the column `std.all` as `estimate` with `fun1` in setup().")
  }

  if (!"model_function" %in% names(results)) {
    stop("`x` lacks the column(s) model_function. Please provide the result of `specr()`.")
  }

  if ("term" %in% names(results) && any(results$term != results$x)) {
    stop("method = \"", method, "\" is only available for the estimate of `x`, not for other terms (here: '",
         results$term[results$term != results$x][1], "'). Please use method = \"r\".")
  }

  for (v in unique(c(results$x, results$y))) {
    if (!v %in% names(data)) {
      stop("`", v, "` is not a variable in `data`.")
    }
    if (!is.numeric(data[[v]])) {
      stop("`", v, "` must be numeric to standardize the estimates.")
    }
  }

  sub_cols <- names(results)[vapply(results, is.factor, logical(1)) & names(results) %in% names(data)]
  # Each specification is based on its version of the processed data (see
  # `data_choices` in setup())
  versions <- data_versions(results, data)
  factors <- numeric(nrow(results))
  bad <- character()
  other_n <- 0

  for (k in seq_len(nrow(results))) {

    x <- results$x[k]
    y <- results$y[k]
    formula <- as.character(results$formula[k])
    data <- as.data.frame(versions$data[[versions$id[k]]])

    # Observations used in this specification
    vars <- intersect(all.vars(stats::as.formula(formula)), names(data))
    rows <- spec_subset_mask(results[k, ], data, sub_cols) & stats::complete.cases(data[vars])
    d <- data[rows, , drop = FALSE]
    if (!is.null(results[["fit_nobs"]])) {
      other_n <- other_n + isTRUE(results$fit_nobs[k] != nrow(d))
    }

    if (method == "beta") {
      scale_x <- stats::sd(d[[x]])
      scale_y <- stats::sd(d[[y]])
    } else {
      values <- sort(unique(d[[x]]))
      if (length(values) != 2) {
        stop("method = \"d\" requires independent variables with exactly two values, but `", x,
             "` has ", length(values), " in at least one specification.")
      }
      first <- d[[x]] == values[1]
      within <- d[[y]] - ifelse(first, mean(d[[y]][first]), mean(d[[y]][!first]))
      scale_x <- values[2] - values[1]
      scale_y <- sqrt(sum(within^2) / (nrow(d) - 2))
    }
    factors[k] <- scale_x / scale_y

    # In a model that is linear in y, refitting with rescaled variables gives the
    # standardized estimate. Always the case for lm, checked for all others
    f <- environment(results$model_function[[k]])$f
    if (!identical(f, "lm") && !identical(f, stats::lm) && !is.na(results$estimate[k])) {
      d <- data[spec_subset_mask(results[k, ], data, sub_cols), , drop = FALSE]
      d[[x]] <- d[[x]] / scale_x
      d[[y]] <- d[[y]] / scale_y
      refit <- tryCatch(
        suppressWarnings(refit_spec(lean_model_function(results$model_function[[k]]), formula, d, x))[1],
        error = function(e) NA_real_)
      expected <- results$estimate[k] * factors[k]
      se <- if ("std.error" %in% names(results)) results$std.error[k] * factors[k] else NA_real_
      tol <- max(1e-6 * max(1, abs(expected)), 1e-2 * se, na.rm = TRUE)
      if (!is.finite(refit) || abs(refit - expected) > tol) bad <- c(bad, formula)
    }
  }

  if (length(bad) > 0) {
    stop("The estimates of ", length(bad), " specification(s) (e.g., '", bad[1], "') could not be standardized: ",
         "refitting the model with rescaled variables did not give the expected estimate. ",
         "method = \"", method, "\" requires models that are linear in the dependent variable ",
         "(e.g., lm, lmer, or glm with a gaussian family) and estimates that were not transformed.")
  }

  if (other_n > 0) {
    warning("For ", other_n, " specification(s), the number of observations in `data` differs from the number used ",
            "in the model. Please check that `data` is the data set the models were fitted on. ",
            "(Rows removed within a custom model function are included in the standard deviations.)", call. = FALSE)
  }

  factors
}
