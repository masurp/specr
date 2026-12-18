#' Report a specification curve analysis
#'
#' @description Writes a methods and a results paragraph that can be used as a
#'    starting point for a paper. If only the setup is provided, it writes a
#'    methods paragraph in future tense for a preregistration.
#'    For a table of all analytical choices, see [report_choices()].
#'
#' @param x A `specr.object` (the result of [specr()]), or a `specr.setup` object
#'    (created by [setup()]) for a preregistration.
#' @param inference An optional `specr.infer` object (the result of
#'    [infer_curve()] for the same specifications) to report the joint tests.
#' @param labels An optional named character vector with labels for the variables and
#'    other options, e.g. `c(x1 = "media use", y1 = "well-being")`.
#' @param direction Direction of the alternative hypothesis in the joint tests (see
#'    [summary.specr.infer()]).
#' @param alpha Significance level. Defaults to .05.
#' @param null Indicates what value represents the null hypothesis (defaults to
#'    zero). Use `null = 1` for odds or hazard ratios.
#' @param digits Number of decimals for the estimates.
#'
#' @details Please check and adapt the text. It describes which specifications were
#'    included, but not why: the justification of each analytical choice has to be added.
#'
#'    A specification counts as significant if its p-value is below `alpha`. If the
#'    results contain no p-values, specifications count as significant if their
#'    confidence interval does not include `null`.
#'
#' @return An object of class `specr.report`: a named character vector with the
#'    elements `methods` and (for a `specr.object`) `results`, which is
#'    printed as formatted text.
#'
#' @references \itemize{
#'  \item Simonsohn, U., Simmons, J.P. & Nelson, L.D. (2020). Specification curve analysis. *Nature Human Behaviour, 4*, 1208-1214. https://doi.org/10.1038/s41562-020-0912-z
#' }
#'
#' @seealso [report_choices()], `vignette("reporting")`
#'
#' @export
#'
#' @examples
#' specs <- setup(data = example_data,
#'    y = c("y1", "y2"),
#'    x = c("x1", "x2"),
#'    model = "lm",
#'    controls = c("c1", "c2"),
#'    subsets = list(group2 = c("female", "male")))
#'
#' # For a preregistration
#' report_curve(specs)
#'
#' # For a paper
#' results <- specr(specs)
#' report_curve(results, labels = c(x1 = "media use", y1 = "well-being"))
#'
#' # Including the joint tests
#' set.seed(42)
#' inference <- infer_curve(results, specs, n_samples = 100) # better 1,000 or more
#' report_curve(results, inference)
report_curve <- function(x,
                         inference = NULL,
                         labels = NULL,
                         direction = c("two.sided", "greater", "less"),
                         alpha = .05,
                         null = 0,
                         digits = 2) {

  direction <- match.arg(direction)
  check_report_labels(labels)

  if (inherits(x, "specr.setup")) {
    if (!is.null(inference)) {
      stop("`inference` can only be reported together with the result of `specr()`.")
    }
    df <- x$specs
    failed <- NULL
  } else if (inherits(x, "specr.object")) {
    df <- x$data
    failed <- x$failed
  } else {
    stop("`x` must be the result of `specr()` or `setup()`.")
  }

  if (nrow(df) == 0) stop("`x` contains no specifications.")

  if (!is.null(inference)) check_inference(df, inference)

  text <- c(methods = report_methods(x, df, failed, inference, labels, direction))

  if (inherits(x, "specr.object")) {
    text <- c(text, results = report_results(df, inference, direction, alpha, null, digits))
  }

  class(text) <- "specr.report"
  text
}


#' Table of all analytical choices
#'
#' @description Lists every option of every analytical choice, with the number of
#'    specifications that include it. Based on the result of [specr()], the table also
#'    summarizes the estimates of these specifications. Suited as a
#'    table in papers and preregistrations (e.g., by passing it to `knitr::kable()`).
#'
#' @param x A `specr.setup` object (created by [setup()]) or a `specr.object` (the
#'    result of [specr()]).
#' @param labels An optional named character vector with labels for the options and
#'    choices, e.g. `c(x1 = "Media use", y1 = "Well-being", subsets = "Age group")`.
#' @inheritParams report_curve
#'
#' @return A tibble with one row per option and the columns `choice`, `option`, and
#'    `n_specs` (number of specifications). For a `specr.object`, it
#'    additionally includes the `median`, `min`, and `max` of the estimates, and
#'    the number of specifications with significant estimates above and below `null`
#'    (`n_positive` and `n_negative`; `NA` if there are neither p-values nor
#'    confidence intervals).
#'
#' @seealso [report_curve()]
#'
#' @export
#'
#' @examples
#' specs <- setup(data = example_data,
#'    y = c("y1", "y2"),
#'    x = c("x1", "x2"),
#'    model = "lm",
#'    controls = c("c1", "c2"))
#'
#' # Before running the analysis
#' report_choices(specs)
#'
#' # With a summary of the estimates
#' report_choices(specr(specs), labels = c(x1 = "Media use", y1 = "Well-being"))
report_choices <- function(x,
                           labels = NULL,
                           alpha = .05,
                           null = 0) {

  check_report_labels(labels)

  if (inherits(x, "specr.setup")) {
    df <- x$specs
  } else if (inherits(x, "specr.object")) {
    df <- x$data
    sig <- count_direction(df, alpha, null)$direction
  } else {
    stop("`x` must be the result of `specr()` or `setup()`.")
  }

  choices <- c("x", "y", "model", "controls", "subsets", data_choice_cols(df), if (term_is_choice(df)) "term")

  dplyr::bind_rows(lapply(choices, function(key) {

    values <- choice_values(df[[key]])

    dplyr::bind_rows(lapply(choice_options(df[[key]], values), function(option) {

      keep <- values == option
      res <- tibble::tibble(choice = choice_title(key, labels),
                            option = label_option(option, labels),
                            n_specs = sum(keep))

      if (inherits(x, "specr.object")) {
        estimates <- df$estimate[keep]
        res$median <- stats::median(estimates, na.rm = TRUE)
        res$min <- if (all(is.na(estimates))) NA_real_ else min(estimates, na.rm = TRUE)
        res$max <- if (all(is.na(estimates))) NA_real_ else max(estimates, na.rm = TRUE)
        res$n_positive <- if (is.null(sig)) NA_integer_ else sum(sig[keep] == 1, na.rm = TRUE)
        res$n_negative <- if (is.null(sig)) NA_integer_ else sum(sig[keep] == -1, na.rm = TRUE)
      }
      res
    }))
  }))
}


#' Print method for S3 class "specr.report"
#' @param x An object of class "specr.report".
#' @param width Number of characters per line.
#' @param ... further arguments passed to or from other methods (currently ignored).
#' @return Prints the paragraphs and returns `x` invisibly.
#' @keywords internal
#' @export
print.specr.report <- function(x, width = getOption("width"), ...) {

  for (part in names(x)) {
    cat(toupper(substr(part, 1, 1)), substring(part, 2), "\n\n", sep = "")
    cat(strwrap(x[[part]], width = width), sep = "\n")
    cat("\n")
  }

  invisible(x)
}


# The methods paragraph. `x` is a setup (future tense) or a result (past tense)
report_methods <- function(x, df, failed, inference, labels, direction) {

  future <- inherits(x, "specr.setup")
  data_cols <- data_choice_cols(df)
  choices <- c("x", "y", "model", "controls", "subsets", data_cols, if (term_is_choice(df)) "term")

  # Failed specifications were part of the analysis, too
  all_specs <- df[choices]
  n_failed <- if (is.null(failed)) 0 else nrow(failed)
  if (n_failed > 0) {
    if (!"term" %in% names(failed)) failed$term <- rep(NA_character_, n_failed)
    all_specs <- rbind(as.data.frame(all_specs), as.data.frame(failed[choices]))
  }
  # (in the same order as in report_choices())
  options <- lapply(all_specs, function(v) choice_options(NULL, stats::na.omit(as.character(v))))
  n_total <- nrow(all_specs)
  # Terms can differ between variables (e.g., "x1:c1" and "x2:c1"), so count them within
  # each combination of x and y
  n_possible <- prod(lengths(options[setdiff(choices, "term")]))
  if ("term" %in% choices) {
    terms <- unique(all_specs[!is.na(all_specs$term), c("x", "y", "term")])
    n_possible <- n_possible * max(table(paste(terms$x, terms$y, sep = "\r")))
  }

  lab <- function(v) vapply(v, label_option, character(1), labels = labels, USE.NAMES = FALSE)
  describe <- function(v, singular, plural) {
    if (length(v) == 1) paste0("one ", singular, " (", lab(v), ")")
    else paste0(length(v), " ", plural, " (", enumerate(lab(v)), ")")
  }

  # Control variables: name the variables instead of all their combinations
  single <- unique(unlist(strsplit(options$controls, " + ", fixed = TRUE)))
  single <- setdiff(single, c("no covariates", "all covariates"))
  sets <- length(options$controls)
  controls <- if (length(single) == 0) {
    NULL
  } else if (sets == 1) {
    paste0("one set of control variables (", enumerate(lab(single)), ")")
  } else {
    paste0(sets, " different sets of control variables (based on ", enumerate(lab(single)),
           if ("no covariates" %in% options$controls) ", including a set without any control variables", ")")
  }

  parts <- c(describe(options$x, "independent variable", "independent variables"),
             describe(options$y, "dependent variable", "dependent variables"),
             describe(options$model, "type of model", "types of models"),
             controls,
             if (!identical(options$subsets, "all")) {
               describe(options$subsets, "subset of the data", "subsets of the data")
             },
             unlist(lapply(data_cols, function(step) {
               what <- if (step == "data_choices") "" else paste0(" (", choice_title(step, labels), ")")
               describe(options[[step]], paste0("way of processing the data", what, ":"),
                        paste0("ways of processing the data", what, ":"))
             })),
             if ("term" %in% names(options)) {
               describe(options$term, "extracted parameter", "extracted parameters")
             })

  added <- x$add_to_formula
  n_obs <- df[["fit_nobs"]]
  n_removed <- x$n_removed

  paste(c(
    paste0("We ", if (future) "will conduct" else "conducted",
           " a specification curve analysis (Simonsohn et al., 2020) with the R package specr (version ",
           utils::packageVersion("specr"), "; Masur & Scharkow)."),
    paste0("The analysis ", if (future) "will include " else "included ", format_n(n_total),
           if (n_total == 1) " specification" else " specifications", ", resulting from the combination of ",
           enumerate(parts), "."),
    if (n_total < n_possible) {
      paste0("These are not all ", format_n(n_possible), " possible combinations of these choices; ",
             "the others ", if (future) "will not be" else "were not", " considered.")
    },
    if (!is.null(added)) {
      paste0("All models ", if (future) "will additionally include: " else "additionally included: ",
             paste(added, collapse = ", "), ".")
    },
    if (n_failed > 0) {
      paste0(format_n(n_failed), if (n_failed == 1) " specification" else " specifications",
             " could not be estimated and ", if (n_failed == 1) "was" else "were",
             " excluded, so that the results are based on ", format_n(nrow(df)),
             if (nrow(df) == 1) " specification." else " specifications.")
    },
    if (isTRUE(n_removed > 0) && length(data_cols) > 0) {
      paste0("Within each version of the processed data, observations with missing values (up to ",
             format_n(n_removed), ") ", if (future) "will be" else "were",
             " excluded, so that all specifications based on it ", if (future) "will use" else "used",
             " the same observations (apart from subsets).")
    } else if (isTRUE(n_removed > 0)) {
      paste0(format_n(n_removed), if (n_removed == 1) " observation" else " observations",
             " with missing values ", if (future) "will be" else if (n_removed == 1) "was" else "were",
             " excluded, so that all specifications ", if (future) "will be" else "were",
             " based on the same observations (apart from subsets).")
    },
    if (!is.null(n_obs) && !all(is.na(n_obs))) {
      n_range <- range(n_obs, na.rm = TRUE)
      if (n_range[1] == n_range[2]) {
        paste0("Each specification was based on ", format_n(n_range[1]), " observations.")
      } else {
        paste0("Sample sizes ranged from ", format_n(n_range[1]), " to ", format_n(n_range[2]), " observations.")
      }
    },
    if ("effect_size" %in% names(df)) {
      paste0("Estimates were converted into ", effect_size_name(df$effect_size[1], plural = TRUE), ".")
    },
    if (!is.null(inference)) {
      paste0("To test whether the curve as a whole was inconsistent with the null hypothesis of no effect in any ",
             "specification, we compared it with curves from ", format_n(inference$n_samples),
             " bootstrap samples in which the null hypothesis was true by construction (",
             switch(direction,
                    two.sided = "two-sided tests",
                    greater = "one-sided tests for a positive effect",
                    less = "one-sided tests for a negative effect"), ").")
    }
  ), collapse = " ")
}


# The results paragraph
report_results <- function(df, inference, direction, alpha, null, digits) {

  est <- df$estimate[!is.na(df$estimate)]
  if (length(est) == 0) stop("None of the specifications has an estimate.")

  num <- function(v) {
    out <- formatC(round(v, digits), format = "f", digits = digits)
    # no "-0.00"
    if (as.numeric(out) == 0) sub("-", "", out, fixed = TRUE) else out
  }
  n <- length(est)
  quartiles <- stats::quantile(est, c(.25, .75), names = FALSE)

  text <- paste0(
    "The median ", if ("effect_size" %in% names(df)) effect_size_name(df$effect_size[1]) else "estimate",
    " across ", if (n == 1) "one specification" else paste(format_n(n), "specifications"), " was ", num(stats::median(est)),
    " (interquartile range: ", num(quartiles[1]), " to ", num(quartiles[2]),
    "; range: ", num(min(est)), " to ", num(max(est)), ").")

  counted <- count_direction(df, alpha, null)
  if (!is.null(counted$direction)) {
    direction_k <- counted$direction[!is.na(counted$direction)]
    count <- function(k) {
      paste0(format_n(sum(direction_k == k)), " (", formatC(100 * mean(direction_k == k), format = "f", digits = 1), "%)")
    }
    text <- c(text, paste0(
      if (counted$based_on == "p") {
        paste0("At an alpha level of ", sub("^0", "", format(alpha)), ", ")
      } else {
        paste0("Based on whether the confidence intervals included ", format(null), ", ")
      },
      count(1), " of the estimates were significantly ", if (null == 0) "positive, " else paste0("above ", format(null), ", "),
      count(-1), " significantly ", if (null == 0) "negative, " else paste0("below ", format(null), ", "),
      "and ", count(0), " not significant."))
  }

  if (!is.null(inference)) {
    tests <- summary(inference, direction = direction, alpha = alpha)
    p <- vapply(tests$p.value, format_p, character(1))
    text <- c(text, if (is.na(tests$p.value[2])) {
      paste0("In the joint test across all specifications, the median estimate yielded ", p[1], ".")
    } else {
      paste0("The joint tests across all specifications yielded ", p[1], " for the median estimate",
             if ("effect_size" %in% names(df)) " (before standardization)", ", ",
             p[2], " for the number of significant specifications in the ",
             if (direction == "two.sided") "dominant" else "predicted", " direction, and ",
             p[3], " for the aggregated z-value (Stouffer's Z = ",
             formatC(tests$estimate[3], format = "f", digits = 2), ").")
    })
  }

  paste(text, collapse = " ")
}


# Is each estimate significantly above (1) or below (-1) the null, or not significant
# (0)? Based on p-values if available for all estimates, otherwise on confidence
# intervals. `direction` is NULL if neither is available
count_direction <- function(df, alpha, null) {

  has <- !is.na(df$estimate)

  if ("p.value" %in% names(df) && !anyNA(df$p.value[has])) {
    return(list(direction = ifelse(df$p.value < alpha, sign(df$estimate - null), 0), based_on = "p"))
  }

  if (all(c("conf.low", "conf.high") %in% names(df)) && !anyNA(df$conf.low[has]) && !anyNA(df$conf.high[has])) {
    return(list(direction = ifelse(df$conf.low > null, 1, ifelse(df$conf.high < null, -1, 0)), based_on = "ci"))
  }

  list(direction = NULL, based_on = NA_character_)
}


# The inference has to belong to the same specifications
check_inference <- function(df, inference) {

  if (!inherits(inference, "specr.infer")) {
    stop("`inference` must be the result of `infer_curve()`.")
  }

  estimates <- if ("estimate_raw" %in% names(df)) df$estimate_raw else df$estimate
  if (!isTRUE(all.equal(estimates, inference$observed$estimate))) {
    stop("`inference` does not belong to the specifications in `x`: their estimates differ.")
  }
}

check_report_labels <- function(labels) {
  if (!is.null(labels) && (!is.character(labels) || is.null(names(labels)) || any(names(labels) == ""))) {
    stop("`labels` must be a named character vector, e.g. `c(x1 = \"media use\")`.")
  }
}

effect_size_name <- function(method, plural = FALSE) {
  s <- if (plural) "s" else ""
  switch(method,
         beta = paste0("standardized regression coefficient", s),
         d = paste0("standardized mean difference", s, " (d)"),
         r = paste0("partial correlation", s))
}

# "a", "a and b", "a, b, and c"
enumerate <- function(v) {
  if (length(v) <= 1) return(paste(v))
  if (length(v) == 2) return(paste(v, collapse = " and "))
  paste0(paste(v[-length(v)], collapse = ", "), ", and ", v[length(v)])
}

format_n <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)

# "p = .012" or "p < .001"
format_p <- function(p) {
  if (is.na(p)) return("p = NA")
  if (p < .001) return("p < .001")
  paste0("p = ", sub("^0", "", formatC(p, format = "f", digits = 3)))
}
