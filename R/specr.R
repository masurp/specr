#' Fit models across all specifications
#'
#' @description Runs the specification/multiverse analysis across specified models.
#'    This is the central function of the package and represent the second step
#'    in the analytic framework implemented in the package \code{specr}. It estimates
#'    and returns respective parameters and estimates of models that were specified
#'    via \code{setup()}.
#'
#' @param x A `specr.setup` object resulting from \code{setup} or a tibble that
#'    contains the relevant specifications (e.g., a tibble resulting from
#'    \code{as_tibble(setup(...))}).
#' @param data If x is not an object of "specr.setup" and simply a tibble, you
#'    need to provide the data set that should be used. Defaults to NULL as it is
#'    assumed that most users will create an object of class "specr.setup" that they'll
#'    pass to `specr()`.
#' @param ... Further arguments that can be passed to \code{future_pmap}. This only becomes
#'    important if parallelization is used (they are ignored if the specifications are
#'    fitted sequentially). For example, `furrr_options` can be passed to the argument `.options`.
#'    See details for more information on parallelization and progress bars.
#'
#' @return An object of class \code{specr.object}, which includes a data frame
#'   with all specifications their respective results along with many other useful
#'   information about the model. Parameters are extracted via the function passed
#'   to \code{setup}. By default this is \code{broom::tidy()} and the function
#'   \code{broom::glance()}. Several other aspects and information are included in
#'   the resulting class (e.g., number of specifications, time elapsed, subsets
#'   included in the analyses). Use \code{methods(class = "specr.object")} for
#'   an overview on available methods. Specifications that could not be fitted are
#'   listed with their error messages in the element `failed` (see details).
#'
#' @details Empirical results are often contingent on analytical decisions that
#'    are equally defensible, often arbitrary, and motivated by different reasons.
#'    These decisions may introduce bias or at least variability. To this end,
#'    specification curve analyses  (Simonsohn et al., 2020) or multiverse
#'    analyses (Steegen et al., 2016) refer to identifying the set of
#'    theoretically justified, statistically valid (and potentially also non-redundant)
#'    specifications, fitting the "multiverse" of models represented by these
#'    specifications and extract relevant parameters often to display the results
#'    graphically as a so-called specification curve. This allows readers to
#'    identify consequential specifications decisions and how they affect the results
#'    or parameter of interest.
#'
#'    \bold{Use of this function}
#'
#'    A general overview is provided in the vignette \code{vignette("getting-started")}.
#'    Generally, you create relevant specification using the function \code{setup()}.
#'    You then pass the resulting object of a class \code{specr.setup} to the
#'    present function \code{specr()} to run the specification curve analysis.
#'    Further note that the resulting object of class \code{specr.object} allows
#'    to use several generic function such as \code{summary()} or \code{plot()}.
#'    Use \code{methods(class = "specr.object")} for an overview on available
#'    methods and e.g., \code{?plot.specr.object} to view the dedicated help page.
#'
#'    \bold{Parallelization}
#'
#'    By default, the function fits models across all specifications sequentially
#'    (one after the other). If the data set is large, the models complex (e.g.,
#'    large structural equation models, negative binomial models, or Bayesian models),
#'    and the number of specifications is large, it can make sense to parallelize
#'    these operations. One simply has to load the package `furrr` (which
#'    in turn, builds on `future`) up front. Then parallelizing the fitting process
#'    works as specified in the package description of `furrr`/`future` by setting a
#'    "plan" before running `specr` such as:
#'
#'    `plan(multisession, workers = 4)`
#'
#'    However, there are many more ways to specifically set up the plan, including
#'    different strategy than `multisession`. For more information, see
#'    `vignette("parallelization")` and the
#'    [reference page](https://future.futureverse.org/reference/plan.html)
#'    for `plan()`.
#'
#'    \bold{Progress bars}
#'
#'    Progress is reported via the package `progressr` (if it is installed), both
#'    for sequential and parallel fitting. Wrap the call to see a progress bar,
#'    `progressr::with_progress(results <- specr(specs))`, or switch progress bars on
#'    for the entire session with `progressr::handlers(global = TRUE)`.
#'
#'    \bold{Specifications that fail}
#'
#'    If a model cannot be fitted in some specifications (e.g., because a subset is
#'    too small or a model function throws an error), these specifications are dropped
#'    with a warning and all others are kept. The element `failed` of the resulting
#'    object (or the attribute `"failed"`, if `x` is a tibble) lists the dropped
#'    specifications with the respective `error`. This includes specifications whose
#'    model did not return the requested term. If all models fail, `specr()` stops with
#'    the first error.
#'
#'    \bold{Disclaimer}
#'
#'    We do see a lot of value in investigating how analytical choices
#'    affect a statistical outcome of interest. However, we strongly caution
#'    against using specr as a tool to somehow arrive at a better estimate
#'    compared to a single model. Running a specification curve analysis
#'    does not make your findings any more reliable, valid or generalizable
#'    than a single analysis. The method is meant to inform about the effects
#'    of analytical choices on results, and not a better way to estimate a
#'    correlation or effect.
#'
#'
#' @references \itemize{
#'  \item Simonsohn, U., Simmons, J.P. & Nelson, L.D. (2020). Specification curve analysis. *Nature Human Behaviour, 4*, 1208-1214. https://doi.org/10.1038/s41562-020-0912-z
#'  \item Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016). Increasing Transparency Through a Multiverse Analysis. *Perspectives on Psychological Science, 11*(5), 702-712. https://doi.org/10.1177/1745691616658637
#' }
#' @export
#'
#' @seealso [setup()] for the first step of setting up the specifications.
#' @seealso [summary.specr.object()] for how to summarize and inspect the results.
#' @seealso [plot.specr.object()] for plotting results.
#'
#' @examples
#' # Example 1 ----
#' # Setup up typical specifications
#' specs <- setup(data = example_data,
#'    y = c("y1", "y2"),
#'    x = c("x1", "x2"),
#'    model = "lm",
#'    controls = c("c1", "c2"),
#'    subsets = list(group1 = unique(example_data$group1)))
#'
#' # Run analysis (not parallelized)
#' results <- specr(specs)
#'
#' # Summary of the results
#' summary(results)
#'
#'
#' # Example 2 ----
#' # Working without S3 classes
#' specs2 <- setup(data = example_data,
#'     y = c("y1", "y2"),
#'     x = c("x1", "x2"),
#'     model = "lm",
#'     controls = "c1")
#'
#' # Working with tibbles
#' specs_tibble <- as_tibble(specs2)      # extract tibble from setup
#' results2 <- specr(specs_tibble,
#'                   data = example_data) # need to provide data!
#'
#' # Results (tibble instead of S3 class)
#' head(results2)
specr <- function(x,
                  data = NULL,
                  ...){


  # Start timing
  start <- Sys.time()

  . <- out <- term <- .term <- y <- NULL

  if(!inherits(x, c("specr.setup", "data.frame"))) {
    stop("You need to provide an object of class 'specr.setup' (or a tibble or data frame of the specification setup).\n  Use 'setup()' to create such a specification setup.")
  }

  if(!inherits(x, "specr.setup") && is.null(data)) {
    stop("You provided a tibble or data.frame with all the specifications. In that case, you also need to provide the data set that should be used for the analyses.")
  }

  if(inherits(x, "specr.setup") && !is.null(data)) {
    warning("`data` is ignored, because the data set is taken from the specification setup.", call. = FALSE)
  }

  # Collect data and specifications
  if(inherits(x, "specr.setup")) {

    data <- x$data
    specs <- x$specs

  } else {

    specs <- x

  }

  # Subset columns are the factor columns (see setup()) that refer to variables
  # in the data
  sub_cols <- names(specs)[vapply(specs, is.factor, logical(1)) & names(specs) %in% names(data)]

  # Number the specifications to detect those that return no parameter for x
  specs$.spec_id <- seq_len(nrow(specs))

  # Data choices (see `data_choices` in setup()): each specification is fitted
  # to its version of the processed data. The functions that process the data
  # are set aside while the models are fitted
  versions <- data_versions(specs, data)
  data_list <- versions$data
  specs$.data_id <- versions$id
  data_functions <- specs[["data_function"]]
  specs$data_function <- NULL

  # The requested term (see `term` in setup(); by default the term that equals x).
  # Stored under another name, because the results have a column `term`, too
  specs$.term <- if ("term" %in% names(specs)) specs$term else NA_character_
  specs$term <- NULL

  # Reports progress, if progressr is installed and progress bars are switched on
  progress <- make_progress(nrow(specs))

  # Fit one specification (a row of the specification grid). The helper is bound
  # locally so that parallel workers receive it together with this function
  subset_mask <- spec_subset_mask

  fit_spec <- function(...) {

    # Initialize specs as list
    l = list(...)

    # Create relevant subset (of the data version of this specification)
    data <- data_list[[l$.data_id]]
    s <- subset_mask(l, data, sub_cols)

    # A model that fails should not stop all others: keep its error message instead
    res <- tryCatch(
      do.call(
        what = l$model_function,
        args = list(
          formula = l$formula,
          data = data[s,])
      ),
      error = function(e) conditionMessage(e))

    if (!is.null(progress)) progress()

    res
  }

  # Differentiate between 1 and >1 workers
  if(methods::is(plan(), "sequential")) {

    res <- specs %>%
      dplyr::mutate(out = pmap(., fit_spec))

  } else {

    res <- specs %>%
      dplyr::mutate(out = future_pmap(., fit_spec, ...))

  }

  # Specifications that failed returned their error message
  is_failed <- vapply(res$out, is.character, logical(1))
  error <- rep(NA_character_, nrow(specs))
  error[is_failed] <- vapply(res$out[is_failed], paste, character(1), collapse = " ")

  if (any(is_failed)) {
    first <- which(is_failed)[1]
    first_error <- paste0(error[first], " (", specs$model[first], ": ", specs$formula[first], ")")
    if (all(is_failed)) {
      stop("None of the specifications could be fitted. First error: ", first_error, call. = FALSE)
    }
    warning(sum(is_failed), " of ", nrow(specs), " specification(s) could not be fitted and were dropped. ",
            "First error: ", first_error, ". See ",
            if (inherits(x, "specr.setup")) "`$failed`" else "`attr(, \"failed\")`",
            " of the results for all errors.", call. = FALSE)
  }

  res <- res[!is_failed, ] %>%
    tidyr::unnest(out)
  all_terms <- res[c(".spec_id", "term")]

  # Select relevant term
  if("op" %in% names(res)) {
    res <- res %>%
      dplyr::filter(term == dplyr::coalesce(.term, paste(y, "~", x)))
  } else {
    res <- res %>%
      dplyr::filter(term == dplyr::coalesce(.term, as.character(x)))
  }

  # Warn about specifications that did not return the requested parameter
  no_term <- !is_failed & !specs$.spec_id %in% res$.spec_id
  if (any(no_term)) {
    available <- unique(all_terms$term[all_terms$.spec_id %in% which(no_term)])
    available <- paste0(paste0("'", utils::head(available, 8), "'", collapse = ", "),
                        if (length(available) > 8) ", ...")
    if (any(is.na(specs$.term[no_term]))) {
      warning(sum(no_term), " of ", nrow(specs), " specification(s) returned no estimate for the independent variable ",
              "(no term equal to `x`) and were dropped. This happens, for example, if `x` is a factor or ",
              "character variable (with terms such as 'xB'). Please recode such variables as numeric ",
              "(e.g., dummy) variables, or choose the estimate with `term` in setup(). ",
              "Terms in these models: ", available, ".", call. = FALSE)
    } else {
      warning(sum(no_term), " of ", nrow(specs), " specification(s) returned no estimate for the requested `term` ",
              "(e.g., '", specs$.term[no_term][1], "') and were dropped. ",
              "Terms in these models: ", available, ".", call. = FALSE)
    }
    error[no_term] <- "The model returned no estimate for the requested term."
  }
  if (!is.null(data_functions)) {
    res$data_function <- data_functions[res$.spec_id]
    res <- dplyr::relocate(res, "data_function", .after = "model_function")
  }
  res$.spec_id <- NULL
  res$.term <- NULL
  res$.data_id <- NULL

  # List of all dropped specifications
  failed <- specs
  if (any(!is.na(specs$.term))) failed$term <- specs$.term
  failed$error <- error
  failed <- as_tibble(failed[!is.na(error), setdiff(names(failed), c(".spec_id", ".term", ".data_id", "model_function"))])

  # Compute time
  time <- difftime(Sys.time(), start, units = "secs")
  time <- paste(round(as.numeric(time), 3), "sec elapsed")

  # Create S3 class
  if(inherits(x, "specr.setup")) {

  # Create S3 class
  output <- list(data = res,
                 n_specs = nrow(res),
                 x = x$x,
                 y = x$y,
                 model = x$model,
                 controls = x$controls,
                 subsets = x$subsets,
                 add_to_formula = x$add_to_formula,
                 n_removed = x$n_removed,
                 failed = failed,
                 workers = nbrOfWorkers(),
                 time = time)

  # Names of the steps of processing the data (only if there are any)
  if (!is.null(x$data_choices)) output$data_choices <- x$data_choices

  # Set class
  class(output) <- "specr.object"

  } else {

  # Create tibble
  output <- as_tibble(res)
  if (nrow(failed) > 0) attr(output, "failed") <- failed

  }

  return(output)

}
