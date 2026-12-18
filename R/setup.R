#' Specifying analytical decisions in a specification setup
#'
#' @description Creates all possible specifications as a combination of
#'    different dependent and independent variables, model types, control
#'    variables, potential subset analyses, as well as potentially other
#'    analytic choices. This function represents the first step in the
#'    analytic framework implemented in the package \code{specr}. The resulting
#'    class \code{specr.setup} then needs to be passed to the core function of
#'    the package called \code{specr()}, which fits the specified models across
#'    all specifications.
#'
#' @param data The data set that should be used for the analysis
#' @param y A character vector denoting the dependent variables
#' @param x A character vector denoting the independent variables (which should be
#'    numeric variables, see details)
#' @param model A character vector with the names of the model functions that
#'    should be estimated (e.g., `"lm"` or the name of a custom function), or a
#'    named list of functions (e.g., `list(ols = lm, robust = MASS::rlm)`), in
#'    which case the names are used as labels for the models. Any function that
#'    accepts the arguments `formula` and `data` can be used, including custom
#'    wrappers around other model functions (e.g., for survival models, fixed
#'    effects models, or weighted regressions; see
#'    `vignette("different-specifications")`).
#' @param subsets Specification of potential subsets/groups as list.  There are two ways
#'    in which these can be specified that both start from the assumption that the
#'    "grouping" variable is in the data set. The simplest way is to provide a named
#'    vector within the list, whose name is the variable that should be used for
#'    subsetting and whose values are the values that reflect the subsets (e.g.,
#'    `list(group2 = c("female", "male"))`). In this case, the specifications will
#'    include "all", "only female" and "only male". Alternatively, you can also use
#'    the `unique` function to extract that vector directly from the data set
#'    (e.g., `list(group2 = unique(example_data$group2))`). Both approaches lead to the
#'    same result. The former, however, has the advantages that one can also remove some of the
#'    subgroups (e.g. `list(group2 = c("female"))`). In this case, the specifications
#'    will include "all" (no subset) and "only females". See examples for more details. Missing values (NA) among the subset values are ignored.
#' @param controls A vector of the control variables that should be included.
#'    Defaults to NULL.
#' @param add_to_formula A string specifying aspects that should always be
#'    included in the formula (e.g. a constant covariate, random effect structures...).
#'    The placeholders `{x}` and `{y}` are replaced by the independent and dependent
#'    variable of each specification (e.g., `"{x}:c1"` to add an interaction).
#' @param fun1 A function that extracts the parameters of interest from the
#'    fitted models. Defaults to [tidy][broom::broom-package], which works
#'    with a large range of different models.
#' @param fun2 A function that extracts fit indices of interest from the models.
#'    Defaults to [glance][broom::broom-package], which works with a large range of
#'    different models. Note: Different models result in different fit indices. Thus,
#'    if you use different models within one specification curve analysis, this may not
#'    work. In this case, you can simply set `fun2 = NULL` to not extract any fit indices.
#' @param simplify Logical value indicating what type of combinations between
#'    control variables should be included in the specification. If FALSE (default),
#'    all combinations between the provided variables are created (none, each
#'    individually, each combination between each variable, all variables). If
#'    TRUE, only no covariates, each individually, and all covariates are included
#'    as specifications (akin to the default in specr version 0.2.1).
#' @param term A character vector naming the estimate(s) that should be extracted
#'    from the models. By default (`NULL`), this is the estimate whose term equals `x`.
#'    Use it to extract other parameters, such as an interaction (`"{x}:c1"`) or the
#'    contrasts of a factor (`c("groupB", "groupC")`). The placeholders `{x}` and `{y}`
#'    are replaced by the variables of each specification. The names have to
#'    match the column `term` returned by `fun1`. If several terms are given, each of
#'    them is treated as a specification of its own.
#' @param complete_cases How should missing values be handled? Most models drop rows
#'    with missing values in the variables they include, so that specifications
#'    may be based on different observations. By default (`NULL`), `setup()` warns if this is
#'    the case. If `TRUE`, all rows with a missing value in any variable that
#'    is used in any of the formulas are removed, so that all specifications are based on
#'    the same observations (apart from subsetting). If `FALSE`, each specification
#'    uses all rows available to it, without a warning. Subset variables and variables
#'    that are only used within custom model functions (e.g., weights) are not considered.
#' @param data_choices Different ways of processing the data (e.g., rules for
#'    excluding outliers, transformations, or the treatment of missing values) as
#'    an analytical choice of its own. A named list of functions that each take
#'    the data set and return the processed data set, e.g.
#'    `list(all = function(data) data, adults = function(data) data[data$age >= 18, ])`.
#'    The names are used as labels. All options that should be part of the
#'    analysis have to be listed, including the unprocessed data if applicable.
#'    Several steps can be given as a named list of such lists, e.g.
#'    `list(outliers = list(...), transform = list(...))`: their options are
#'    combined with each other and applied in the order given. Functions with the
#'    arguments `x` and/or `y` (after the data) receive the names of the
#'    independent and dependent variable of each specification. See
#'    [outlier_choices()], [impute_choices()] and [transform_choices()] for
#'    ready-made options, the details below, and `vignette("data-choices")`.
#'
#' @return An object of class \code{specr.setup} which includes all possible
#'    specifications based on combinations of the analytic choices. The
#'    resulting list includes a specification tibble, the data set, and additional
#'    information about the universe of specifications. Use
#'    \code{methods(class = "specr.setup")} for an overview on available methods.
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
#'    It is assumed that you want to estimate the relationship between two variables
#'    (\code{x} and \code{y}). What varies may be what variables should be used for
#'    \code{x} and \code{y}, what model should be used to estimate the relationship,
#'    whether the relationship should be estimated for certain subsets, and whether
#'    different combinations of control variables should be included. This
#'    allows to (re)produce almost any analytical decision imaginable. See examples
#'    below for how a number of typical analytical decision can be implemented.
#'    Afterwards you pass the resulting object of a class \code{specr.setup} to the
#'    function \code{specr()} to run the specification curve analysis.
#'
#'    By default, \code{specr()} extracts the estimate whose term equals \code{x}, so the
#'    independent variables should be numeric. For factor or character variables,
#'    models return terms such as "xB", so either recode them as (dummy) variables or
#'    name the contrasts that should be extracted with the argument \code{term}.
#'
#'    \bold{Data choices}
#'
#'    With \code{data_choices}, each specification is fitted to the data as
#'    processed by one option of each step (a "data multiverse", Steegen et al.,
#'    2016). The functions are applied to the complete data set, before it is
#'    subsetted (see \code{subsets}). Each step results in a column in the
#'    specifications (named after the step, or \code{data_choices} if there is only a
#'    list of functions), which can be used like any other analytical choice in
#'    summaries and plots. The functions have to return the same data whenever they
#'    are called (so set a seed within functions that involve randomness),
#'    because the data are processed again by \code{specr()},
#'    \code{infer_curve()} and \code{standardize_curve()}. With
#'    \code{complete_cases = TRUE}, rows with missing values are removed after the
#'    data have been processed, i.e., within each version of the data.
#'
#'    Note, the resulting class of \code{specr.setup} allows to use generic functions.
#'    Use \code{methods(class = "specr.setup")} for an overview on available methods and
#'    e.g., \code{?summary.specr.setup} to view the dedicated help page.
#'
#' @references \itemize{
#'  \item Simonsohn, U., Simmons, J.P. & Nelson, L.D. (2020). Specification curve analysis. *Nature Human Behaviour, 4*, 1208-1214. https://doi.org/10.1038/s41562-020-0912-z
#'  \item Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016). Increasing Transparency Through a Multiverse Analysis. *Perspectives on Psychological Science, 11*(5), 702-712. https://doi.org/10.1177/1745691616658637
#' }
#' @export
#'
#' @seealso [specr()] for the second step of actually running the actual specification curve analysis
#' @seealso [summary.specr.setup()] for how to summarize and inspect the resulting specifications
#' @seealso [plot.specr.setup()] for creating a visual summary of the specification setup.
#'
#' @examples
#' ## Example 1 ----
#' # Setting up typical specifications
#' specs <- setup(data = example_data,
#'    x = c("x1", "x2"),
#'    y = c("y1", "y2"),
#'    model = "lm",
#'    controls = c("c1", "c2", "c3"),
#'    subsets = list(group1 = c("young", "middle", "old"),
#'                   group2 = c("female", "male")),
#'    simplify = TRUE)
#'
#' # Check specifications
#' summary(specs, rows = 18)
#'
#'
#' ## Example 2 ----
#' # Setting up specifications for multilevel models
#' specs <- setup(data = example_data,
#'    x = c("x1", "x2"),
#'    y = c("y1", "y2"),
#'    model = c("lmer"),                                   # multilevel model
#'    subsets = list(group1 = c("young", "old"),           # only young and old!
#'                   group2 = unique(example_data$group2)),# alternative specification
#'    controls = c("c1", "c2"),
#'    add_to_formula = "(1|group2)")                       # random effect in all models
#'
#' # Check specifications
#' summary(specs)
#'
#'
#' ## Example 3 ----
#' # Setting up specifications with a different parameter extract functions
#'
#' # Create custom extract function to extract different parameter and model
#' tidy_99 <- function(x) {
#'   fit <- broom::tidy(x,
#'      conf.int = TRUE,
#'      conf.level = .99)         # different alpha error rate
#'   fit$full_model = list(x)     # include entire model fit object as list
#'   return(fit)
#' }
#'
#' # Setup specs
#' specs <- setup(data = example_data,
#'    x = c("x1", "x2"),
#'    y = c("y1", "y2"),
#'    model = "lm",
#'    fun1 = tidy_99,             # pass new function to setup
#'    add_to_formula = "c1 + c2") # set of covariates in all models
#'
#' # Check specifications
#' summary(specs)
#'
#'
#' ## Example 4 ----
#' # Model functions as a named list (the names are used as labels)
#'
#' # Custom function, e.g. a weighted regression (any function with the
#' # arguments `formula` and `data` works, e.g. also wrappers around
#' # fixest::feols() or survival::coxph(), see vignette("different-specifications"))
#' weighted_lm <- function(formula, data) {
#'   lm(formula, data = data, weights = rep(1:2, length.out = nrow(data)))
#' }
#'
#' specs <- setup(data = example_data,
#'    x = c("x1", "x2"),
#'    y = "y1",
#'    model = list(ols = lm, weighted = weighted_lm),
#'    controls = "c1")
#'
#' # Check specifications
#' summary(specs)
#'
#'
#' ## Example 5 ----
#' # Extracting other estimates than that of x: an interaction...
#' specs <- setup(data = example_data,
#'    x = c("x1", "x2"),
#'    y = "y1",
#'    model = "lm",
#'    controls = "c2",
#'    add_to_formula = "c1 + {x}:c1",
#'    term = "{x}:c1")
#'
#' # ... or the contrasts of a factor
#' specs <- setup(data = example_data,
#'    x = "group1",
#'    y = c("y1", "y2"),
#'    model = "lm",
#'    controls = "c1",
#'    term = c("group1old", "group1young"))
#'
#' # Check specifications
#' summary(specs)
#'
#'
#' ## Example 6 ----
#' # Different ways of processing the data as analytical choice
#' specs <- setup(data = example_data,
#'    x = "x1",
#'    y = c("y1", "y2"),
#'    model = "lm",
#'    controls = "c1",
#'    data_choices = list(
#'      outliers = outlier_choices(sd = c(2.5, 3)),            # ready-made options
#'      sample = list(all = function(data) data,               # custom functions
#'                    adults = function(data) data[data$group1 != "young", ])))
#'
#' # Check specifications
#' summary(specs)
setup <- function(data,
                  x,
                  y,
                  model,
                  controls = NULL,
                  subsets = NULL,
                  add_to_formula = NULL,
                  fun1 = function(x) broom::tidy(x, conf.int = TRUE),
                  fun2 = function(x) broom::glance(x),
                  simplify = FALSE,
                  term = NULL,
                  complete_cases = NULL,
                  data_choices = NULL) {

  . <- group_var <- NULL

  if (rlang::is_missing(data)) {
    stop("You must provide the data set that should be used in the analyses.")
  }

  if (rlang::is_missing(x)) {
    stop("You must specify at least one independent variable `x`.")
  }

  if (rlang::is_missing(y)) {
    stop("You must specify at least one dependent variable `y`.")
  }

  if (rlang::is_missing(model)) {
    stop("You must name at least one model function (e.g., 'lm').")
  }

  # Models can be given as names of functions, or as a named list of functions
  # (whose names are then used as labels)
  if (is.list(model)) {
    if (is.null(names(model)) || any(names(model) == "") ||
        !all(purrr::map_lgl(model, is.function))) {
      stop("If `model` is a list, it must be a named list of functions, e.g. `list(ols = lm)`.")
    }
    model_functions <- model
    model <- names(model)
  } else if (is.character(model)) {
    model_functions <- stats::setNames(as.list(model), model)
  } else {
    stop("`model` must be a character vector with the name(s) of the model function(s), e.g. \"lm\", or a named list of functions, e.g. `list(ols = lm)`.")
  }

  if (!is.null(term) && (!is.character(term) || length(term) == 0 || anyNA(term) || any(duplicated(term)))) {
    stop("`term` must be a character vector with the (unique) names of the terms to extract, e.g. \"{x}:c1\".")
  }

  if (!is.null(complete_cases) && !isTRUE(complete_cases) && !isFALSE(complete_cases)) {
    stop("`complete_cases` must be TRUE, FALSE, or NULL.")
  }

  # Independent variables must be numeric, as only the estimate whose term
  # equals x is extracted (factors would result in terms such as "xB")
  x_in_data <- x[x %in% names(data)]
  non_numeric <- x_in_data[!purrr::map_lgl(x_in_data, function(v) is.numeric(data[[v]]))]
  if (is.null(term) && length(non_numeric) > 0) {
    warning("The independent variable(s) ", paste(non_numeric, collapse = ", "), " are not numeric. ",
            "specr() extracts the estimate whose term equals `x`, but for factor, character, or logical ",
            "variables, models return terms such as '", non_numeric[1], "B' instead, so that no estimates ",
            "would be extracted. Please recode such variables as numeric (e.g., dummy) variables, ",
            "or choose the estimate(s) with `term`.",
            call. = FALSE)
  }

  if (any(duplicated(x))| any(duplicated(y)) | any(duplicated(model)) | any(duplicated(controls))) {
    stop("Duplicate values in x, y, model, and controls are not allowed.")
  }

  if (!is.null(subsets) && !inherits(subsets, "list")) {
    stop("Subsets must be an object of class 'list'")
  }

  if (!is.null(subsets)) {

    if (is.null(names(subsets)) || any(names(subsets) == "") || any(duplicated(names(subsets)))) {
      stop("Each element of `subsets` must be named after a grouping variable in the data, and names must be unique (e.g., `list(group2 = c(\"female\", \"male\"))`).")
    }

    reserved <- c("x", "y", "model", "controls", "subsets", "formula", "model_function", "term",
                  "data_function", "data_choices")
    if (any(names(subsets) %in% reserved)) {
      stop("Subset variables cannot be named ", paste0("'", reserved, "'", collapse = ", "), ".")
    }

    if (!all(names(subsets) %in% names(data))) {
      stop("The following subset variable(s) are not in the data: ",
           paste(setdiff(names(subsets), names(data)), collapse = ", "), ".")
    }

    # NA is used internally for "all" (no subsetting)
    subsets <- purrr::map(subsets, function(x) x[!is.na(x)])

    if (any(purrr::map_lgl(subsets, function(x) any(duplicated(x))))) {
      stop("Duplicate values within `subsets` are not allowed.")
    }
  }

  if (!is.null(data_choices)) {
    data_choices <- check_data_choices(
      data_choices,
      reserved = c("x", "y", "model", "controls", "subsets", "formula", "model_function",
                   "term", "data_function", names(subsets)))
  }

  # The default extraction functions should not keep the environment of this
  # function (and thus a copy of the data) alive in every specification
  if (missing(fun1)) environment(fun1) <- asNamespace("specr")
  if (missing(fun2)) environment(fun2) <- asNamespace("specr")

  if(isTRUE(simplify)) {
    controls <- expand_covariate_simple(controls)
  } else {
    controls <- expand_covariate(controls)
  }

  if(!is.null(subsets)) {

    # Create all subset combinations
    group_vars <- subsets %>%
      map(function(x) append(x, NA)) %>%
      expand.grid

    # Exand across choices
    grid <- expand_grid(
      x,
      y,
      model,
      controls,
      group_vars
    )

  } else {

    # Expand across choices
    grid <- expand_grid(
      x,
      y,
      model,
      controls,
      group_var = "all"
    )

}

  # Filter out non-meaningful specs (e.g., where independent and dependent variable,
  # or a control and the independent or dependent variable, are the same). Controls
  # are matched exactly, so that e.g. x1 does not exclude a control x10
  grid <- grid %>%
    filter(x != y) %>%
    rowwise %>%
    filter(!any(c(x, y) %in% strsplit(controls, " + ", fixed = TRUE)[[1]])) %>%
    ungroup


  # In case nothing should be addded to the formula
  if(is.null(add_to_formula)) {

    grid <- grid %>%
      mutate(formula = str_glue("{y} ~ {x} + {controls}"))

  # In case something should be added to the formula
  } else {

    grid <- grid %>%
      mutate(formula = str_glue("{y} ~ {x} + {controls} + {fill_placeholders(add_to_formula, x, y)}"))
  }

  # Data choices: one specification per combination of the options of all
  # steps, with the function that processes its data
  if (!is.null(data_choices)) {

    combos <- expand.grid(lapply(data_choices, names), stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
    # (the options of the last step vary fastest, as for the other choices)
    combos <- combos[do.call(order, lapply(combos, function(v) match(v, unique(v)))), , drop = FALSE]
    combo_labels <- lapply(seq_len(nrow(combos)), function(i) unlist(combos[i, , drop = FALSE]))
    used_vars <- intersect(
      unique(unlist(lapply(unique(as.character(grid$formula)), function(f) {
        tryCatch(all.vars(str2lang(f)), error = function(e) character(0))
      }))),
      names(data))

    data_functions <- function(complete = NULL) {
      lapply(combo_labels, function(labels) {
        compose_data_choices(Map(function(step, option) data_choices[[step]][[option]], names(labels), labels),
                             labels = labels,
                             complete = complete)
      })
    }

    n_grid <- nrow(grid)
    combo_id <- rep(seq_len(nrow(combos)), times = n_grid)
    grid <- grid[rep(seq_len(n_grid), each = nrow(combos)), ]
    for (step in names(data_choices)) grid[[step]] <- combos[[step]][combo_id]
    grid$data_function <- data_functions()[combo_id]

    versions <- data_versions(grid, data)

    same <- duplicated_data_choices(grid, versions)
    if (!is.null(same)) {
      warning("Some data choices result in identical data (e.g., '", same[1], "' and '", same[2],
              "'), so that their specifications are duplicates and count more than once.", call. = FALSE)
    }
  }

  # Missing values: by default, warn if they differ between specifications
  n_removed <- 0

  if (!is.null(data_choices)) {

    # ... within each version of the data
    lost <- lapply(seq_along(versions$data), function(v) {
      missing_by_spec(grid$formula[versions$id == v], versions$data[[v]])
    })
    unequal <- any(vapply(lost, function(l) {
      !is.null(l) && any(rowSums(l) %in% seq_len(NCOL(l) - 1))
    }, logical(1)))

    if (isTRUE(complete_cases)) {

      incomplete <- vapply(versions$data, function(d) {
        sum(!stats::complete.cases(d[intersect(used_vars, names(d))]))
      }, numeric(1))
      n_rows <- vapply(versions$data, nrow, numeric(1))
      if (any(incomplete == n_rows)) {
        stop("`complete_cases = TRUE` would remove all rows, as each has a missing value in at least one variable.")
      }
      n_removed <- max(incomplete)
      if (n_removed > 0) {
        message("complete_cases = TRUE: ",
                if (min(incomplete) == n_removed) n_removed else paste(min(incomplete), "to", n_removed),
                " rows with missing values are removed within each version of the data.")
        grid$data_function <- data_functions(complete = used_vars)[combo_id]
      }

    } else if (is.null(complete_cases) && unequal) {

      n_complete <- range(unlist(lapply(lost, function(l) if (!is.null(l)) colSums(!l))))
      warning("Because of missing values, the specifications are not based on the same observations (",
              if (n_complete[1] == n_complete[2]) n_complete[1] else paste(n_complete, collapse = " to "),
              " rows, before subsetting), even within the same version of the data, so estimates may differ due to the sample. ",
              "Use `complete_cases = TRUE` to use the same observations in all specifications of a version of the data, ",
              "or `complete_cases = FALSE` to keep them as they are without this warning.", call. = FALSE)
    }

  }

  lost <- if (is.null(data_choices)) missing_by_spec(grid$formula, data)

  if (isTRUE(complete_cases) && any(lost)) {

    incomplete <- rowSums(lost) > 0
    if (all(incomplete)) {
      stop("`complete_cases = TRUE` would remove all rows, as each has a missing value in at least one variable.")
    }
    n_removed <- sum(incomplete)
    message("complete_cases = TRUE: ", n_removed, " of ", nrow(data),
            " rows with missing values are removed for all specifications.")
    data <- data[!incomplete, , drop = FALSE]

  } else if (is.null(complete_cases) && !is.null(lost) &&
             any(rowSums(lost) %in% seq_len(NCOL(lost) - 1))) {

    n_complete <- range(colSums(!lost))
    warning("Because of missing values, the specifications are not based on the same observations (",
            if (n_complete[1] == n_complete[2]) n_complete[1] else paste(n_complete, collapse = " to "),
            " of ", nrow(data), " rows, before subsetting), so estimates may differ due to the sample. ",
            "Use `complete_cases = TRUE` to use the same observations in all specifications, ",
            "or `complete_cases = FALSE` to keep them as they are without this warning.", call. = FALSE)
  }

  # Transform model string into actual function that also extracts parameters
  grid <- grid %>%
    mutate(model_function = purrr::map(model,
                                       function(x) tidy_model(model_functions[[x]],
                                                              fun1 = fun1,
                                                              fun2 = fun2)))

  # Data choices come after the subsets
  if (!is.null(data_choices)) {
    grid <- dplyr::relocate(grid, dplyr::all_of(names(data_choices)), .before = "formula")
    grid <- dplyr::relocate(grid, "data_function", .after = "model_function")
  }

  pos_formula <- which(names(grid) == "formula")
  subsets_names <- grid[5:pos_formula] %>%
    select(-dplyr::any_of(names(data_choices))) %>%
    select(-"formula") %>%
    names

  if(subsets_names[1] != "group_var") {

    # Create subset variable (combination of group variables)
     grid <- grid %>%
       mutate(dplyr::across(all_of(subsets_names), ~ as.character(.))) %>%
       tidyr::unite(subsets, all_of(subsets_names), sep = " & ", remove = FALSE, na.rm = TRUE) %>%
       mutate(across(all_of(subsets_names),~ as.factor(.)),
              subsets = ifelse(subsets == "", "all", subsets))

  } else {

    grid <- grid %>%
      rename(subsets = group_var)
    subsets_names <- "none"
  }

  # Transform controls variable
  grid <- grid %>%
    mutate(controls = ifelse(controls == "1", "no covariates", controls))

  if(isTRUE(simplify)) {

    grid <- grid %>%
      mutate(controls = ifelse(grepl("\\+", controls), "all covariates", controls))

  }

  # Add the term(s) that should be extracted, one specification per term
  if (!is.null(term)) {

    grid <- grid[rep(seq_len(nrow(grid)), each = length(term)), ]
    grid$term <- fill_placeholders(rep(term, length.out = nrow(grid)), grid$x, grid$y)
    grid <- dplyr::relocate(grid, "term", .before = "formula")
  }

    # Create list of relevant objects
    res <- list(specs = grid,
                n_specs = nrow(grid),
                x = x,
                y = y,
                model = model,
                controls = controls,
                subsets = subsets_names,
                fun1 = fun1,
                fun2 = fun2,
                add_to_formula = add_to_formula,
                term = term,
                n_removed = n_removed,
                data = data)

    # Names of the steps of processing the data (only if there are any)
    if (!is.null(data_choices)) res$data_choices <- names(data_choices)

    # Set class
    class(res) <- "specr.setup"

    return(res)

}


