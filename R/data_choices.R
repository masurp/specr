#' Ready-made choices for processing the data
#'
#' @description These functions create common options for the argument
#'    `data_choices` of [setup()], so that they do not have to be written by hand:
#'    different rules for outliers (`outlier_choices()`), simple ways of
#'    imputing missing values (`impute_choices()`), and transformations of
#'    variables (`transform_choices()`). Each of them returns a named list of
#'    functions, i.e., one step of processing the data with several options.
#'
#' @param sd,mad,iqr Numeric vectors with the thresholds that define an outlier
#'    (each threshold becomes one option). A value is an outlier if it is more
#'    than `sd` standard deviations away from the mean, more than `mad` median
#'    absolute deviations (scaled to the standard deviation of a normal
#'    distribution, see [stats::mad()]) away from the median, or more than `iqr`
#'    interquartile ranges below the first or above the third quartile (with
#'    `iqr = 1.5`, the rule used in boxplots). There are no defaults: at least
#'    one threshold has to be given.
#' @param vars A character vector with the names of the variables that the rule
#'    is applied to. The placeholders `"{x}"` and `"{y}"` stand for the
#'    independent and dependent variable of each specification, so that, by
#'    default, outliers are only determined in the two variables a model is
#'    about. For `impute_choices()` and `transform_choices()`, the variables
#'    always have to be named.
#' @param action What should happen with outliers? With `"exclude"` (default),
#'    all rows with an outlier in one of the variables are removed. With
#'    `"winsorize"`, outliers are set to the threshold they exceed, and all rows
#'    are kept.
#' @param none Logical value indicating whether the option to keep all values
#'    as they are (`"none"`) should be included. Defaults to TRUE.
#' @param methods A character vector with the options to include. For
#'    `impute_choices()`: `"none"` (missing values are left as they are, so that
#'    models drop these rows), `"mean"`, `"median"`, or `"regression"` (see
#'    details). For `transform_choices()`: `"none"`, `"log"`, `"log1p"` (i.e.,
#'    log(1 + x), for variables that include zero), `"sqrt"`, or `"rank"`.
#' @param predictors For `methods = "regression"`: a character vector with the
#'    names of the variables that are used to predict the missing values, in
#'    addition to the other variables in `vars`. Defaults to `"{x}"`, the
#'    independent variable of each specification.
#'
#' @details
#'    \bold{Outliers.} The thresholds are computed from all rows of the data
#'    (i.e., before the data are subsetted) and separately for each variable.
#'    Missing values are not outliers. Variables with only two distinct values
#'    (e.g., dummy variables) are left as they are, because outliers are not
#'    defined for them. If the median absolute deviation or the interquartile
#'    range of a variable is zero, the rule cannot be applied and results in an
#'    error.
#'
#'    \bold{Missing values.} All three methods fill in a single value and treat
#'    it as if it was observed. Standard errors are therefore too small, and with
#'    `"mean"` and `"median"`, relationships with the imputed variable are
#'    underestimated. They are implemented because they are frequently used, not
#'    because they are recommended. With `"regression"`, each variable is
#'    predicted from the `predictors` and the other variables in `vars` (linear
#'    regression based on the rows in which all of them are observed). Values
#'    remain missing in rows in which one of these variables is missing, too.
#'    The dependent variable should not be among the predictors, as this
#'    inflates the estimates. For multiple imputation, the models need to be
#'    pooled within a custom model function instead.
#'
#'    \bold{Transformations.} The variables keep their names, so the formulas
#'    stay the same. Note, however, that a transformation of the independent or
#'    dependent variable changes the meaning (and scale) of the estimate, so that
#'    estimates are no longer directly comparable across these options (see
#'    [standardize_curve()] for comparable effect sizes). `"log"` requires
#'    values above zero, `"log1p"` values above -1 and `"sqrt"` values of at
#'    least zero; missing values remain missing.
#'
#'    The steps of several of these functions can be combined, and custom
#'    functions can be added to their results with `c()`, see the examples and
#'    `vignette("data-choices")`.
#'
#' @return A named list of functions that can be passed to (or used as one
#'    element of) the argument `data_choices` of [setup()]. The names are the
#'    labels of the options, e.g. `"none"`, `"2.5 SD"`, and `"3 MAD"`.
#'
#' @seealso [setup()], in particular its argument `data_choices`.
#'
#' @name data_choices
#' @aliases outlier_choices impute_choices transform_choices
#'
#' @examples
#' # Three ways of dealing with outliers in x and y
#' outliers <- outlier_choices(sd = c(2.5, 3))
#' names(outliers)
#'
#' specs <- setup(data = example_data,
#'    x = "x1",
#'    y = c("y1", "y2"),
#'    model = "lm",
#'    controls = "c1",
#'    data_choices = outliers)
#'
#' results <- specr(specs)
#' summary(results, type = "curve", group = "data_choices")
#'
#' # Several steps, which are combined with each other, and a custom function
#' specs <- setup(data = example_data,
#'    x = "x1",
#'    y = "y1",
#'    model = "lm",
#'    controls = "c1",
#'    data_choices = list(
#'      outliers = c(outlier_choices(mad = 3, action = "winsorize"),
#'                   list("below 5" = function(data) data[abs(data$x1) < 5, ])),
#'      transform = transform_choices("c1", c("none", "rank"))))
#'
#' summary(specs)
NULL


#' @rdname data_choices
#' @export
outlier_choices <- function(sd = NULL,
                            mad = NULL,
                            iqr = NULL,
                            vars = c("{x}", "{y}"),
                            action = c("exclude", "winsorize"),
                            none = TRUE) {

  action <- match.arg(action)
  check_choice_vars(vars)

  rules <- list(SD = sd, MAD = mad, IQR = iqr)
  rules <- rules[!vapply(rules, is.null, logical(1))]

  if (length(rules) == 0) {
    stop("You must provide at least one threshold (`sd`, `mad`, or `iqr`), e.g. `outlier_choices(sd = 3)`.")
  }

  for (rule in names(rules)) {
    k <- rules[[rule]]
    if (!is.numeric(k) || anyNA(k) || any(k <= 0) || any(duplicated(k))) {
      stop("`", tolower(rule), "` must be a numeric vector of (unique) positive thresholds.")
    }
  }

  if (!isTRUE(none) && !isFALSE(none)) {
    stop("`none` must be TRUE or FALSE.")
  }

  choices <- if (none) list(none = function(data) data) else list()

  for (rule in names(rules)) {
    for (k in rules[[rule]]) {
      label <- paste0(format(k), " ", rule, if (action == "winsorize") " (winsorized)")
      choices[[label]] <- outlier_function(vars, rule, k, action)
    }
  }

  choices
}


#' @rdname data_choices
#' @export
impute_choices <- function(vars,
                           methods,
                           predictors = "{x}") {

  if (rlang::is_missing(vars)) {
    stop("You must name the variables whose missing values should be imputed (`vars`).")
  }
  check_choice_vars(vars)
  methods <- check_choice_methods(methods, c("none", "mean", "median", "regression"))

  if (!is.null(predictors)) check_choice_vars(predictors, "predictors")

  choices <- list()

  for (method in methods) {
    choices[[method]] <- if (method == "none") {
      function(data) data
    } else if (method == "regression") {
      impute_regression_function(vars, predictors)
    } else {
      impute_value_function(vars, method)
    }
  }

  choices
}


#' @rdname data_choices
#' @export
transform_choices <- function(vars,
                              methods) {

  if (rlang::is_missing(vars)) {
    stop("You must name the variables that should be transformed (`vars`).")
  }
  check_choice_vars(vars)
  methods <- check_choice_methods(methods, c("none", "log", "log1p", "sqrt", "rank"))

  choices <- list()

  for (method in methods) {
    choices[[method]] <- if (method == "none") function(data) data else transform_function(vars, method)
  }

  choices
}


# Helpers for the ready-made data choices ----

check_choice_vars <- function(vars, name = "vars") {

  if (!is.character(vars) || length(vars) == 0 || anyNA(vars) || any(duplicated(vars))) {
    stop("`", name, "` must be a character vector with the (unique) names of variables, e.g. \"{x}\" or \"c1\".")
  }
}

check_choice_methods <- function(methods, available) {

  if (rlang::is_missing(methods) || !is.character(methods) || length(methods) == 0 ||
      !all(methods %in% available) || any(duplicated(methods))) {
    stop("`methods` must name the (unique) options to include: ",
         paste0("\"", available, "\"", collapse = ", "), ".")
  }

  methods
}

# Wraps `fun(data, vars)` into a data choice. `templates` is a list of character
# vectors with names of variables, whose placeholders are filled (`fun` gets
# them as a list). The choice only has the arguments `x` and `y` if the
# variables contain the respective placeholder, so that setup() knows whether
# the processed data differ between specifications
choice_function <- function(templates, fun) {

  force(templates)
  force(fun)
  uses_x <- any(grepl("{x}", unlist(templates), fixed = TRUE))
  uses_y <- any(grepl("{y}", unlist(templates), fixed = TRUE))

  resolve <- function(data, x, y) {
    filled <- lapply(templates, function(v) unique(fill_placeholders(v, x, y)))
    absent <- setdiff(unlist(filled), names(data))
    if (length(absent) > 0) {
      stop("The variable(s) ", paste(absent, collapse = ", "), " are not in the data.")
    }
    filled
  }

  if (uses_x && uses_y) {
    function(data, x, y) fun(data, resolve(data, x, y))
  } else if (uses_x) {
    function(data, x) fun(data, resolve(data, x, ""))
  } else if (uses_y) {
    function(data, y) fun(data, resolve(data, "", y))
  } else {
    function(data) fun(data, resolve(data, "", ""))
  }
}

# Lower and upper threshold beyond which values of `v` are outliers
outlier_limits <- function(v, rule, k, name) {

  if (rule == "SD") {
    center <- mean(v, na.rm = TRUE)
    spread <- stats::sd(v, na.rm = TRUE)
    limits <- center + c(-1, 1) * k * spread
  } else if (rule == "MAD") {
    center <- stats::median(v, na.rm = TRUE)
    spread <- stats::mad(v, na.rm = TRUE)
    limits <- center + c(-1, 1) * k * spread
  } else {
    quartiles <- unname(stats::quantile(v, c(.25, .75), na.rm = TRUE))
    spread <- quartiles[2] - quartiles[1]
    limits <- quartiles + c(-1, 1) * k * spread
  }

  if (!is.finite(spread) || spread == 0) {
    stop("The outlier rule (", k, " ", rule, ") cannot be applied to `", name, "`, because its ",
         c(SD = "standard deviation", MAD = "median absolute deviation", IQR = "interquartile range")[[rule]],
         " is zero or cannot be computed.")
  }

  limits
}

outlier_function <- function(vars, rule, k, action) {

  force(rule)
  force(k)
  force(action)

  choice_function(list(vars = vars), function(data, resolved) {

    keep <- rep(TRUE, nrow(data))

    for (name in resolved$vars) {

      v <- data[[name]]
      if (!is.numeric(v)) {
        stop("Outliers can only be determined in numeric variables, but `", name, "` is not numeric.")
      }
      # Outliers are not defined for variables with two values (e.g., dummies)
      if (length(unique(v[!is.na(v)])) < 3) next

      limits <- outlier_limits(v, rule, k, name)

      if (action == "exclude") {
        keep <- keep & (is.na(v) | (v >= limits[1] & v <= limits[2]))
      } else {
        data[[name]] <- pmin(pmax(v, limits[1]), limits[2])
      }
    }

    data[keep, , drop = FALSE]
  })
}

impute_value_function <- function(vars, method) {

  force(method)

  choice_function(list(vars = vars), function(data, resolved) {

    for (name in resolved$vars) {

      v <- data[[name]]
      if (!is.numeric(v)) {
        stop("Missing values can only be imputed in numeric variables, but `", name, "` is not numeric.")
      }
      if (all(is.na(v))) {
        stop("Missing values in `", name, "` cannot be imputed, because all of its values are missing.")
      }
      value <- if (method == "mean") mean(v, na.rm = TRUE) else stats::median(v, na.rm = TRUE)
      data[[name]][is.na(v)] <- value
    }

    data
  })
}

impute_regression_function <- function(vars, predictors) {

  choice_function(list(vars = vars, predictors = predictors), function(data, resolved) {

    # All variables are predicted from the observed values of the others
    original <- as.data.frame(data)

    for (name in resolved$vars) {

      v <- original[[name]]
      if (!is.numeric(v)) {
        stop("Missing values can only be imputed in numeric variables, but `", name, "` is not numeric.")
      }
      others <- setdiff(unique(c(resolved$predictors, resolved$vars)), name)
      if (length(others) == 0) {
        stop("Regression imputation of `", name, "` requires at least one other variable (see `predictors`).")
      }
      if (!anyNA(v)) next

      formula <- stats::reformulate(paste0("`", others, "`"), response = as.name(name))
      fit <- stats::lm(formula, data = original)
      predicted <- suppressWarnings(stats::predict(fit, newdata = original))
      fill <- is.na(v) & !is.na(predicted)
      data[[name]][fill] <- predicted[fill]
    }

    data
  })
}

transform_function <- function(vars, method) {

  force(method)

  choice_function(list(vars = vars), function(data, resolved) {

    for (name in resolved$vars) {

      v <- data[[name]]
      if (!is.numeric(v)) {
        stop("Only numeric variables can be transformed, but `", name, "` is not numeric.")
      }
      lowest <- suppressWarnings(min(v, na.rm = TRUE))

      data[[name]] <- switch(
        method,
        log = {
          if (lowest <= 0) stop("`", name, "` cannot be log-transformed, because it has values of zero or below.")
          log(v)
        },
        log1p = {
          if (lowest <= -1) stop("`", name, "` cannot be transformed with log(1 + x), because it has values of -1 or below.")
          log1p(v)
        },
        sqrt = {
          if (lowest < 0) stop("The square root of `", name, "` cannot be taken, because it has negative values.")
          sqrt(v)
        },
        rank = rank(v, na.last = "keep"))
    }

    data
  })
}


# Internal machinery for `data_choices` in setup() ----

# Checks `data_choices` and returns it as a list of steps (each a named list
# of functions). A list of functions is one step called "data_choices"
check_data_choices <- function(data_choices, reserved) {

  example <- "e.g. `list(none = function(data) data, no_outliers = function(data) data[data$x1 < 3, ])`"

  if (!is.list(data_choices) || is.data.frame(data_choices) || length(data_choices) == 0) {
    stop("`data_choices` must be a named list of functions (", example,
         "), or a named list of such lists (one per step of processing the data).")
  }

  if (all(vapply(data_choices, is.function, logical(1)))) {
    if (is.null(names(data_choices)) || any(names(data_choices) == "") || any(duplicated(names(data_choices)))) {
      stop("`data_choices` must be a list of functions with unique names (", example, ").")
    }
    data_choices <- list(data_choices = data_choices)
  }

  if (is.null(names(data_choices)) || any(names(data_choices) == "") || any(duplicated(names(data_choices)))) {
    stop("The steps in `data_choices` must have unique names, e.g. `list(outliers = list(...), transform = list(...))`.")
  }

  if (any(names(data_choices) %in% reserved)) {
    stop("The steps in `data_choices` cannot be named ", paste0("'", reserved, "'", collapse = ", "),
         ", or like a subset variable.")
  }

  for (step in names(data_choices)) {
    options <- data_choices[[step]]
    if (!is.list(options) || length(options) == 0 || !all(vapply(options, is.function, logical(1))) ||
        is.null(names(options)) || any(names(options) == "") || any(duplicated(names(options)))) {
      stop("Each step in `data_choices` must be a list of functions with unique names (", example,
           "). This is not the case for '", step, "'.")
    }
  }

  data_choices
}

# Combines one option of each step into a single function that processes the
# data of a specification. Note: data_versions() reads `uses` and `labels`
# from the environment of the returned function, so keep these names
compose_data_choices <- function(funs, labels, complete = NULL) {

  # Evaluate the arguments now, so that the returned function does not keep the
  # calling environment (e.g., of setup() with the data) alive
  force(funs)
  force(labels)
  force(complete)

  # Functions get the independent and dependent variable of the specification
  # if they have the arguments `x` and `y` (after the data)
  args <- lapply(funs, function(f) intersect(names(formals(f))[-1], c("x", "y")))
  uses <- c(x = any(vapply(args, function(a) "x" %in% a, logical(1))),
            y = any(vapply(args, function(a) "y" %in% a, logical(1))))

  function(data, x, y) {

    for (i in seq_along(funs)) {

      f <- funs[[i]]
      a <- args[[i]]

      data <- tryCatch(
        if (all(c("x", "y") %in% a)) {
          f(data, x = x, y = y)
        } else if ("x" %in% a) {
          f(data, x = x)
        } else if ("y" %in% a) {
          f(data, y = y)
        } else {
          f(data)
        },
        error = function(e) {
          stop("The data choice '", labels[[i]], "' (", names(labels)[i], ") failed: ",
               conditionMessage(e), call. = FALSE)
        })

      if (!is.data.frame(data)) {
        stop("The data choice '", labels[[i]], "' (", names(labels)[i],
             ") must return a data frame.", call. = FALSE)
      }
    }

    if (!is.null(complete)) {
      data <- data[stats::complete.cases(data[intersect(complete, names(data))]), , drop = FALSE]
    }

    data
  }
}

# Names of the columns with data choices (see `data_choices` in setup()) in
# specifications or results
data_choice_cols <- function(df) {

  if (!"data_function" %in% names(df) || nrow(df) == 0) return(character(0))

  steps <- unique(unlist(lapply(unique(df$data_function), function(f) names(environment(f)$labels))))
  intersect(steps, names(df))
}

# The processed data of each specification. Returns the index of the data
# version of each row of `specs` (`id`), the versions (`data`) and, with
# `trace = TRUE`, for each version the rows of `data` its rows stem from
# (`rows`, NULL if they cannot be traced)
data_versions <- function(specs, data, trace = FALSE) {

  n <- nrow(specs)

  if (!"data_function" %in% names(specs)) {
    return(list(id = rep(1L, n), data = list(data), rows = list(seq_len(nrow(data)))))
  }

  # Distinct functions (i.e., combinations of data choices)
  funs <- list()
  fun_id <- integer(n)
  for (k in seq_len(n)) {
    f <- specs$data_function[[k]]
    if (!is.function(f)) {
      stop("The column `data_function` of the specifications must contain the functions created by setup().")
    }
    hit <- 0L
    for (j in seq_along(funs)) {
      if (identical(funs[[j]], f)) {
        hit <- j
        break
      }
    }
    if (hit == 0L) {
      funs[[length(funs) + 1]] <- f
      hit <- length(funs)
    }
    fun_id[k] <- hit
  }

  # The data only differ between independent or dependent variables if one of
  # the choices uses them
  uses <- lapply(funs, function(f) {
    u <- environment(f)$uses
    if (is.null(u)) c(x = TRUE, y = TRUE) else u
  })
  uses_x <- vapply(uses, function(u) isTRUE(u[["x"]]), logical(1))[fun_id]
  uses_y <- vapply(uses, function(u) isTRUE(u[["y"]]), logical(1))[fun_id]

  key <- paste(fun_id,
               ifelse(uses_x, as.character(specs$x), ""),
               ifelse(uses_y, as.character(specs$y), ""),
               sep = "\r")
  keys <- unique(key)
  first <- match(keys, key)

  versions <- lapply(first, function(k) {
    trace_data_function(specs$data_function[[k]], data,
                        as.character(specs$x[k]), as.character(specs$y[k]), trace = trace)
  })

  list(id = match(key, keys),
       data = lapply(versions, `[[`, "data"),
       rows = lapply(versions, `[[`, "rows"),
       fun_id = fun_id)
}

# Applies the data choices. To find out which rows of the data the processed
# rows stem from, the choices are applied a second time to the data with an
# additional column that numbers the rows. The rows count as traced if this
# column comes back intact and the processed data are otherwise the same
trace_data_function <- function(f, data, x, y, trace = FALSE) {

  processed <- f(data, x, y)

  if (nrow(processed) == 0) {
    labels <- environment(f)$labels
    stop("No rows are left after applying the data choice(s) ",
         paste0("'", labels, "'", collapse = ", "), ".", call. = FALSE)
  }

  if (!trace) return(list(data = processed, rows = NULL))

  id <- ".specr_row"
  while (id %in% names(data)) id <- paste0(id, "_")

  tagged <- data
  tagged[[id]] <- seq_len(nrow(data))
  tagged <- tryCatch(f(tagged, x, y), error = function(e) NULL)

  rows <- NULL
  if (is.data.frame(tagged) && id %in% names(tagged)) {
    origin <- tagged[[id]]
    tagged[[id]] <- NULL
    if (is.numeric(origin) && !anyNA(origin) && !anyDuplicated(origin) &&
        all(origin %in% seq_len(nrow(data))) &&
        isTRUE(all.equal(as.data.frame(tagged), as.data.frame(processed), check.attributes = FALSE))) {
      rows <- as.integer(origin)
    }
  }

  list(data = processed, rows = rows)
}

# Labels of pairs of data choices that result in the same data for all
# specifications (NULL if there are none)
duplicated_data_choices <- function(specs, versions) {

  pair <- paste(specs$x, specs$y, sep = "\r")
  version_of <- tapply(versions$id, list(versions$fun_id, pair), function(v) v[1])
  fun_ids <- as.integer(rownames(version_of))
  label_of <- vapply(fun_ids, function(i) {
    paste(environment(specs$data_function[[match(i, versions$fun_id)]])$labels, collapse = " & ")
  }, character(1))

  for (i in seq_len(nrow(version_of) - 1)) {
    for (j in seq(i + 1, nrow(version_of))) {
      same <- all(vapply(seq_len(ncol(version_of)), function(p) {
        !is.na(version_of[i, p]) && !is.na(version_of[j, p]) &&
          identical(versions$data[[version_of[i, p]]], versions$data[[version_of[j, p]]])
      }, logical(1)))
      if (same) return(c(label_of[i], label_of[j]))
    }
  }

  NULL
}
