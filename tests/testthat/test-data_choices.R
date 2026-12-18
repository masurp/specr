# The argument `data_choices` of setup() and the ready-made choices
# outlier_choices(), impute_choices() and transform_choices().

# Applies one option of a ready-made step to a data frame
apply_choice <- function(choices, option, data, ...) choices[[option]](data, ...)


# outlier_choices() ----

# Hand calculation for v = 1, 2, 3, 4, 5, 50:
#   mean = 65 / 6 = 10.83, SD = sqrt(1850.83 / 5) = 19.24
#     -> 2 SD: upper limit 49.31 (50 is an outlier); 2.5 SD: 58.93 (it is not)
#   median = 3.5, MAD = 1.4826 * 1.5 = 2.2239 -> 3 MAD: upper limit 10.1717
#   quartiles (type 7) = 2.25 and 4.75, IQR = 2.5 -> 1.5 IQR: upper limit 8.5
out <- data.frame(v = c(1, 2, 3, 4, 5, 50), w = c(1, 2, 3, 4, 5, 6))

test_that("outlier_choices() labels its options and includes 'none' by default", {
  expect_equal(names(outlier_choices(sd = c(2.5, 3), mad = 3, iqr = 1.5)),
               c("none", "2.5 SD", "3 SD", "3 MAD", "1.5 IQR"))
  expect_equal(names(outlier_choices(mad = 3, none = FALSE)), "3 MAD")
  expect_equal(names(outlier_choices(sd = 2, action = "winsorize")), c("none", "2 SD (winsorized)"))
  expect_equal(apply_choice(outlier_choices(sd = 2), "none", out), out)
})

test_that("outliers are excluded according to the SD, MAD and IQR rules", {
  sd_rule <- outlier_choices(sd = c(2, 2.5), vars = "v")
  expect_equal(apply_choice(sd_rule, "2 SD", out)$v, 1:5)
  expect_equal(apply_choice(sd_rule, "2.5 SD", out)$v, c(1:5, 50))
  expect_equal(apply_choice(outlier_choices(mad = 3, vars = "v"), "3 MAD", out)$v, 1:5)
  expect_equal(apply_choice(outlier_choices(iqr = 1.5, vars = "v"), "1.5 IQR", out)$v, 1:5)
  # only the named variables are checked
  expect_equal(nrow(apply_choice(outlier_choices(mad = 3, vars = "w"), "3 MAD", out)), 6)
})

test_that("winsorizing sets outliers to the threshold and keeps all rows", {
  expect_equal(apply_choice(outlier_choices(iqr = 1.5, vars = "v", action = "winsorize"),
                            "1.5 IQR (winsorized)", out)$v,
               c(1, 2, 3, 4, 5, 8.5))
  expect_equal(apply_choice(outlier_choices(mad = 3, vars = "v", action = "winsorize"),
                            "3 MAD (winsorized)", out)$v,
               c(1, 2, 3, 4, 5, 10.1717), tolerance = 1e-5)
})

test_that("values exactly at the threshold are kept", {
  # -1, 0, 1 has mean 0 and SD 1, so -1 and 1 are exactly 1 SD away
  d <- data.frame(v = c(-1, 0, 1))
  expect_equal(nrow(apply_choice(outlier_choices(sd = 1, vars = "v"), "1 SD", d)), 3)
  expect_equal(apply_choice(outlier_choices(sd = 0.99, vars = "v"), "0.99 SD", d)$v, 0)
})

test_that("missing values and variables with two values are not outliers", {
  d <- data.frame(v = c(1, 2, 3, 4, 5, 50, NA), id = 1:7)
  kept <- apply_choice(outlier_choices(mad = 3, vars = "v"), "3 MAD", d)
  expect_equal(kept$v, c(1:5, NA))
  # (the row with the missing value is kept as it is)
  expect_equal(kept$id, c(1:5, 7))
  # a dummy with a single 1 among nine 0s: the 1 would be 2.85 SD from the mean
  dummy <- data.frame(v = c(rep(0, 9), 1))
  expect_equal(nrow(apply_choice(outlier_choices(sd = 2, vars = "v"), "2 SD", dummy)), 10)
})

test_that("the placeholders refer to the variables of the specification", {
  rule <- outlier_choices(mad = 3)
  expect_equal(nrow(rule[["3 MAD"]](out, x = "w", y = "v")), 5)
  expect_equal(nrow(rule[["3 MAD"]](out, x = "w", y = "w")), 6)
  # without placeholders, the choice does not depend on the specification
  expect_equal(names(formals(outlier_choices(mad = 3, vars = "v")[["3 MAD"]])), "data")
  expect_equal(names(formals(outlier_choices(mad = 3, vars = "{y}")[["3 MAD"]])), c("data", "y"))
})

test_that("outlier_choices() fails informatively", {
  expect_error(outlier_choices(), "at least one threshold")
  expect_error(outlier_choices(sd = -1), "positive thresholds")
  expect_error(outlier_choices(sd = c(2, 2)), "unique")
  expect_error(outlier_choices(sd = 2, vars = character(0)), "`vars` must be a character vector")
  # median and MAD of 1, 1, 1, 1, 2, 9 are 1 and 0
  expect_error(apply_choice(outlier_choices(mad = 3, vars = "v"), "3 MAD", data.frame(v = c(1, 1, 1, 1, 2, 9))),
               "median absolute deviation is zero")
  expect_error(apply_choice(outlier_choices(sd = 3, vars = "g"), "3 SD", data.frame(g = letters[1:4])),
               "`g` is not numeric")
  expect_error(apply_choice(outlier_choices(sd = 3, vars = "nope"), "3 SD", out), "nope are not in the data")
})


# impute_choices() ----

test_that("mean and median imputation fill in a single value", {
  # 1, 3, 8 have a mean of 4 and a median of 3
  d <- data.frame(v = c(1, NA, 3, 8), w = c(NA, 1, 1, 1))
  choices <- impute_choices("v", c("none", "mean", "median"))
  expect_equal(names(choices), c("none", "mean", "median"))
  expect_equal(apply_choice(choices, "none", d), d)
  expect_equal(apply_choice(choices, "mean", d)$v, c(1, 4, 3, 8))
  expect_equal(apply_choice(choices, "median", d)$v, c(1, 3, 3, 8))
  # other variables are left as they are
  expect_equal(apply_choice(choices, "mean", d)$w, c(NA, 1, 1, 1))
})

test_that("regression imputation predicts from the other variables", {
  # Regression of c = 1, 3, 3, 5 on x = 1, 2, 4, 5 (rows 1, 2, 4, 5): both means
  # are 3, Sxy = 8, Sxx = 10, so c = 0.6 + 0.8 * x and the prediction for x = 3
  # is 3. In row 6, the predictor is missing as well, so nothing can be predicted.
  # The dependent variable is not used (with y as predictor, the value would differ)
  d <- data.frame(x = c(1, 2, 3, 4, 5, NA), c = c(1, 3, NA, 3, 5, NA), y = c(5, 3, 9, 1, 7, 2))
  imputed <- impute_choices("c", "regression")[["regression"]](d, x = "x")
  expect_equal(imputed$c, c(1, 3, 3, 3, 5, NA))
  expect_equal(imputed$x, d$x)
  expect_equal(impute_choices("c", "regression", predictors = "x")[["regression"]](d)$c[3], 3)
  # other variables in `vars` are predictors, too: c2 = 10 - c exactly, so c = 10 - c2 = 4
  d2 <- data.frame(c = c(1, 3, NA, 3, 5), c2 = c(9, 7, 6, 7, 5))
  expect_equal(impute_choices(c("c", "c2"), "regression", predictors = NULL)[["regression"]](d2)$c[3], 4)
  expect_error(impute_choices("c", "regression", predictors = NULL)[["regression"]](d),
               "requires at least one other variable")
})

test_that("impute_choices() fails informatively", {
  expect_error(impute_choices(methods = "mean"), "name the variables")
  expect_error(impute_choices("v"), "`methods` must name")
  expect_error(impute_choices("v", "knn"), "`methods` must name")
  expect_error(apply_choice(impute_choices("g", "mean"), "mean", data.frame(g = c("a", NA))), "`g` is not numeric")
  expect_error(apply_choice(impute_choices("v", "mean"), "mean", data.frame(v = c(NA_real_, NA))),
               "all of its values are missing")
})


# transform_choices() ----

test_that("variables are transformed and keep their names", {
  d <- data.frame(v = c(1, exp(1), NA), w = c(4, 9, 0), r = c(10, 30, 20))
  expect_equal(apply_choice(transform_choices("v", "log"), "log", d)$v, c(0, 1, NA))
  expect_equal(apply_choice(transform_choices("w", "sqrt"), "sqrt", d)$w, c(2, 3, 0))
  expect_equal(apply_choice(transform_choices("w", "log1p"), "log1p", d)$w, log(c(5, 10, 1)))
  expect_equal(apply_choice(transform_choices("r", "rank"), "rank", d)$r, c(1, 3, 2))
  # ties get the average rank, missing values stay missing
  expect_equal(apply_choice(transform_choices("r", "rank"), "rank", data.frame(r = c(10, 30, 20, 20, NA)))$r,
               c(1, 4, 2.5, 2.5, NA))
  expect_equal(apply_choice(transform_choices("v", c("none", "log")), "none", d), d)
  # only the named variable changes
  expect_equal(apply_choice(transform_choices("v", "log"), "log", d)[c("w", "r")], d[c("w", "r")])
  expect_equal(transform_choices("{x}", "sqrt")[["sqrt"]](d, x = "w")$w, c(2, 3, 0))
})

test_that("transform_choices() refuses values outside the domain", {
  d <- data.frame(zero = c(0, 1), negative = c(-1, 1))
  expect_error(apply_choice(transform_choices("zero", "log"), "log", d), "values of zero or below")
  expect_error(apply_choice(transform_choices("negative", "sqrt"), "sqrt", d), "negative values")
  expect_error(apply_choice(transform_choices("negative", "log1p"), "log1p", d), "-1 or below")
  expect_error(transform_choices("v", "square"), "`methods` must name")
  expect_error(transform_choices(methods = "log"), "name the variables")
})


# setup() and specr() with data choices ----

low <- function(data) data[data$x1 < 0.5, ]

specs_data <- setup(data = example_data,
                    x = c("x1", "x2"),
                    y = "y1",
                    model = "lm",
                    controls = "c1",
                    data_choices = list(all = function(data) data, low = low))
results_data <- specr(specs_data)

test_that("each option of the data choices is combined with all other choices", {
  # 2 x * 1 y * 2 control sets * 2 data choices
  expect_equal(nrow(specs_data$specs), 8)
  expect_equal(as.data.frame(table(specs_data$specs$data_choices))$Freq, c(4, 4))
  expect_type(specs_data$specs$data_choices, "character")
  expect_equal(specs_data$data_choices, "data_choices")
  # the data themselves are stored unprocessed
  expect_equal(specs_data$data, example_data)
})

test_that("several steps are crossed and get a column each", {
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm",
                 data_choices = list(outliers = outlier_choices(sd = c(2, 3)),
                                     sample = list(all = function(data) data, low = low)))
  # 3 options for outliers * 2 samples
  expect_equal(nrow(specs$specs), 6)
  expect_equal(nrow(unique(specs$specs[c("outliers", "sample")])), 6)
  expect_equal(specs$data_choices, c("outliers", "sample"))
  expect_false("data_choices" %in% names(specs$specs))
})

test_that("each specification is fitted to its version of the data", {
  # reference: lm() on the data processed by hand
  est <- function(option, x, controls) {
    results_data$data$estimate[results_data$data$data_choices == option & results_data$data$x == x &
                                 results_data$data$controls == controls]
  }
  processed <- example_data[example_data$x1 < 0.5, ]
  expect_equal(est("low", "x1", "no covariates"), unname(coef(lm(y1 ~ x1, processed))["x1"]))
  expect_equal(est("low", "x2", "c1"), unname(coef(lm(y1 ~ x2 + c1, processed))["x2"]))
  expect_equal(est("all", "x2", "c1"), unname(coef(lm(y1 ~ x2 + c1, example_data))["x2"]))
  expect_equal(unique(results_data$data$fit_nobs[results_data$data$data_choices == "low"]),
               sum(example_data$x1 < 0.5))
})

test_that("steps are applied in the order given", {
  # keep x <= 4 (4 rows), then multiply x by 10. In the other order, no row would be left
  d <- data.frame(x = c(1, 2, 3, 4, 5, 6), y = c(2, 1, 4, 3, 6, 5))
  specs <- setup(data = d, x = "x", y = "y", model = "lm",
                 data_choices = list(first = list(small = function(data) data[data$x <= 4, ]),
                                     second = list(times10 = function(data) transform(data, x = x * 10))))
  results <- specr(specs)
  expect_equal(results$data$fit_nobs, 4)
  # slope of y = 2, 1, 4, 3 on x = 10, 20, 30, 40: Sxy / Sxx = 30 / 500
  expect_equal(results$data$estimate, 0.06)
  expect_error(
    setup(data = d, x = "x", y = "y", model = "lm",
          data_choices = list(first = list(times10 = function(data) transform(data, x = x * 10)),
                              second = list(small = function(data) data[data$x <= 4, ]))),
    "No rows are left after applying the data choice\\(s\\) 'times10', 'small'")
})

test_that("functions with the arguments x and y get the variables of the specification", {
  positive <- function(data, y) data[data[[y]] > 0, ]
  specs <- setup(data = example_data, x = "x1", y = c("y1", "y2"), model = "lm",
                 data_choices = list(positive = positive))
  results <- specr(specs)
  expect_equal(results$data$fit_nobs[results$data$y == "y1"], sum(example_data$y1 > 0))
  expect_equal(results$data$fit_nobs[results$data$y == "y2"], sum(example_data$y2 > 0))

  seen <- character(0)
  both <- function(data, x, y) {
    seen <<- c(seen, paste(x, y))
    data
  }
  setup(data = example_data, x = c("x1", "x2"), y = "y1", model = "lm", data_choices = list(both = both))
  expect_setequal(seen, c("x1 y1", "x2 y1"))
})

test_that("the data are processed before they are subsetted", {
  # Rule: keep y > mean(y) - 3. In all rows, the mean is 4.5 (keeps 2, ..., 8);
  # within subset a alone, it would be 2.5 (and keep all of its rows)
  d <- data.frame(x = c(1, 3, 2, 4, 2, 1, 4, 3), y = 1:8, g = rep(c("a", "b"), each = 4))
  specs <- setup(data = d, x = "x", y = "y", model = "lm", subsets = list(g = c("a", "b")),
                 data_choices = list(rule = function(data) data[data$y > mean(data$y) - 3, ]))
  results <- specr(specs)
  expect_equal(results$data$fit_nobs[match(c("a", "b", "all"), results$data$subsets)], c(3, 4, 7))
})

test_that("ready-made choices can be used and combined with custom functions", {
  # y1 without outliers in x and y; a custom function is added to the step
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm",
                 data_choices = c(outlier_choices(sd = 2), list(low = low)))
  results <- specr(specs)
  expect_equal(results$data$data_choices, c("none", "2 SD", "low"))
  inside <- abs(scale(example_data$x1)[, 1]) <= 2 & abs(scale(example_data$y1)[, 1]) <= 2
  expect_equal(results$data$fit_nobs, c(nrow(example_data), sum(inside), sum(example_data$x1 < 0.5)))
  expect_equal(results$data$estimate[2], unname(coef(lm(y1 ~ x1, example_data[inside, ]))["x1"]))
})

test_that("specr() gives the same results for a filtered tibble of specifications", {
  filtered <- specs_data$specs[specs_data$specs$x == "x2", ]
  results <- specr(filtered, data = example_data)
  reference <- results_data$data[results_data$data$x == "x2", ]
  expect_equal(results$estimate, reference$estimate)
  expect_equal(results$fit_nobs, reference$fit_nobs)
  expect_equal(results$data_choices, reference$data_choices)
})

test_that("specifications that fail keep their data choice", {
  bad <- function(formula, data) if (nrow(data) < 1000) stop("too few rows") else lm(formula, data)
  specs <- setup(data = example_data, x = "x1", y = "y1", model = list(bad = bad),
                 data_choices = list(all = function(data) data, low = low))
  expect_warning(results <- specr(specs), "1 of 2 specification")
  expect_equal(results$failed$data_choices, "low")
  expect_false(any(c("data_function", ".data_id") %in% names(results$failed)))
  expect_false(".data_id" %in% names(results$data))

  # If the first specification fails, the remaining one keeps its own version of
  # the data (reference: the model fitted to z-standardized variables)
  bad_all <- function(formula, data) if (nrow(data) == 1000) stop("too many rows") else lm(formula, data)
  specs <- setup(data = example_data, x = "x1", y = "y1", model = list(bad = bad_all),
                 data_choices = list(all = function(data) data, low = low))
  expect_warning(results <- specr(specs), "1 of 2 specification")
  expect_equal(results$data$data_choices, "low")
  expect_equal(standardize_curve(results, example_data, method = "beta")$data$estimate,
               unname(coef(lm(scale(y1) ~ scale(x1), example_data[example_data$x1 < 0.5, ]))[2]))
})

test_that("results are the same in parallel", {
  skip_on_cran()
  future::plan(future::multisession, workers = 2)
  withr::defer(future::plan(future::sequential))
  parallel <- specr(specs_data)
  expect_equal(parallel$data$estimate, results_data$data$estimate)
  expect_equal(parallel$data$fit_nobs, results_data$data$fit_nobs)
})


# Missing values ----

# c1 is missing in rows 1-2, c2 in rows 2-4 (as in test-complete_cases.R)
d_na <- data.frame(x = c(1, 3, 2, 5, 4, 6, 8, 7, 9, 2),
                   y = c(2, 1, 4, 3, 6, 5, 8, 9, 7, 1),
                   c1 = c(NA, NA, 3, 1, 4, 1, 5, 9, 2, 6),
                   c2 = c(2, NA, NA, NA, 8, 1, 8, 2, 8, 4))

test_that("complete_cases = TRUE removes rows within each version of the data", {
  # not imputed: rows 1-4 are incomplete (6 rows left); c1 imputed: rows 2-4 (7 rows left)
  expect_message(specs <- setup(data = d_na, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                                complete_cases = TRUE,
                                data_choices = impute_choices("c1", c("none", "mean"))),
                 "3 to 4 rows")
  expect_equal(specs$n_removed, 4)
  results <- specr(specs)
  expect_equal(unique(results$data$fit_nobs[results$data$data_choices == "none"]), 6)
  expect_equal(unique(results$data$fit_nobs[results$data$data_choices == "mean"]), 7)
  expect_output(summary(specs), "up to 4 rows with missing values removed within each version")
})

test_that("setup() warns about unequal samples within a version of the data", {
  expect_warning(specs <- setup(data = d_na, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                                data_choices = impute_choices("c1", c("none", "mean"))),
                 "even within the same version of the data")
  # none: 10, 8, 7, 6 rows (see test-complete_cases.R); c1 imputed: 10, 10, 7, 7
  results <- specr(specs)
  expect_equal(results$data$fit_nobs[results$data$data_choices == "none"], c(10, 8, 7, 6))
  expect_equal(results$data$fit_nobs[results$data$data_choices == "mean"], c(10, 10, 7, 7))

  # no warning if all specifications of a version lose the same rows (here: row 1,
  # in which the dependent variable is missing)
  d_y <- d_na
  d_y$y[1] <- NA
  expect_no_warning(setup(data = d_y, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                          data_choices = impute_choices(c("c1", "c2"), "median")))

  # no warning if nothing is missing after imputing both controls
  expect_no_warning(setup(data = d_na, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                          data_choices = impute_choices(c("c1", "c2"), "median")))
  expect_no_warning(setup(data = d_na, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                          complete_cases = FALSE, data_choices = impute_choices("c1", c("none", "mean"))))
})


# Checks of the argument ----

test_that("setup() checks `data_choices`", {
  s <- function(...) setup(data = example_data, x = "x1", y = "y1", model = "lm", ...)
  expect_error(s(data_choices = low), "must be a named list of functions")
  expect_error(s(data_choices = list(low)), "must be a list of functions with unique names")
  expect_error(s(data_choices = list(a = low, a = low)), "must be a list of functions with unique names")
  expect_error(s(data_choices = list(list(a = low))), "steps in `data_choices` must have unique names")
  expect_error(s(data_choices = list(step = list(low))), "not the case for 'step'")
  expect_error(s(data_choices = list(step = list(a = low, b = "low"))), "not the case for 'step'")
  expect_error(s(data_choices = list()), "must be a named list of functions")
  expect_error(s(data_choices = list(controls = list(a = low))), "cannot be named")
  expect_error(s(data_choices = list(group1 = list(a = low)), subsets = list(group1 = "old")),
               "cannot be named")
  expect_error(s(data_choices = list(vec = function(data) data$x1)),
               "The data choice 'vec' \\(data_choices\\) must return a data frame")
  expect_error(s(data_choices = list(broken = function(data) stop("oops"))),
               "The data choice 'broken' \\(data_choices\\) failed: oops")
  expect_error(s(data_choices = list(empty = function(data) data[0, ])), "No rows are left")
})

test_that("setup() warns about data choices that result in identical data", {
  expect_warning(setup(data = example_data, x = "x1", y = "y1", model = "lm",
                       data_choices = list(all = function(data) data, same = function(data) data, low = low)),
                 "identical data \\(e.g., 'all' and 'same'\\)")
  expect_no_warning(setup(data = example_data, x = "x1", y = "y1", model = "lm",
                          data_choices = list(all = function(data) data, low = low)))
})

test_that("without data choices, specifications and results have no additional columns", {
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm", controls = "c1")
  expect_equal(names(specs$specs), c("x", "y", "model", "controls", "subsets", "formula", "model_function"))
  expect_false("data_choices" %in% names(specs))
  expect_false("data_choices" %in% names(specr(specs)))
  expect_false(any(c("data_function", "data_choices", ".data_id") %in% names(specr(specs)$data)))
})


# Inference ----

test_that("infer_curve() refits each specification on its version of the data", {
  set.seed(21)
  inf <- infer_curve(results_data, specs_data, n_samples = 20)
  # the fast route is only used if it reproduces the observed estimates
  expect_equal(inf$n_fast, 8)
  expect_equal(inf$n_failed, 0)
  expect_true("data_choices" %in% names(inf$observed))
  expect_equal(nrow(summary(inf, group = "data_choices")), 6)

  # the general route gives the same curves under the null
  set.seed(21)
  slow <- infer_curve(results_data, specs_data, n_samples = 20, fast = FALSE)
  expect_equal(slow$n_fast, 0)
  expect_equal(slow$estimates, inf$estimates, tolerance = 1e-8)
  expect_equal(slow$p_values, inf$p_values, tolerance = 1e-8)
})

test_that("a data choice that selects rows is resampled like a subset", {
  # reference: the same rows selected with `subsets`
  specs_choice <- setup(data = example_data, x = c("x1", "x2"), y = "y1", model = "lm", controls = "c1",
                        data_choices = list(female = function(data) data[data$group2 == "female", ]))
  specs_subset <- setup(data = example_data, x = c("x1", "x2"), y = "y1", model = "lm", controls = "c1",
                        subsets = list(group2 = "female"))
  results_subset <- specr(specs_subset)
  results_subset$data <- results_subset$data[results_subset$data$subsets == "female", ]

  for (fast in c(TRUE, FALSE)) {
    set.seed(22)
    choice <- infer_curve(specr(specs_choice), specs_choice, n_samples = 15, fast = fast)
    set.seed(22)
    subset <- infer_curve(results_subset, specs_subset, n_samples = 15, fast = fast)
    expect_equal(choice$estimates, subset$estimates, tolerance = 1e-8)
    expect_equal(choice$p_values, subset$p_values, tolerance = 1e-8)
  }
})

test_that("a data choice that changes values is resampled like changed data", {
  # reference: the analysis of the data transformed beforehand
  halve <- function(data) transform(data, x1 = x1 / 2 + c1)
  specs_choice <- setup(data = example_data, x = "x1", y = "y1", model = "lm", controls = "c1",
                        data_choices = list(halved = halve))
  specs_before <- setup(data = halve(example_data), x = "x1", y = "y1", model = "lm", controls = "c1")
  set.seed(23)
  choice <- infer_curve(specr(specs_choice), specs_choice, n_samples = 15)
  set.seed(23)
  before <- infer_curve(specr(specs_before), specs_before, n_samples = 15)
  expect_equal(choice$estimates, before$estimates, tolerance = 1e-8)
})

test_that("rows are traced if a data choice reorders them", {
  # reference: the same rows in their original order
  specs_sorted <- setup(data = example_data, x = "x1", y = "y1", model = "lm", controls = "c1",
                        data_choices = list(sorted = function(data) data[order(data$y1, decreasing = TRUE), ]))
  specs_plain <- setup(data = example_data, x = "x1", y = "y1", model = "lm", controls = "c1")
  for (fast in c(TRUE, FALSE)) {
    set.seed(24)
    sorted <- infer_curve(specr(specs_sorted), specs_sorted, n_samples = 15, fast = fast)
    set.seed(24)
    plain <- infer_curve(specr(specs_plain), specs_plain, n_samples = 15, fast = fast)
    expect_equal(sorted$estimates, plain$estimates, tolerance = 1e-8)
  }
})

test_that("infer_curve() refuses data choices whose rows cannot be traced", {
  doubled <- function(data) rbind(data, data)
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm", data_choices = list(doubled = doubled))
  expect_error(infer_curve(specr(specs), specs, n_samples = 5), "could not determine which rows")

  # a function that changes with the additional column of row numbers
  all_numeric <- function(data) {
    numeric <- vapply(data, is.numeric, logical(1))
    data[numeric] <- lapply(data[numeric], function(v) v * 2)
    data
  }
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm", data_choices = list(all = all_numeric))
  expect_error(infer_curve(specr(specs), specs, n_samples = 5), "could not determine which rows")

  # ... or whose result depends on it, although the row numbers come back intact
  by_columns <- function(data) {
    data$x1 <- data$x1 * ncol(data)
    data
  }
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm", data_choices = list(cols = by_columns))
  expect_error(infer_curve(specr(specs), specs, n_samples = 5), "could not determine which rows")
})

test_that("the tests are calibrated with data choices when there is no effect", {
  skip_on_cran()
  set.seed(25)
  p <- vapply(seq_len(100), function(r) {
    n <- 200
    c1 <- rnorm(n); c2 <- rnorm(n)
    # c1 is related to x but not to y, c2 to y but not to x (as in test-infer_curve.R),
    # so that no specification has an effect. Heavy tails, so that the outlier
    # rules remove rows
    x1 <- 0.5 * c1 + rnorm(n)
    d <- data.frame(x1, c1, c2, y1 = 0.5 * c2 + rt(n, df = 3))
    d$c1[sample(n, 20)] <- NA
    specs_null <- suppressWarnings(
      setup(data = d, x = "x1", y = "y1", model = "lm", controls = c("c1", "c2"), fun2 = NULL,
            data_choices = list(outliers = outlier_choices(sd = 2.5, mad = 3),
                                missing = impute_choices("c1", c("none", "regression")))))
    s <- summary(infer_curve(specr(specs_null), specs_null, n_samples = 100))
    s$p.value[s$statistic == "median"]
  }, numeric(1))
  expect_lt(mean(p < .05), .12)
  expect_gt(mean(p < .5), .3)
  expect_lt(mean(p < .5), .7)
})


# Standardized estimates ----

test_that("standardize_curve() uses the standard deviations of the processed data", {
  std <- standardize_curve(results_data, specs_data, method = "beta")$data
  processed <- example_data[example_data$x1 < 0.5, ]
  # reference: the model fitted to z-standardized variables
  expect_equal(std$estimate[std$data_choices == "low" & std$x == "x1" & std$controls == "no covariates"],
               unname(coef(lm(scale(y1) ~ scale(x1), processed))[2]))
  expect_equal(std$estimate[std$data_choices == "all" & std$x == "x1" & std$controls == "no covariates"],
               unname(coef(lm(scale(y1) ~ scale(x1), example_data))[2]))
})


# Summaries, plots and reports ----

test_that("data choices are shown as analytical choices", {
  expect_output(summary(specs_data), "Data choices: +all, low")
  expect_output(summary(specs_data), "x1 +y1 +lm +no covariates +all +all")
  expect_no_error(capture.output(summary(results_data)))
  expect_false(any(grepl("data_function", capture.output(summary(results_data)))))

  # an additional panel in the plot of choices
  expect_true("data_choices" %in% levels(plot(results_data, type = "choices")$data$key))
  expect_s3_class(plot(results_data), "ggplot")
  expect_s3_class(plot(specs_data), "ggplot")

  # the data are the first fork of the garden of forking paths: 2 nodes after the raw data
  paths <- forking_paths(specs_data$specs)
  expect_equal(paths$choices[1], "data_choices")
  expect_equal(sum(paths$nodes$level == "data_choices"), 2)
  expect_equal(unname(paths$titles["data_choices"]), "Data")
})

test_that("data choices are part of the variance decomposition", {
  expect_output(p <- suppressMessages(plot(results_data, type = "variance")), "data_choices")
  expect_true("data_choices" %in% p$data$grp)
})

test_that("data choices are reported", {
  choices <- report_choices(results_data)
  expect_equal(choices$option[choices$choice == "Data"], c("all", "low"))
  expect_equal(choices$n_specs[choices$choice == "Data"], c(4, 4))
  expect_match(report_curve(results_data)[["methods"]],
               "2 ways of processing the data: \\(all and low\\)", fixed = FALSE)

  payload <- curve_payload(results_data$data, choices = c("x", "data_choices"))
  expect_equal(unlist(lapply(payload$groups, function(g) as.character(g$key))), c("x", "data_choices"))
})
