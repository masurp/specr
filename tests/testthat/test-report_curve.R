# report_curve() and report_choices(). The results are constructed by hand, so
# that all numbers in the text can be calculated on paper:
#   sorted estimates: -1.5, 0.5, 1, 2.5 -> median 0.75, quartiles 0, 1.375
#   significant (p < .05): 2.5 and 1 (positive), -1.5 (negative); 0.5 is not

hand <- specr(setup(data = example_data, x = c("x1", "x2"), y = c("y1", "y2"), model = "lm"))
hand$data$estimate <- c(2.5, 1, 0.5, -1.5)    # x1/y1, x1/y2, x2/y1, x2/y2
hand$data$p.value <- c(.001, .049, .051, .02)

test_that("the fixture has the expected order", {
  expect_equal(paste(hand$data$x, hand$data$y), c("x1 y1", "x1 y2", "x2 y1", "x2 y2"))
})

test_that("the results paragraph contains the right numbers", {
  text <- report_curve(hand)[["results"]]
  expect_match(text, "median estimate across 4 specifications was 0.75", fixed = TRUE)
  expect_match(text, "(interquartile range: 0.00 to 1.38; range: -1.50 to 2.50)", fixed = TRUE)
  expect_match(text, "alpha level of .05, 2 (50.0%) of the estimates were significantly positive, 1 (25.0%) significantly negative, and 1 (25.0%) not significant",
               fixed = TRUE)
  # alpha = .01: only p = .001 remains
  expect_match(report_curve(hand, alpha = .01)[["results"]],
               "level of .01, 1 (25.0%) of the estimates were significantly positive, 0 (0.0%)", fixed = TRUE)
  # relative to 1: only 2.5 and -1.5 are clearly on one side (1 - 1 = 0)
  expect_match(report_curve(hand, null = 1)[["results"]],
               "1 (25.0%) of the estimates were significantly above 1, 1 (25.0%) significantly below 1", fixed = TRUE)
})

test_that("confidence intervals are used without p-values", {
  x <- hand
  x$data$p.value <- NULL
  x$data$conf.low <- c(1, -1, 0.1, -2)
  x$data$conf.high <- c(3, 2, 0.9, -1)
  expect_match(report_curve(x)[["results"]],
               "confidence intervals included 0, 2 (50.0%) of the estimates were significantly positive, 1 (25.0%)",
               fixed = TRUE)
  x$data$conf.low <- NULL
  expect_no_match(report_curve(x)[["results"]], "significant")
  expect_true(all(is.na(report_choices(x)$n_positive)))
})

test_that("the methods paragraph describes the specifications", {
  text <- report_curve(results_infer, labels = c(x1 = "media use", c1 = "age"))[["methods"]]
  # 2 x 2 x 1 x 4
  expect_match(text, "conducted a specification curve analysis")
  expect_match(text, "included 16 specifications", fixed = TRUE)
  expect_match(text, "2 independent variables (media use and x2)", fixed = TRUE)
  expect_match(text, "one type of model (lm)", fixed = TRUE)
  expect_match(text, "4 different sets of control variables (based on age and c2", fixed = TRUE)
  expect_match(text, "based on 1,000 observations", fixed = TRUE)
  expect_no_match(text, "possible combinations|subset|could not")
})

test_that("a setup gives a methods paragraph in future tense", {
  report <- report_curve(specs_subsets)
  expect_named(report, "methods")
  expect_match(report[["methods"]], "will conduct")
  expect_match(report[["methods"]], "4 subsets of the data (all, ", fixed = TRUE)   # all and 3 groups
})

test_that("filtered and failed specifications are described", {
  filtered <- specs_infer
  filtered$specs <- dplyr::filter(filtered$specs, !(x == "x1" & y == "y2"))   # 16 - 4
  expect_match(report_curve(filtered)[["methods"]], "include 12 specifications.*not all 16 possible")

  fails <- function(formula, data) if (grepl("c1", formula)) stop("no") else lm(formula, data = data)
  x <- suppressWarnings(specr(setup(data = example_data, x = "x1", y = c("y1", "y2"),
                                    model = list(m = fails), controls = "c1")))
  text <- report_curve(x)[["methods"]]
  expect_match(text, "included 4 specifications")
  expect_match(text, "2 specifications could not be estimated and were excluded, so that the results are based on 2")
  expect_no_match(text, "possible combinations")
})

test_that("terms that depend on x are not counted as missing combinations", {
  # 2 x 1 x (2 terms each) = 4 specifications, 4 different terms
  specs <- setup(data = example_data, x = c("x1", "x2"), y = "y1", model = "lm",
                 add_to_formula = "c1 + {x}:c1", term = c("{x}", "{x}:c1"))
  text <- report_curve(specs)[["methods"]]
  expect_match(text, "include 4 specifications")
  expect_match(text, "c1 + {x}:c1", fixed = TRUE)
  expect_no_match(text, "possible combinations")
})

test_that("removed rows and effect sizes are mentioned", {
  d <- example_data
  d$c1[1:10] <- NA
  specs <- suppressMessages(setup(data = d, x = "x1", y = "y1", model = "lm", controls = "c1",
                                  complete_cases = TRUE))
  results <- specr(specs)
  expect_match(report_curve(results)[["methods"]], "10 observations with missing values were excluded")
  std <- report_curve(standardize_curve(results, method = "r"))
  expect_match(std[["methods"]], "converted into partial correlations")
  expect_match(std[["results"]], "The median partial correlation")
})

test_that("joint tests are reported as in summary()", {
  # constructed null curves with known p-values: 999 samples, of which 11 have a
  # median as extreme as the observed one -> p = 12/1000; never as many significant
  # estimates or such a Z -> p = 1/1000
  inf <- structure(list(observed = tibble::tibble(x = "x1", estimate = c(1, 1), p.value = c(1e-6, 1e-6)),
                        estimates = matrix(rep(c(1, 0.1), c(11, 988)), 999, 2),
                        p_values = matrix(.5, 999, 2), n_samples = 999L, n_specs = 2L, n_failed = 0L),
                   class = "specr.infer")
  x <- hand
  x$data <- x$data[1:2, ]
  x$data$estimate <- c(1, 1)
  report <- report_curve(x, inf)
  expect_match(report[["results"]], "p = .012 for the median estimate, p = .001 for the number of", fixed = TRUE)
  # z = 4.8916 per specification (p = 1e-6, two-sided), times 2 / sqrt(2) = 6.92
  expect_match(report[["results"]], "Stouffer's Z = 6.92", fixed = TRUE)
  expect_match(report[["methods"]], "999 bootstrap samples.*two-sided")
  expect_match(report_curve(x, inf, direction = "less")[["methods"]], "one-sided tests for a negative effect")
})

test_that("the inference must belong to the results", {
  expect_error(report_curve(results_subsets, inference), "does not belong")
  expect_error(report_curve(results_infer, 1), "result of `infer_curve\\(\\)`")
  expect_error(report_curve(specs_infer, inference), "together with the result")
  expect_no_error(report_curve(results_infer, inference))
  expect_no_error(report_curve(standardize_curve(results_infer, specs_infer), inference))
})

test_that("invalid input is refused", {
  expect_error(report_curve(1), "must be the result of")
  expect_error(report_choices(1), "must be the result of")
  expect_error(report_curve(hand, labels = "a"), "named character vector")
  empty <- hand
  empty$data <- empty$data[0, ]
  expect_error(report_curve(empty), "no specifications")
})

test_that("the report is printed as wrapped text", {
  out <- capture.output(print(report_curve(hand), width = 60))
  expect_true(all(c("Methods", "Results") %in% out))
  expect_true(all(nchar(out) < 60))
})

test_that("report_choices() counts and summarizes each option", {
  tab <- report_choices(hand, labels = c(x1 = "Media use", x = "Predictor"))
  # options: 2 x + 2 y + 1 model + 1 control + 1 subset
  expect_equal(nrow(tab), 7)
  expect_equal(tab$choice[1:3], c("Predictor", "Predictor", "Dependent variable"))
  expect_equal(tab$option[1:4], c("Media use", "x2", "y1", "y2"))
  expect_equal(tab$n_specs, c(2, 2, 2, 2, 4, 4, 4))
  # x1: 2.5, 1 | x2: 0.5, -1.5 | y1: 2.5, 0.5 | y2: 1, -1.5
  expect_equal(tab$median[1:4], c(1.75, -0.5, 1.5, -0.25))
  expect_equal(tab$min[1:4], c(1, -1.5, 0.5, -1.5))
  expect_equal(tab$max[1:4], c(2.5, 0.5, 2.5, 1))
  expect_equal(tab$n_positive[1:4], c(2, 0, 1, 1))
  expect_equal(tab$n_negative[1:4], c(0, 1, 0, 1))
})

test_that("report_choices() works before the analysis and with several terms", {
  expect_named(report_choices(specs_infer), c("choice", "option", "n_specs"))
  specs <- setup(data = example_data, x = "group1", y = "y1", model = "lm",
                 term = c("group1old", "group1young"))
  tab <- report_choices(specs)
  expect_equal(tab$option[tab$choice == "Term"], c("group1old", "group1young"))
})
