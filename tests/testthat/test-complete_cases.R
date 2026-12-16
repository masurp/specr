# The argument `complete_cases` of setup(). Expected values are counted by hand:
# 10 rows; c1 is missing in rows 1-2, c2 in rows 2-4, so that
#   no controls: 10, c1: 8, c2: 7, c1 + c2: 6 rows (missing: 1, 2, 3, 4)
d <- data.frame(x = c(1, 3, 2, 5, 4, 6, 8, 7, 9, 2),
                y = c(2, 1, 4, 3, 6, 5, 8, 9, 7, 1),
                c1 = c(NA, NA, 3, 1, 4, 1, 5, 9, 2, 6),
                c2 = c(2, NA, NA, NA, 8, 1, 8, 2, 8, 4),
                unused = NA,
                g = c(NA, rep(c("a", "b", "b"), 3)))

test_that("by default, setup() warns if specifications use different rows", {
  expect_warning(specs <- setup(data = d, x = "x", y = "y", model = "lm", controls = c("c1", "c2")),
                 "6 to 10 of 10 rows")
  expect_equal(specr(specs)$data$fit_nobs, c(10, 8, 7, 6))
})

test_that("complete_cases = TRUE uses the same rows everywhere", {
  expect_message(specs <- setup(data = d, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                                complete_cases = TRUE),
                 "4 of 10 rows")
  expect_equal(specs$n_removed, 4)
  results <- specr(specs)
  expect_equal(results$data$fit_nobs, rep(6, 4))
  expect_equal(results$data$estimate[1], unname(coef(lm(y ~ x, d[5:10, ]))["x"]))
  expect_output(summary(specs), "6 rows \\( 4 rows with missing values removed")
})

test_that("complete_cases = FALSE keeps the different samples silently", {
  expect_no_warning(specs <- setup(data = d, x = "x", y = "y", model = "lm", controls = c("c1", "c2"),
                                   complete_cases = FALSE))
  expect_equal(specr(specs)$data$fit_nobs, c(10, 8, 7, 6))
})

test_that("there is no warning if all specifications use the same rows", {
  # missing values in the (only) dependent variable, in unused or subset variables
  d2 <- d
  d2$y[1:3] <- NA
  expect_no_warning(setup(data = d2, x = "x", y = "y", model = "lm", subsets = list(g = c("a", "b"))))
  expect_no_warning(setup(data = example_data, x = "x1", y = "y1", model = "lm", controls = "c1"))
})

test_that("different rows are detected even if their number is the same", {
  d2 <- data.frame(x = 1:10, y1 = c(NA, 2:10), y2 = c(1:9, NA))
  expect_warning(setup(data = d2, x = "x", y = c("y1", "y2"), model = "lm"), "\\(9 of 10 rows")
})

test_that("variables within transformations and added terms are considered", {
  expect_message(specs <- setup(data = d, x = "x", y = "log(y)", model = "lm", add_to_formula = "I(c1^2)",
                                complete_cases = TRUE), "2 of 10 rows")
  expect_equal(specs$n_removed, 2)
})

test_that("missing values in subset variables do not remove rows", {
  specs <- suppressMessages(setup(data = d, x = "x", y = "y", model = "lm", controls = "c2",
                                  subsets = list(g = "b"), complete_cases = TRUE))
  expect_equal(specs$n_removed, 3)   # rows 2-4, but not row 1 (g is missing)
})

test_that("invalid input is refused", {
  expect_error(setup(data = d, x = "x", y = "y", model = "lm", complete_cases = "yes"),
               "`complete_cases` must be TRUE, FALSE, or NULL")
  expect_error(setup(data = d, x = "x", y = "y", model = "lm", controls = "unused", complete_cases = TRUE),
               "would remove all rows")
})

test_that("the inference uses the reduced data of the setup", {
  d3 <- example_data
  d3$c1[1:300] <- NA
  specs <- suppressMessages(setup(data = d3, x = "x1", y = "y1", model = "lm", controls = "c1",
                                  complete_cases = TRUE))
  inference <- infer_curve(specr(specs), specs, n_samples = 5)
  expect_equal(inference$n_fast, 2)
  # the full data do not belong to these results
  expect_error(infer_curve(specr(specs), d3, n_samples = 5), "could not be imposed")
})
