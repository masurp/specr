# Specifications that fail (see "Specifications that fail" in ?specr). Expected
# values: counted by hand from the specifications, estimates from lm()

# fails whenever c2 is a control variable
lm_fails_c2 <- function(formula, data) {
  if (grepl("c2", formula)) stop("did not converge")
  lm(formula, data = data)
}
specs_fail <- setup(data = example_data, x = "x1", y = "y1",
                    model = list(ols = lm, fragile = lm_fails_c2),
                    controls = c("c1", "c2"))

test_that("a failing model does not affect the other specifications", {
  # 2 models x 4 control sets; "fragile" fails for c2 and c1 + c2
  expect_warning(results <- specr(specs_fail),
                 "2 of 8 specification\\(s\\) could not be fitted.*did not converge \\(fragile: y1 ~ x1 \\+ c2\\)")
  expect_equal(nrow(results$data), 6)
  expect_equal(results$n_specs, 6)
  expect_equal(results$data$controls[results$data$model == "fragile"], c("no covariates", "c1"))
  expect_equal(results$data$estimate[results$data$model == "ols" & results$data$controls == "c1 + c2"],
               unname(coef(lm(y1 ~ x1 + c1 + c2, example_data))["x1"]))
})

test_that("failed specifications are listed with their error", {
  results <- suppressWarnings(specr(specs_fail))
  expect_equal(results$failed$model, c("fragile", "fragile"))
  expect_equal(results$failed$controls, c("c2", "c1 + c2"))
  expect_equal(results$failed$error, rep("did not converge", 2))
  expect_output(print(results), "Dropped specifications \\(see `\\$failed`\\): 2")
  expect_output(summary(results), "Dropped specifications: +2")
})

test_that("nothing is listed or printed if all specifications were fitted", {
  expect_equal(nrow(results_subsets$failed), 0)
  expect_false(any(grepl("Dropped", capture.output(print(results_subsets)))))
  expect_null(attr(specr(as_tibble(specs_simple), data = example_data), "failed"))
})

test_that("failed specifications are an attribute if a tibble was provided", {
  results <- suppressWarnings(specr(as_tibble(specs_fail), data = example_data))
  expect_equal(nrow(results), 6)
  expect_equal(attr(results, "failed")$controls, c("c2", "c1 + c2"))
})

test_that("specr() stops with the first error if all models fail", {
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "no_such_model")
  expect_error(specr(specs), "None of the specifications could be fitted.*no_such_model")
})

test_that("a subset that is too small does not stop the analysis", {
  d <- example_data
  d$tiny <- c("a", rep("b", nrow(d) - 1))
  d$y1[1] <- NA      # no observation is left in subset a
  specs <- setup(data = d, x = "x1", y = "y1", model = "lm", subsets = list(tiny = c("a", "b")))
  expect_warning(results <- specr(specs), "1 of 3 specification\\(s\\) could not be fitted")
  expect_equal(results$data$fit_nobs, c(999, 999))   # "b" and "all"
  expect_equal(as.character(results$failed$tiny), "a")
})

test_that("specifications without the requested term are listed, too", {
  d <- data.frame(x = rep(c("A", "B", "C"), 10), y = sin(1:30))
  specs <- suppressWarnings(setup(data = d, x = "x", y = "y", model = "lm"))
  expect_warning(results <- specr(specs), "Terms in these models: '\\(Intercept\\)', 'xB', 'xC'")
  expect_match(results$failed$error, "no estimate for the requested term")
})

test_that("failures are handled in parallel sessions", {
  skip_on_cran()
  sequential <- suppressWarnings(specr(specs_fail))
  old_plan <- future::plan(future::multisession, workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  parallel <- suppressWarnings(specr(specs_fail))
  expect_equal(parallel$data$estimate, sequential$data$estimate)
  expect_equal(parallel$failed$error, sequential$failed$error)
})

test_that("the curve can be tested without the failed specifications", {
  results <- suppressWarnings(specr(specs_fail))
  set.seed(1)
  expect_equal(infer_curve(results, specs_fail, n_samples = 5)$n_specs, 6)
})
