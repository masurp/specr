# Progress is signalled via progressr. The updates are counted with a handler of
# our own: one step per specification or bootstrap sample

skip_if_not_installed("progressr")

count_steps <- function(expr) {
  steps <- 0
  total <- NA
  withr::local_options(progressr.enable = TRUE)   # off by default in scripts
  withCallingHandlers(expr, progression = function(cond) {
    if (cond$type == "initiate") total <<- cond$steps
    if (cond$type == "update") steps <<- steps + cond$amount
  })
  c(steps = steps, total = total)
}

test_that("specr() reports one step per specification", {
  expect_equal(count_steps(specr(specs_infer)), c(steps = 16, total = 16))
})

test_that("failed specifications count as done", {
  fails <- function(formula, data) if (grepl("c1", formula)) stop("no") else lm(formula, data = data)
  specs <- setup(data = example_data, x = "x1", y = "y1", model = list(m = fails), controls = "c1")
  expect_equal(count_steps(suppressWarnings(specr(specs)))[["steps"]], 2)
})

test_that("infer_curve() reports one step per sample, without changing the results", {
  set.seed(3)
  a <- infer_curve(results_infer, specs_infer, n_samples = 7)
  set.seed(3)
  steps <- count_steps(b <- infer_curve(results_infer, specs_infer, n_samples = 7))
  expect_equal(steps, c(steps = 7, total = 7))
  expect_identical(a$estimates, b$estimates)
})

test_that("progress is reported from parallel sessions", {
  skip_on_cran()
  old_plan <- future::plan(future::multisession, workers = 2)
  on.exit(future::plan(old_plan), add = TRUE)
  expect_equal(count_steps(specr(specs_simple))[["steps"]], 4)
})

test_that("nothing is printed unless progress bars are switched on", {
  expect_silent(specr(specs_simple))
})
