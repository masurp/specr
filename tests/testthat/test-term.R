# The argument `term` of setup(). Reference: coef(lm())

b <- function(formula, term) unname(coef(lm(formula, example_data))[term])

test_that("interactions can be extracted for several independent variables", {
  specs <- setup(data = example_data, x = c("x1", "x2"), y = "y1", model = "lm",
                 add_to_formula = "c1 + {x}:c1", term = "{x}:c1")
  expect_equal(specs$specs$term, c("x1:c1", "x2:c1"))
  results <- specr(specs)
  expect_equal(results$data$estimate,
               c(b(y1 ~ x1 * c1, "x1:c1"), b(y1 ~ x2 * c1, "x2:c1")))
  expect_equal(results$data$term, c("x1:c1", "x2:c1"))
})

test_that("placeholders are replaced by the variables of each specification", {
  specs <- setup(data = example_data, x = c("x1", "x2"), y = c("y1", "y2"), model = "lm",
                 add_to_formula = "I({x}^2)", term = "{y}_{x}")
  expect_equal(specs$specs$term, c("y1_x1", "y2_x1", "y1_x2", "y2_x2"))
  expect_equal(as.character(specs$specs$formula[2]), "y2 ~ x1 + 1 + I(x1^2)")
})

test_that("contrasts of a factor are separate specifications", {
  # no warning about x not being numeric, as the terms are given
  expect_no_warning(
    specs <- setup(data = example_data, x = "group1", y = c("y1", "y2"), model = "lm",
                   term = c("group1old", "group1young")))
  # 2 dependent variables x 2 contrasts
  results <- specr(specs)
  expect_equal(nrow(results$data), 4)
  expect_equal(results$data$estimate,
               c(b(y1 ~ group1, "group1old"), b(y1 ~ group1, "group1young"),
                 b(y2 ~ group1, "group1old"), b(y2 ~ group1, "group1young")))
})

test_that("the default is unchanged and adds no column", {
  expect_false("term" %in% names(specs_simple$specs))
  expect_equal(results_subsets$data$term, results_subsets$data$x)
})

test_that("unknown terms are reported with the available ones", {
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm", term = c("x1", "typo"))
  expect_warning(results <- specr(specs), "1 of 2 .*requested `term` \\(e.g., 'typo'\\).*'\\(Intercept\\)', 'x1'")
  expect_equal(results$data$term, "x1")
  expect_equal(results$failed$term, "typo")
})

test_that("invalid terms are refused", {
  f <- function(term) setup(data = example_data, x = "x1", y = "y1", model = "lm", term = term)
  expect_error(f(1), "`term` must be a character vector")
  expect_error(f(c("x1", "x1")), "`term` must be a character vector")
  expect_error(f(NA_character_), "`term` must be a character vector")
  expect_error(f(character(0)), "`term` must be a character vector")
})

test_that("several terms are shown as a choice, a single one per variable is not", {
  specs <- setup(data = example_data, x = "group1", y = "y1", model = "lm",
                 term = c("group1old", "group1young"))
  results <- specr(specs)
  expect_true("term" %in% levels(plot(results, type = "choices")$data$key))
  expect_false("term" %in% levels(plot(results, type = "choices", choices = "x")$data$key))
  expect_equal(summary(results, type = "curve", group = "term")$term, c("group1old", "group1young"))
  # x and term are then two levels of the tree
  expect_true("term" %in% plot(specs)$data$level)

  single <- setup(data = example_data, x = c("x1", "x2"), y = "y1", model = "lm",
                  add_to_formula = "c1 + {x}:c1", term = "{x}:c1")
  expect_false("term" %in% levels(plot(specr(single), type = "choices")$data$key))
  expect_false("term" %in% plot(single)$data$level)

  # interactive page
  page <- explore_curve(results, file = withr::local_tempfile(fileext = ".html"), open = FALSE)
  expect_true(any(grepl("\"key\":\"term\"", readLines(page, warn = FALSE), fixed = TRUE)))
})

test_that("terms are part of the variance decomposition", {
  specs <- setup(data = example_data, x = "group1", y = c("y1", "y2"), model = "lm", controls = c("c1", "c2"),
                 term = c("group1old", "group1young"))
  p <- suppressMessages(plot(specr(specs), type = "variance", print = FALSE))
  expect_setequal(p$data$grp, c("y", "controls", "term", "Residual"))
})

test_that("the null is imposed on the requested term", {
  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm",
                 add_to_formula = "c1 + x1:c1", term = "x1:c1")
  results <- specr(specs)
  # without resampling noise: the interaction must vanish, all else stays the same
  prep <- prepare_null_specs(results$data, as.data.frame(example_data))
  design <- prep$designs[[1]]$X
  refit <- lm.fit(design, prep$specs[[1]]$ystar)$coefficients
  original <- coef(lm(y1 ~ x1 + c1 + x1:c1, example_data))
  expect_equal(refit[["x1:c1"]], 0, tolerance = 1e-10)
  expect_equal(refit[["x1"]], original[["x1"]])
  expect_equal(refit[["c1"]], original[["c1"]])

  set.seed(1)
  inference <- infer_curve(results, specs, n_samples = 200)
  # centred at 0 (observed: about -0.4), as the null is true by construction
  expect_lt(abs(mean(inference$estimates)), 3 * results$data$std.error / sqrt(200))
})

test_that("inference distinguishes several terms and refuses other models", {
  specs <- setup(data = example_data, x = "group1", y = "y1", model = "lm",
                 term = c("group1old", "group1young"))
  results <- specr(specs)
  inference <- infer_curve(results, specs, n_samples = 5)
  expect_equal(inference$n_specs, 2)
  expect_equal(unique(summary(inference, group = "term")$term), c("group1old", "group1young"))
  expect_error(infer_curve(results, specs, n_samples = 5, fast = FALSE),
               "only be imposed on other terms than `x`")
})
