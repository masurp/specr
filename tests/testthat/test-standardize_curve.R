# standardize_curve(). Reference values: calculated by hand, or with base R in
# another way than the function does (z-standardized variables, correlations of
# residuals)

fit <- function(d, ...) {
  specs <- setup(data = d, x = "x", y = "y", ...)
  list(specs = specs, results = specr(specs))
}

test_that("d is Cohen's d without control variables", {
  # group means 2 and 4, both variances 1 -> d = 2, whatever the coding of x
  d <- data.frame(x = c(0, 0, 0, 1, 1, 1), y = c(1, 2, 3, 3, 4, 5))
  a <- fit(d, model = "lm")
  expect_equal(standardize_curve(a$results, a$specs, "d")$data$estimate, 2)
  d$x <- c(10, 10, 10, 14, 14, 14)
  a <- fit(d, model = "lm")
  expect_equal(standardize_curve(a$results, d, "d")$data$estimate, 2)
})

test_that("d is correct for groups of different size", {
  # means 2 (n = 4, SS = 4+0+0+4 = 8) and 5 (n = 2, SS = 2); pooled variance 10/4
  d <- data.frame(x = c(0, 0, 0, 0, 1, 1), y = c(0, 2, 2, 4, 4, 6))
  a <- fit(d, model = "lm")
  expect_equal(standardize_curve(a$results, a$specs, "d")$data$estimate, 3 / sqrt(2.5))
})

test_that("beta equals the coefficient of z-standardized variables", {
  results <- standardize_curve(results_infer, specs_infer)$data
  z <- as.data.frame(scale(example_data[c("x1", "x2", "y1", "y2", "c1", "c2")]))
  reference <- vapply(as.character(results$formula), function(f) {
    m <- lm(as.formula(f), z)
    c(coef(m)[2], confint(m)[2, ])
  }, numeric(3))
  expect_equal(results$estimate, unname(reference[1, ]))
  expect_equal(results$conf.low, unname(reference[2, ]))
  expect_equal(results$conf.high, unname(reference[3, ]))
})

test_that("r is the partial correlation", {
  results <- standardize_curve(results_infer, method = "r")$data
  partial <- function(x, y, controls) {
    if (controls == "no covariates") return(cor(example_data[[x]], example_data[[y]]))
    cor(resid(lm(as.formula(paste(x, "~", controls)), example_data)),
        resid(lm(as.formula(paste(y, "~", controls)), example_data)))
  }
  expect_equal(results$estimate, unname(mapply(partial, results$x, results$y, results$controls)))
})

test_that("standard deviations are those of the subset and the complete rows", {
  d <- example_data
  d$c1[1:300] <- NA
  specs <- setup(data = d, x = "x1", y = "y1", model = "lm", controls = "c1",
                 subsets = list(group2 = "female"), complete_cases = FALSE)
  results <- standardize_curve(specr(specs), specs)$data
  k <- which(results$subsets == "female" & results$controls == "c1")
  z <- na.omit(d[d$group2 == "female", c("y1", "x1", "c1")])
  z <- as.data.frame(scale(z))
  expect_equal(results$estimate[k], unname(coef(lm(y1 ~ x1 + c1, z))["x1"]))
})

test_that("the scale of the variables does not matter, the raw values are kept", {
  d <- example_data
  d$y1 <- d$y1 * 100
  specs <- setup(data = d, x = c("x1", "x2"), y = c("y1", "y2"), model = "lm", controls = c("c1", "c2"))
  raw <- specr(specs)
  for (m in c("beta", "r")) {
    results <- standardize_curve(raw, specs, m)
    expect_equal(results$data$estimate, standardize_curve(results_infer, specs_infer, m)$data$estimate)
    expect_equal(results$data$estimate_raw, raw$data$estimate)
    expect_equal(results$data$conf.low_raw, raw$data$conf.low)
    expect_equal(unique(results$data$effect_size), m)
  }
})

test_that("significance and test statistics remain the same", {
  raw <- results_subsets$data
  for (m in c("beta", "r")) {
    results <- standardize_curve(results_subsets, specs_subsets, m)$data
    expect_equal(results$conf.low > 0, raw$conf.low > 0)
    expect_equal(results$conf.high < 0, raw$conf.high < 0)
    expect_true(all(results$conf.low < results$estimate & results$estimate < results$conf.high))
    expect_equal(results$estimate / results$std.error, raw$statistic)
  }
})

test_that("the result works like the original one, also as tibble", {
  results <- standardize_curve(results_infer, specs_infer)
  expect_s3_class(results, "specr.object")
  expect_s3_class(plot(results, type = "curve"), "ggplot")
  expect_output(summary(results), "Standardized estimates: +beta")
  tbl <- standardize_curve(as_tibble(results_infer), example_data)
  expect_s3_class(tbl, "tbl_df")
  expect_equal(tbl$estimate, results$data$estimate)
})

test_that("other linear models are supported", {
  a <- specr(setup(data = example_data, x = "x1", y = "y1", model = list(gauss = glm), controls = "c1"))
  reference <- standardize_curve(specr(setup(data = example_data, x = "x1", y = "y1", model = "lm",
                                             controls = "c1")), example_data)
  expect_equal(standardize_curve(a, example_data)$data$estimate, reference$data$estimate)

  skip_if_not_installed("broom.mixed")
  mixed <- setup(data = example_data, x = "x1", y = "y1", model = "lmer", add_to_formula = "(1|group1)",
                 fun1 = function(x) broom.mixed::tidy(x, conf.int = TRUE), fun2 = NULL)
  z <- example_data
  z[c("x1", "y1")] <- scale(z[c("x1", "y1")])
  expect_equal(standardize_curve(specr(mixed), mixed)$data$estimate,
               unname(lme4::fixef(lme4::lmer(y1 ~ x1 + (1 | group1), z))["x1"]), tolerance = 1e-4)
})

test_that("models that are not linear and transformed estimates are refused", {
  d <- example_data
  d$y <- as.integer(d$y1 > 0)
  logit <- function(formula, data) glm(formula, data = data, family = binomial())
  specs <- setup(data = d, x = "x1", y = "y", model = list(logit = logit))
  expect_error(standardize_curve(specr(specs), specs), "could not be standardized")

  # a Poisson model can be refitted with a rescaled y, but its estimate (log scale)
  # does not change proportionally
  d$y <- round(exp(d$y1 / 2))
  poisson_model <- function(formula, data) glm(formula, data = data, family = poisson())
  specs <- setup(data = d, x = "x1", y = "y", model = list(poisson = poisson_model))
  expect_error(standardize_curve(specr(specs), specs), "could not be standardized")
  d$y <- as.integer(d$y1 > 0)

  odds <- setup(data = d, x = "x1", y = "y", model = list(logit = logit),
                fun1 = function(m) broom::tidy(m, exponentiate = TRUE, conf.int = TRUE))
  expect_error(standardize_curve(specr(odds), method = "r"), "exponentiated")
})

test_that("informative errors and warnings", {
  expect_error(standardize_curve(1), "must be the result of `specr\\(\\)`")
  expect_error(standardize_curve(results_infer), "must provide the data set")
  expect_error(standardize_curve(results_infer, specs_infer, "d"), "exactly two values")
  done <- standardize_curve(results_infer, specs_infer)
  expect_error(standardize_curve(done, specs_infer), "already standardized")
  expect_error(infer_curve(done, specs_infer), "requires unstandardized estimates")
  expect_warning(standardize_curve(results_infer, example_data[1:500, ]), "number of observations in `data` differs")

  no_df <- specr(setup(data = example_data, x = "x1", y = "y1", model = "lm", fun2 = NULL))
  expect_error(standardize_curve(no_df, method = "r"), "residual degrees of freedom")

  specs <- setup(data = example_data, x = "x1", y = "y1", model = "lm",
                 add_to_formula = "c1 + x1:c1", term = "x1:c1")
  results <- specr(specs)
  expect_error(standardize_curve(results, specs), "not for other terms \\(here: 'x1:c1'\\)")
  m <- lm(y1 ~ c1 + x1, example_data)
  n <- lm(I(x1 * c1) ~ c1 + x1, example_data)
  expect_equal(standardize_curve(results, method = "r")$data$estimate, cor(resid(m), resid(n)))
})
