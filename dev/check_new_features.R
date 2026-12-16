# ============================================================================
# Manual check of the features added after specr 1.1.0 (2026-12-16)
#
# Open in RStudio, start at the top, and run it section by section from the
# package root. Every section says what you should see. Takes less than a minute.
# To run everything at once:  Rscript dev/check_new_features.R
# ============================================================================

devtools::load_all()
d <- example_data

# 1. Failing models ----------------------------------------------------------
# EXPECT: a warning ("2 of 8 ... could not be fitted ... did not converge"),
# 6 remaining specifications, and the 2 failed ones listed with their error.

fragile <- function(formula, data) {
  if (grepl("c2", formula)) stop("did not converge")
  lm(formula, data = data)
}
specs <- setup(d, x = "x1", y = "y1", model = list(ols = lm, fragile = fragile),
               controls = c("c1", "c2"))
results <- specr(specs)
results
results$failed

# 2. Extracting other terms --------------------------------------------------
# EXPECT: interactions x1:c1 and x2:c1; the estimate of the first
# specification equals the one from lm() printed below it.

specs <- setup(d, x = c("x1", "x2"), y = "y1", model = "lm", controls = "c2",
               add_to_formula = "c1 + {x}:c1", term = "{x}:c1")
specr(specs)$data[c("x", "controls", "term", "estimate")]
coef(lm(y1 ~ x1 * c1, d))["x1:c1"]

# EXPECT: both contrasts of group1, an additional row "term" at the bottom of
# the plot, an additional level "Term (2)" in the tree, and joint tests per term.

specs <- setup(d, x = "group1", y = c("y1", "y2"), model = "lm", controls = "c1",
               term = c("group1old", "group1young"))
plot(specs)
results <- specr(specs)
plot(results)
set.seed(1)
summary(infer_curve(results, specs, n_samples = 200), group = "term")

# 3. Missing values ----------------------------------------------------------
# EXPECT: first a warning ("700 to 1000 of 1000 rows") and differing sample
# sizes (1000, 700, 1000, 700); then a message (300 rows removed) and 700 everywhere.

d_na <- d
d_na$c1[1:300] <- NA
specs <- setup(d_na, x = "x1", y = "y1", model = "lm", controls = c("c1", "c2"))
specr(specs)$data$fit_nobs

specs_cc <- setup(d_na, x = "x1", y = "y1", model = "lm", controls = c("c1", "c2"),
                  complete_cases = TRUE)
specr(specs_cc)$data$fit_nobs

# 4. Issue #49 ---------------------------------------------------------------
# EXPECT: character(0), i.e. no test uses supportsMulticore() any more.

unlist(lapply(list.files("tests/testthat", "\\.R$", full.names = TRUE),
              function(f) grep("supportsMulticore", readLines(f), value = TRUE)))

# 10. Comparable effect sizes ------------------------------------------------
# y1 is multiplied by 100. EXPECT: medians differ by a factor of about 100 (y1
# vs. y2) before, and are of similar size after standardizing. The second
# pair of numbers is identical (partial correlation by hand).

d_scale <- d
d_scale$y1 <- d_scale$y1 * 100
specs <- setup(d_scale, x = c("x1", "x2"), y = c("y1", "y2"), model = "lm",
               controls = c("c1", "c2"))
results <- specr(specs)
summary(results, type = "curve", group = "y")
results_std <- standardize_curve(results, specs)
summary(results_std, type = "curve", group = "y")
plot(results_std)

r <- standardize_curve(results, method = "r")
c(specr = r$data$estimate[2],                             # x1, y1, controlling for c1
  by_hand = cor(resid(lm(x1 ~ c1, d)), resid(lm(y1 ~ c1, d))))

# 11. Reporting --------------------------------------------------------------
# EXPECT: a methods paragraph in future tense; then methods and results in
# past tense, with the joint tests and your labels; then a table with one row
# per option. Please read the wording closely, this is text for papers.

report_curve(specs)

set.seed(42)
inference <- infer_curve(results, specs, n_samples = 500)
labels <- c(x1 = "media use", y1 = "well-being", c1 = "age")
report_curve(results, inference, labels = labels)
report_choices(results, labels = labels)

# 13. Progress bars ----------------------------------------------------------
# EXPECT: a progress bar that fills up over about 5 seconds, sequentially and
# then in parallel (faster). Needs install.packages("progressr").

if (requireNamespace("progressr", quietly = TRUE)) {
  options(progressr.enable = TRUE)     # only needed when run with Rscript
  slow <- function(formula, data) { Sys.sleep(.3); lm(formula, data = data) }
  specs <- setup(d, x = c("x1", "x2"), y = c("y1", "y2"), model = list(slow = slow),
                 controls = c("c1", "c2"))
  progressr::with_progress(a <- specr(specs))

  future::plan(future::multisession, workers = 4)
  progressr::with_progress(b <- specr(specs))
  future::plan(future::sequential)
  print(all.equal(a$data$estimate, b$data$estimate))      # EXPECT: TRUE
}

# All automated tests --------------------------------------------------------
# EXPECT: FAIL 0.  Run separately:  devtools::test()
