# Tests for explore_curve() (R/explore_curve.R). The logic of the page itself
# (filtering, sorting, colours, summary) is tested in js/curve.test.mjs, which
# the last test of this file runs with node.

# The data embedded in a written page, parsed back from the HTML.
page_data <- function(path) {
  html <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  json <- regmatches(html, regexpr("window\\.SPECR_CURVE = \\{.*?\\};\n", html, perl = TRUE))
  json <- sub("^window\\.SPECR_CURVE = ", "", sub(";\n$", "", json))
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

test_that("explore_curve() writes a page with every specification and returns its path", {
  # Source: design of specs_simple (helper-specs.R): 2 x * 1 y * 2 control
  # sets (no covariates, c1) = 4 specifications; one model and no subsets.
  path <- withr::local_tempfile(fileext = ".html")
  out <- explore_curve(specr(specs_simple), file = path, open = FALSE)
  expect_equal(out, normalizePath(path))
  expect_true(file.exists(path))

  d <- page_data(path)
  expect_length(d$specs, 4)
  expect_equal(vapply(d$groups, `[[`, "", "key"), c("x", "controls"))
  expect_equal(unlist(d$groups[[1]]$options), c("x1", "x2"))
  expect_equal(unlist(d$groups[[2]]$options), c("no covariates", "c1"))
  # y, model and subsets have one option each: listed, but not switchable
  expect_equal(vapply(d$fixed, `[[`, "", "title"), c("Dependent variable", "Model", "Subsets"))
  expect_equal(vapply(d$fixed, `[[`, "", "label"), c("y1", "lm", "all"))
  # `at`: in the order x, y, model, controls, subsets, y and model come after
  # x (1 switchable choice before them), subsets after controls (2)
  expect_equal(vapply(d$fixed, `[[`, 0L, "at"), c(1L, 1L, 2L))
  expect_true(d$hasCI && d$hasP && d$hasN)
  expect_equal(d$subtitle, "4 specifications")
})

test_that("the embedded estimates are those of the fitted models", {
  # Source: independent reference implementation, lm() and confint() on example_data.
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(specr(specs_simple), file = path, open = FALSE)
  d <- page_data(path)
  # x = x2 (index 1), controls = c1 (index 1)
  spec <- Filter(function(s) identical(unlist(s$c), c(1L, 1L)), d$specs)
  expect_length(spec, 1)
  fit <- lm(y1 ~ x2 + c1, data = example_data)
  expect_equal(spec[[1]]$est, unname(coef(fit)["x2"]), tolerance = 1e-10)
  expect_equal(c(spec[[1]]$lo, spec[[1]]$hi), unname(confint(fit)["x2", ]), tolerance = 1e-10)
  expect_equal(spec[[1]]$p, summary(fit)$coefficients["x2", 4], tolerance = 1e-10)
  expect_equal(spec[[1]]$n, nrow(example_data))
  expect_equal(spec[[1]]$f, "y1 ~ x2 + c1")
})

test_that("every specification is placed on the options it uses", {
  # Source: invariant. Looking the indices up in the options gives back the
  # choices of the row, for all 32 specifications of results_subsets
  # (2 x * 4 control sets * 4 subsets: all, and three levels of group1).
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(results_subsets, file = path, open = FALSE)
  d <- page_data(path)
  expect_length(d$specs, 32)
  keys <- vapply(d$groups, `[[`, "", "key")
  expect_equal(keys, c("x", "controls", "subsets"))
  for (g in seq_along(keys)) {
    opts <- unlist(d$groups[[g]]$options)
    looked_up <- opts[vapply(d$specs, function(s) s$c[[g]], 0L) + 1]
    expect_equal(looked_up, as.character(results_subsets$data[[keys[g]]]))
  }
  expect_equal(unlist(d$groups[[3]]$options)[1], "all")
  expect_setequal(unlist(d$groups[[3]]$options), c("all", unique(example_data$group1)))
})

test_that("a single switchable choice still gives each specification an array of indices", {
  # Source: the page reads s.c[g]; a scalar instead of [0] would break it.
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(specr(specs_simple), choices = "x", file = path, open = FALSE)
  html <- paste(readLines(path), collapse = "\n")
  expect_match(html, '"c":[0]', fixed = TRUE)
  expect_match(html, '"c":[1]', fixed = TRUE)
})

test_that("options are ordered: 'all' first, combinations of subsets after single subsets", {
  # Source: hand-written inputs and the ordering rule of the documentation.
  expect_equal(choice_options(NULL, c("b & x", "all", "a", "b")), c("all", "a", "b", "b & x"))
  expect_equal(choice_options(NULL, c("a", "all", "b & x")), c("all", "a", "b & x"))
  expect_equal(choice_options(NULL, c("c2", "no covariates", "c1 + c2")),
               c("c2", "no covariates", "c1 + c2"))   # " + " is no subset combination
  # factor columns (single subset variables): level order, unused levels dropped, NA is "all"
  col <- factor(c("y", NA, "z"), levels = c("z", "y", "q"))
  expect_equal(choice_values(col), c("y", "all", "z"))
  expect_equal(choice_options(col, choice_values(col)), c("all", "z", "y"))
  # character columns: NA stays visible as "NA"
  expect_equal(choice_values(c("a", NA)), c("a", "NA"))
})

test_that("labels apply to options, to parts of combinations and to choices", {
  # Source: hand-written expectations from the documentation of `labels`.
  labs <- c(c1 = "Age", male = "Men", x = "Media use", "c1 + c3" = "Both")
  expect_equal(label_option("c1", labs), "Age")
  expect_equal(label_option("c1 + c2", labs), "Age + c2")
  expect_equal(label_option("c1 + c3", labs), "Both")      # own label wins over parts
  expect_equal(label_option("male & old", labs), "Men & old")
  expect_equal(label_option("c2", labs), "c2")
  expect_equal(label_option("c1", NULL), "c1")
  expect_equal(choice_title("x", labs), "Media use")
  expect_equal(choice_title("y", labs), "Dependent variable")
  expect_equal(choice_title("group1", NULL), "group1")

  # end to end: labels reach the page, the raw values are kept
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(results_subsets, labels = c(x1 = "Media use", c1 = "Age"), file = path, open = FALSE)
  d <- page_data(path)
  expect_equal(unlist(d$groups[[1]]$labels), c("Media use", "x2"))
  expect_equal(unlist(d$groups[[1]]$options), c("x1", "x2"))
  expect_equal(unlist(d$groups[[2]]$labels), c("no covariates", "Age", "c2", "Age + c2"))
})

test_that("text that could end the script is escaped and survives unchanged", {
  # Source: specification. A label containing "</script>" must not close the
  # data script early; the page has exactly its three scripts.
  path <- withr::local_tempfile(fileext = ".html")
  evil <- "a </script><b>x</b> & \"q\" \\ <!-- c"
  explore_curve(specr(specs_simple), labels = c(x1 = evil), title = "<i>T</i>",
                file = path, open = FALSE)
  html <- paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
  expect_equal(lengths(regmatches(html, gregexpr("</script>", html, fixed = TRUE))), 3)
  expect_match(html, "<title>&lt;i&gt;T&lt;/i&gt;</title>", fixed = TRUE)
  expect_false(grepl("__SPECR_", html, fixed = TRUE))
  expect_false(grepl("<!--", html, fixed = TRUE))   # the template itself has no HTML comment
  d <- page_data(path)
  expect_equal(d$groups[[1]]$labels[[1]], evil)
  expect_equal(d$title, "<i>T</i>")
})

test_that("non-ASCII labels are written as UTF-8", {
  # Source: hand-written label; read back as UTF-8.
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(specr(specs_simple), labels = c(x1 = "Mediennutzung äöü – β"),
                file = path, open = FALSE)
  expect_equal(page_data(path)$groups[[1]]$labels[[1]], "Mediennutzung äöü – β")
})

test_that("a data frame of results works, and default choices that are missing are skipped", {
  # Source: hand count. Filtering results_subsets to x1 leaves 1 * 4 * 4 = 16
  # specifications; without the column `model`, the default choices skip it.
  df <- dplyr::filter(as_tibble(results_subsets), x == "x1")
  df$model <- NULL
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(df, file = path, open = FALSE)
  d <- page_data(path)
  expect_length(d$specs, 16)
  expect_equal(vapply(d$groups, `[[`, "", "key"), c("controls", "subsets"))
  expect_equal(vapply(d$fixed, `[[`, "", "title"), c("Independent variable", "Dependent variable"))
})

test_that("single subset variables can be used as choices", {
  # Source: design of results_subsets: group1 has three levels plus "all".
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(results_subsets, choices = c("x", "group1"), file = path, open = FALSE)
  d <- page_data(path)
  expect_equal(d$groups[[2]]$key, "group1")
  expect_equal(unlist(d$groups[[2]]$options)[1], "all")
  expect_length(d$groups[[2]]$options, 4)
})

test_that("results without confidence intervals, p-values or sample sizes", {
  # Source: specification: the page then shows the estimates only.
  df <- data.frame(x = c("a", "b", "a"), y = "u", estimate = c(1, -2, 0.5))
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(df, file = path, open = FALSE)
  d <- page_data(path)
  expect_false(d$hasCI); expect_false(d$hasP); expect_false(d$hasN)
  expect_null(d$specs[[1]]$lo)
  expect_equal(vapply(d$specs, `[[`, 0, "est"), c(1, -2, 0.5))
  expect_null(d$specs[[1]]$f)
})

test_that("specifications without an estimate are left out with a warning", {
  # Source: hand count: 4 specifications, one without an estimate, 3 remain;
  # a missing interval of a remaining one becomes null (not a string "NA").
  res <- specr(specs_simple)
  res$data$estimate[2] <- NA
  res$data$conf.low[3] <- NA
  res$data$conf.high[4] <- Inf
  path <- withr::local_tempfile(fileext = ".html")
  expect_warning(explore_curve(res, file = path, open = FALSE),
                 "1 specification(s) without an estimate are not shown", fixed = TRUE)
  d <- page_data(path)
  expect_length(d$specs, 3)
  expect_equal(d$subtitle, "3 specifications")
  expect_null(d$specs[[2]]$lo)
  expect_true(is.numeric(d$specs[[2]]$hi))
  expect_null(d$specs[[3]]$hi)                       # Inf is no position on the axis

  res$data$estimate <- NA_real_
  expect_error(explore_curve(res, file = path, open = FALSE), "None of the specifications has an estimate")
})

test_that("null, desc, digits, title and ylab reach the page", {
  # Source: the arguments, passed through unchanged.
  path <- withr::local_tempfile(fileext = ".html")
  explore_curve(specr(specs_simple), null = 0.25, desc = TRUE, digits = 2,
                title = "My curve", ylab = "Beta", file = path, open = FALSE)
  d <- page_data(path)
  expect_equal(d$null, 0.25)
  expect_equal(d$nullLabel, "0.25")
  expect_true(d$desc)
  expect_equal(d$digits, 2)
  expect_equal(d$title, "My curve")
  expect_equal(d$ylab, "Beta")
})

test_that("invalid input gives clear errors and writes no file", {
  # Source: specification of the argument checks.
  path <- withr::local_tempfile(fileext = ".html")
  res <- specr(specs_simple)
  expect_error(explore_curve(specs_simple, file = path, open = FALSE),
               "`x` must be the result of `specr()` or a data frame", fixed = TRUE)
  expect_error(explore_curve(res, null = "0", file = path, open = FALSE), "`null` must be a single number")
  expect_error(explore_curve(res, null = c(0, 1), file = path, open = FALSE), "`null` must be a single number")
  expect_error(explore_curve(res, labels = c("a", "b"), file = path, open = FALSE), "`labels` must be a named")
  expect_error(explore_curve(res, digits = -1, file = path, open = FALSE), "`digits` must be")
  expect_error(explore_curve(res, choices = c("x", "group9"), file = path, open = FALSE),
               "no column for the choice(s): group9", fixed = TRUE)
  expect_error(explore_curve(data.frame(x = "a"), file = path, open = FALSE), "no column `estimate`")
  expect_error(explore_curve(data.frame(x = "a", estimate = "1"), file = path, open = FALSE),
               "`estimate` must be numeric")
  expect_false(file.exists(path))

  missing_dir <- file.path(tempdir(), "specr-no-such-folder", "curve.html")
  expect_error(explore_curve(res, file = missing_dir, open = FALSE), "The folder of `file` does not exist")
  expect_false(file.exists(missing_dir))
})

test_that("without `file`, the page goes to a temporary file", {
  # Source: documentation of `file`.
  out <- explore_curve(specr(specs_simple), open = FALSE)
  on.exit(unlink(out))
  expect_true(file.exists(out))
  expect_equal(normalizePath(dirname(out)), normalizePath(tempdir()))
  expect_match(basename(out), "^specr-curve-.*\\.html$")
})

test_that("replace_once() inserts the replacement literally", {
  # Source: hand-written strings; sub() would turn "\\1" into a back reference.
  expect_equal(replace_once("a X b", "X", "\\1 $1 \\\\"), "a \\1 $1 \\\\ b")
  expect_equal(replace_once("X", "X", "y"), "y")
  expect_error(replace_once("abc", "X", "y"), "Placeholder X not found")
})

test_that("the logic of the page passes its JavaScript tests", {
  # Source: hand-derived expectations in js/curve.test.mjs.
  skip_on_cran()
  node <- Sys.which("node")
  skip_if(node == "", "node is not installed")
  version <- suppressWarnings(system2(node, "--version", stdout = TRUE))
  skip_if(as.integer(sub("^v(\\d+).*", "\\1", version)) < 18, "node >= 18 is needed")

  # the path of curve.js goes to node as an environment variable (set here,
  # because the `env` argument of system2() does not work on Windows)
  withr::local_envvar(SPECR_CURVE_JS = system.file("explore_curve", "curve.js", package = "specr"))
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_path("js", "curve.test.mjs"))),
                                  stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) cat(out, sep = "\n")
  expect_null(status)
  expect_true(any(grepl(" fail 0$", out)))
})
