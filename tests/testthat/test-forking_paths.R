# Tests for the garden of forking paths: forking_paths() (R/helpers.R) and
# plot.specr.setup() (R/generics.r). Fixtures: see helper-specs.R

# A hand-made grid of specifications: 2 x * 2 controls, everything else fixed.
grid <- dplyr::tibble(model = "lm",
                      x = c("a", "a", "b", "b"),
                      y = "u",
                      controls = c("no covariates", "c1", "no covariates", "c1"),
                      subsets = "all")

test_that("forking_paths() builds a tree with one leaf per specification", {
  # Source: hand count for `grid`: root 1, model 1, x 2, y 2 (one below each
  # x), controls 4, subsets 4 = 14 nodes; a tree has one edge less: 13.
  p <- forking_paths(grid)
  expect_equal(nrow(p$nodes), 14)
  expect_equal(nrow(p$edges), 13)
  expect_equal(as.vector(table(p$nodes$level)), c(1, 1, 2, 2, 4, 4))
  expect_equal(unname(p$n_options), c(1, 2, 1, 2, 1))
})

test_that("every node except the raw data has exactly one parent of the level above", {
  # Source: invariant of a tree, checked on specs_subsets (2 x * 4 control
  # sets * 4 subsets = 32 leaves).
  p <- forking_paths(specs_subsets$specs)
  expect_equal(sum(p$nodes$level == "subsets"), nrow(specs_subsets$specs))
  expect_equal(nrow(p$edges), nrow(p$nodes) - 1)
  expect_false(anyDuplicated(p$edges$to) > 0)
  level_of <- setNames(as.integer(p$nodes$level), p$nodes$name)
  expect_true(all(level_of[p$edges$to] == level_of[p$edges$from] + 1))
})

test_that("a path to a leaf contains the options of its specification", {
  # Source: hand-written path for the specification x = b, controls = c1 of `grid`.
  p <- forking_paths(grid)
  leaf <- p$nodes[p$nodes$level == "subsets", ]
  parent_of <- setNames(p$nodes$parent, p$nodes$name)
  option_of <- setNames(p$nodes$option, p$nodes$name)
  path <- function(node) {
    out <- character(0)
    # at most 10 steps, so that a broken tree fails instead of looping forever
    for (i in 1:10) {
      if (is.na(node) || !node %in% names(option_of)) break
      out <- c(option_of[[node]], out)
      node <- parent_of[[node]]
    }
    out
  }
  paths <- lapply(leaf$name, path)
  expect_true(list(c("raw data", "lm", "b", "u", "c1", "all")) %in% paths)
  expect_length(unique(paths), 4)
})

test_that("options keep the order of setup(), with 'all' and single subsets first", {
  # Source: the order given to setup() and the ordering rule of choice_options().
  specs <- setup(data = example_data, x = c("x2", "x1"), y = "y1",
                 model = c("lm", "glm"), controls = "c1",
                 subsets = list(group1 = c("young", "old"), group2 = c("male", "female")))
  p <- forking_paths(specs$specs)
  options_at <- function(level) unique(p$nodes$option[p$nodes$level == level])
  expect_equal(options_at("model"), c("lm", "glm"))
  expect_equal(options_at("x"), c("x2", "x1"))
  subsets <- options_at("subsets")
  expect_equal(subsets[1], "all")
  expect_false(any(grepl(" & ", subsets[1:5], fixed = TRUE)))   # all + 4 single subsets
  expect_true(all(grepl(" & ", subsets[6:9], fixed = TRUE)))    # then the 4 combinations
})

test_that("a level is crowded when its labels would not fit next to each other", {
  # Source: hand calculation of the rule: n nodes * (longest label + 2) > max_chars.
  # controls: 4 nodes * (13 + 2) = 60; x: 2 * (1 + 2) = 6.
  crowded <- function(p, level) any(p$nodes$crowded[p$nodes$level == level])
  p <- forking_paths(grid, max_chars = 60)
  expect_false(crowded(p, "controls"))          # exactly at the limit
  p <- forking_paths(grid, max_chars = 59)
  expect_true(crowded(p, "controls"))
  expect_false(crowded(p, "x"))
  expect_false(crowded(p, "raw data"))
  p <- forking_paths(grid, max_nodes = 3)       # 4 control nodes > 3
  expect_true(crowded(p, "controls"))
})

test_that("long lists of options are cut after three lines", {
  # Source: specification. 30 options of 9 characters, joined with ", ",
  # take more than three lines of 40 characters.
  many <- dplyr::tibble(model = "lm", x = "a", y = "u", controls = "c1",
                        subsets = sprintf("option_%02d", 1:30))
  text <- forking_paths(many)$option_list[["subsets"]]
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  expect_length(lines, 3)
  expect_match(lines[3], " \\.\\.\\.$")
  expect_match(lines[1], "^option_01, option_02")
  expect_equal(forking_paths(grid)$option_list[["controls"]], "no covariates, c1")
})

test_that("plot.specr.setup() names every level with its number of options", {
  # Source: design of specs_simple (helper-specs.R): 1 model, 2 x, 1 y,
  # 2 control sets (no covariates, c1), 1 subset; 4 specifications.
  p <- plot(specs_simple)
  expect_s3_class(p, "ggplot")
  titles <- Filter(function(l) is.data.frame(l$data) && "title" %in% names(l$data), p$layers)
  expect_length(titles, 2)   # the names, and the option lists of crowded levels below them
  expect_equal(titles[[1]]$data$title,
               c("Model (1)", "Independent variable (2)", "Dependent variable (1)",
                 "Control variables (2)", "Subsets (1)"))
  expect_equal(p$labels$caption, "4 specifications")
  expect_no_warning(ggplot2::ggplot_build(p))
})

test_that("labels = FALSE leaves out the options, circular = TRUE uses a legend", {
  # Source: documentation of the arguments.
  has_node_labels <- function(p) {
    any(vapply(p$layers, function(l) inherits(l$geom, "GeomLabel"), logical(1)))
  }
  expect_true(has_node_labels(plot(specs_simple)))
  expect_false(has_node_labels(plot(specs_simple, labels = FALSE)))
  pc <- plot(specs_subsets, circular = TRUE)
  expect_s3_class(pc, "ggplot")
  expect_no_warning(ggplot2::ggplot_build(pc))
  expect_equal(pc$labels$caption, "32 specifications")
})

test_that("a single specification can be drawn", {
  # Source: edge case (a tree without width).
  p <- plot(setup(data = example_data, x = "x1", y = "y1", model = "lm"))
  expect_equal(p$labels$caption, "1 specification")
  expect_no_warning(ggplot2::ggplot_build(p))
})
