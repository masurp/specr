# Exand covariates
expand_covariate <- function(covariate) {

  if(is.null(covariate)) {
    "1"
  } else {
    list(
      "1",
      do.call(
        "c",
        purrr::map(
          seq_along(covariate),
          ~utils::combn(covariate, .x, FUN = list))
      ) %>%
        purrr::map(~paste(.x, collapse = " + "))
    ) %>%
      unlist
  }
}

expand_covariate_simple <- function(covariate) {

  if (!rlang::is_null(covariate) & length(covariate) == 1) {

    list(1, covariate) %>%
      unlist

  } else if (!rlang::is_null(covariate) & length(covariate) > 1) {

     list(1,
          purrr::map(1:length(covariate), ~covariate[[.x]]),
          covariate %>% paste(collapse = " + ")) %>%
      unlist

  } else {
    "1"
  }
}

# Rows of the data that belong to the subset of a specification. `spec` is one
# row of the specification grid; `sub_cols` are its subset columns (factors, NA = all)
spec_subset_mask <- function(spec, data, sub_cols) {

  keep <- rep(TRUE, nrow(data))

  for (column in sub_cols) {
    value <- spec[[column]]
    if (is.na(value)) next
    keep <- keep & !is.na(data[[column]]) & data[[column]] == as.character(value)
  }

  keep
}

# Function to determine the method of parameter extraction. Note:
# lean_model_function() (R/infer_curve.R) reads `f` and `fun1` from the
# environment of the returned function, so keep these names
tidy_model <- function(f, fun1, fun2) {

  # Evaluate the arguments now, so that the returned function does not keep the
  # calling environment (e.g., of setup() with the data) alive
  force(f)
  force(fun1)
  force(fun2)

  function(...) {
    fit <- do.call(f, args=list(...))
    fit1 <- fun1(fit)

    if(is.null(fun2)) {
      fit1 <- fit1 %>% mutate(fit_nobs = tryCatch(stats::nobs(fit), error = function(e) NA))
      return(fit1)
    } else {
    fit2 <- fun2(fit)
    colnames(fit2) <- paste("fit", colnames(fit2), sep = "_")
    fit <- bind_cols(fit1, fit2)
    return(fit)
    }
  }
}

# formats results (`group` and `var` are quosures)
format_results <- function(df, var, group, null = 0, desc = FALSE) {

  if (isFALSE(desc)) {
    df <- df %>%
      dplyr::arrange(!! group, !! var)
  } else {
    df <- df %>%
      dplyr::arrange(!! group, dplyr::desc(!! var))
  }

  # create rank variable and color significance (grey if there are no
  # confidence intervals). seq_len(n()) instead of 1:nrow(df), because results
  # can contain a column named `df` (e.g., lmerTest models, GitHub issue #48)
  if (all(c("conf.low", "conf.high") %in% names(df))) {
    df <- df %>%
      dplyr::mutate(specifications = seq_len(dplyr::n()),
                    color = case_when(conf.low > !! null ~ "#377eb8",
                                      conf.high < !! null ~ "#e41a1c",
                                      TRUE ~ "darkgrey"))
  } else {
    df <- df %>%
      dplyr::mutate(specifications = seq_len(dplyr::n()),
                    color = "darkgrey")
  }

  return(df)
}

# get names from dots
names_from_dots <- function(...) {

  sapply(substitute(list(...))[-1], deparse)

}



# Nodes and edges of the "garden of forking paths" (plot.specr.setup()).
# Each node is one distinct path prefix, i.e. the options taken so far, from
# the raw data (root) to the subsets (leaves, one per specification). Options
# keep the order in which they appear in `specs`, except that "all" (no
# subset) comes first and combinations of subsets after the single subsets
# (as in explore_curve(), see choice_options()).
forking_paths <- function(specs, max_chars = 110, max_nodes = 30) {

  choices <- c("model", "x", "y", "controls", "subsets")
  titles <- c(model = "Model", x = "Independent variable", y = "Dependent variable",
              controls = "Control variables", subsets = "Subsets")
  # The data are processed first (see `data_choices` in setup())
  data_cols <- data_choice_cols(specs)
  choices <- c(data_cols, choices)
  titles <- c(stats::setNames(ifelse(data_cols == "data_choices", "Data", paste("Data:", data_cols)), data_cols),
              titles)
  if (term_is_choice(specs)) {
    choices <- c(choices, "term")
    titles <- c(titles, term = "Term")
  }

  specs <- specs %>%
    dplyr::select(dplyr::all_of(choices)) %>%
    dplyr::mutate(dplyr::across(dplyr::everything(),
                                ~ factor(as.character(.x),
                                         levels = choice_options(NULL, as.character(.x))))) %>%
    dplyr::arrange(dplyr::across(dplyr::everything())) %>%
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character))

  # the identifier of a node: its options, joined by a separator that cannot
  # occur in variable names
  ids <- lapply(seq_along(choices), function(k) {
    do.call(paste, c(unname(as.list(specs[choices[seq_len(k)]])), sep = "\u001f"))
  })
  root <- "raw data"
  parents <- c(list(rep(root, nrow(specs))), ids[-length(ids)])

  nodes <- dplyr::bind_rows(
    dplyr::tibble(name = root, level = root, option = root, parent = NA_character_),
    lapply(seq_along(choices), function(k) {
      dplyr::distinct(dplyr::tibble(name = ids[[k]], level = choices[k],
                                    option = specs[[choices[k]]], parent = parents[[k]]))
    })
  )
  edges <- dplyr::filter(nodes, !is.na(.data$parent)) %>%
    dplyr::select(from = "parent", to = "name")

  # a level is crowded if its labels would not fit next to each other: every
  # node gets an equal share of the width, which must hold the longest label
  crowded <- vapply(choices, function(k) {
    opts <- nodes$option[nodes$level == k]
    length(opts) > max_nodes || length(opts) * (max(nchar(opts)) + 2) > max_chars
  }, logical(1))
  nodes$crowded <- unname(c(FALSE, crowded)[match(nodes$level, c(root, choices))])
  nodes$level <- factor(nodes$level, levels = c(root, choices))

  n_options <- vapply(choices, function(k) length(unique(specs[[k]])), integer(1))

  # the options of every choice as text, wrapped, at most three lines
  option_list <- vapply(choices, function(k) {
    lines <- strwrap(paste(unique(specs[[k]]), collapse = ", "), width = 40)
    if (length(lines) > 3) lines <- c(lines[1:2], paste0(lines[3], " ..."))
    paste(lines, collapse = "\n")
  }, character(1))

  list(nodes = nodes, edges = edges, choices = choices,
       titles = titles, n_options = n_options, option_list = option_list)
}
