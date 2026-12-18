#' Explore the specification curve interactively
#'
#' @description Writes the results of a specification curve analysis to a
#'   self-contained HTML page and opens it in the web browser. The page shows
#'   the specification curve and the panel of analytical choices below it (as
#'   `plot()` does), but every option of every analytical choice can be
#'   switched on and off: the curve then only contains the specifications that
#'   use the selected options, and the summary below the curve (number of
#'   specifications, median estimate, share of positive, non-significant and
#'   negative estimates) is updated accordingly. Hovering over the curve (or
#'   using the arrow keys) shows the details of each specification.
#'
#'   This makes it easy to see which analytical choices drive the results,
#'   e.g., whether the curve only turns significant for one dependent variable
#'   or within one subset.
#'
#' @param x A `specr.object` (the result of [specr()]) or a data frame with
#'   the results (e.g., a filtered `as_tibble(results)`). It needs a column
#'   `estimate` and one column for each analytical choice.
#' @param choices A vector specifying which analytical choices can be
#'   switched on and off. By default, all choices of [setup()] (`"x"`, `"y"`,
#'   `"model"`, `"controls"`, `"subsets"`) that are present in the results. You
#'   can also use the columns of single subset variables (e.g., `"group1"`).
#'   Choices with only one option are listed in the details of each
#'   specification, but not shown as a row of the choice panel.
#' @param labels An optional named character vector with labels for the
#'   options and choices, e.g. `c(x1 = "Media use", y1 = "Well-being", subsets
#'   = "Age group")`. Names are the values in the results. Combinations of
#'   control variables (e.g., `"c1 + c2"`) and subsets (e.g., `"male &
#'   old"`) are labelled part by part, unless they have a label of their own.
#' @param null Indicates what value represents the null hypothesis (defaults
#'   to zero). As in [plot.specr.object()], estimates whose confidence
#'   interval lies above `null` are shown in blue, those whose interval lies
#'   below `null` in red, all others in grey.
#' @param desc Logical value indicating whether the curve should be arranged
#'   in descending order. Defaults to `FALSE`.
#' @param title Title of the page.
#' @param ylab Label of the y-axis.
#' @param digits Number of decimals for the estimates shown on the page.
#' @param file Path of the HTML file to write. By default, a temporary file
#'   (which is deleted at the end of the R session). Give a path to keep the
#'   page, e.g. to share it: it needs no internet connection and no other files.
#' @param open Logical value indicating whether the page should be opened in
#'   the web browser. Defaults to `TRUE` in interactive sessions.
#'
#' @details The page can be adapted through its address: e.g.,
#'   `file.html?x=x1,x2&controls=c1` opens it with only these options switched
#'   on, `?hl=12` highlights the 12th specification, `?dark` or `?light`
#'   choose the background (by default, it follows the system), and `?compact`
#'   hides title and footnote (e.g., for presentations).
#'
#'   Within the page, click an option to switch it on or off, and shift-click
#'   or double-click an option to keep only this option of its choice.
#'
#' @return The path of the written HTML file (invisibly).
#'
#' @seealso [plot.specr.object()] for the static version of the plot.
#'
#' @export
#'
#' @examples
#' # Setup specifications
#' specs <- setup(data = example_data,
#'                y = c("y1", "y2"),
#'                x = c("x1", "x2"),
#'                model = "lm",
#'                controls = c("c1", "c2"),
#'                subsets = list(group1 = unique(example_data$group1)))
#'
#' # Run analysis
#' results <- specr(specs)
#'
#' # Write the interactive curve to a temporary file and open it
#' page <- explore_curve(results, open = FALSE)
#' if (interactive()) utils::browseURL(page)
#'
#' # With labels and fewer choices
#' explore_curve(results,
#'               choices = c("x", "y", "subsets"),
#'               labels = c(x1 = "Media use", x2 = "Social media use"),
#'               open = FALSE)
explore_curve <- function(x,
                          choices = c("x", "y", "model", "controls", "subsets"),
                          labels = NULL,
                          null = 0,
                          desc = FALSE,
                          title = "Specification curve",
                          ylab = "Estimate",
                          digits = 3,
                          file = NULL,
                          open = interactive()) {

  if (inherits(x, "specr.object")) {
    df <- x$data
  } else if (is.data.frame(x)) {
    df <- x
  } else {
    stop("`x` must be the result of `specr()` or a data frame with its results.", call. = FALSE)
  }
  if (!is.numeric(null) || length(null) != 1 || is.na(null)) {
    stop("`null` must be a single number.", call. = FALSE)
  }
  if (!is.null(labels) && (!is.character(labels) || is.null(names(labels)) || any(names(labels) == ""))) {
    stop("`labels` must be a named character vector, e.g. `c(x1 = \"Media use\")`.", call. = FALSE)
  }
  if (!is.numeric(digits) || length(digits) != 1 || is.na(digits) || digits < 0) {
    stop("`digits` must be a single non-negative number.", call. = FALSE)
  }

  # Several extracted terms (see `term` in setup()) are a choice of their own
  choices_given <- !missing(choices)
  if (!choices_given) choices <- c(choices, data_choice_cols(df), if (term_is_choice(df)) "term")

  payload <- curve_payload(df,
                           choices = choices,
                           choices_given = choices_given,
                           labels = labels,
                           null = null,
                           desc = isTRUE(desc),
                           title = as.character(title),
                           ylab = as.character(ylab),
                           digits = as.integer(digits))

  if (is.null(file)) {
    file <- tempfile(pattern = "specr-curve-", fileext = ".html")
  }
  if (!dir.exists(dirname(file))) {
    stop("The folder of `file` does not exist: ", dirname(file), call. = FALSE)
  }

  html <- curve_html(payload)
  writeLines(enc2utf8(html), file, useBytes = TRUE)

  if (isTRUE(open)) {
    utils::browseURL(normalizePath(file))
  }
  invisible(normalizePath(file))
}


# Everything the page needs, as a list that is written as JSON.
curve_payload <- function(df,
                          choices = c("x", "y", "model", "controls", "subsets"),
                          choices_given = FALSE,
                          labels = NULL,
                          null = 0,
                          desc = FALSE,
                          title = "Specification curve",
                          ylab = "Estimate",
                          digits = 3L) {

  if (!"estimate" %in% names(df)) {
    stop("The results contain no column `estimate`.", call. = FALSE)
  }
  if (!is.numeric(df$estimate)) {
    stop("The column `estimate` must be numeric.", call. = FALSE)
  }

  # the default choices are those that exist; requested ones must exist
  missing_choices <- setdiff(choices, names(df))
  if (choices_given && length(missing_choices) > 0) {
    stop("The results contain no column for the choice(s): ",
         paste(missing_choices, collapse = ", "), ".", call. = FALSE)
  }
  choices <- unique(intersect(choices, names(df)))

  # specifications without an estimate (e.g., failed models) cannot be drawn
  no_estimate <- !is.finite(df$estimate)
  if (all(no_estimate)) {
    stop("None of the specifications has an estimate.", call. = FALSE)
  }
  if (any(no_estimate)) {
    warning(sum(no_estimate), " specification(s) without an estimate are not shown.", call. = FALSE)
    df <- df[!no_estimate, , drop = FALSE]
  }

  # options of every choice, in the order of the results ("all" first)
  values <- lapply(choices, function(key) choice_values(df[[key]]))
  names(values) <- choices
  options <- lapply(choices, function(key) choice_options(df[[key]], values[[key]]))
  names(options) <- choices

  switchable <- choices[lengths(options) > 1]
  fixed <- choices[lengths(options) == 1]

  groups <- lapply(switchable, function(key) {
    list(key = jsonlite::unbox(key),
         title = jsonlite::unbox(choice_title(key, labels)),
         options = options[[key]],
         labels = vapply(options[[key]], label_option, character(1),
                         labels = labels, USE.NAMES = FALSE))
  })
  # `at`: number of switchable choices before it, to keep the order of
  # `choices` in the details of a specification
  fixed <- lapply(fixed, function(key) {
    list(title = jsonlite::unbox(choice_title(key, labels)),
         label = jsonlite::unbox(label_option(options[[key]], labels)),
         at = jsonlite::unbox(sum(switchable %in% choices[seq_len(match(key, choices))])))
  })

  num_col <- function(name) {
    if (name %in% names(df) && is.numeric(df[[name]])) as.numeric(df[[name]]) else rep(NA_real_, nrow(df))
  }
  lo <- num_col("conf.low")
  hi <- num_col("conf.high")
  p <- num_col("p.value")
  n <- num_col("fit_nobs")
  has_ci <- any(is.finite(lo) & is.finite(hi))
  has_p <- any(is.finite(p))
  has_n <- any(is.finite(n))

  # one row per specification; `c` holds the (0-based) index of its option
  # in every switchable choice
  index <- lapply(switchable, function(key) match(values[[key]], options[[key]]) - 1L)
  specs <- data.frame(est = as.numeric(df$estimate))
  specs$c <- if (length(switchable) > 0) {
    lapply(seq_len(nrow(df)), function(i) vapply(index, `[[`, integer(1), i))
  } else {
    replicate(nrow(df), integer(0), simplify = FALSE)
  }
  # (jsonlite writes NA, NaN and Inf as null)
  if (has_ci) {
    specs$lo <- lo
    specs$hi <- hi
  }
  if (has_p) specs$p <- p
  if (has_n) specs$n <- n
  if ("formula" %in% names(df)) specs$f <- as.character(df$formula)

  footnote <- paste0("Created with specr ", utils::packageVersion("specr"),
                     " on ", format(Sys.Date()), ".")

  list(title = jsonlite::unbox(title),
       subtitle = jsonlite::unbox(paste0(nrow(df), if (nrow(df) == 1) " specification" else " specifications")),
       footnote = jsonlite::unbox(footnote),
       ylab = jsonlite::unbox(ylab),
       null = jsonlite::unbox(null),
       nullLabel = jsonlite::unbox(format(null)),
       desc = jsonlite::unbox(desc),
       digits = jsonlite::unbox(digits),
       hasCI = jsonlite::unbox(has_ci),
       hasP = jsonlite::unbox(has_p),
       hasN = jsonlite::unbox(has_n),
       groups = groups,
       fixed = fixed,
       specs = specs)
}

# Values of a choice as character. In subset columns (factors), NA means that
# the data were not subsetted by this variable, which setup() calls "all".
choice_values <- function(col) {
  if (is.factor(col)) {
    out <- as.character(col)
    out[is.na(out)] <- "all"
  } else {
    out <- as.character(col)
    out[is.na(out)] <- "NA"
  }
  out
}

# Options of a choice: factor levels in their order, otherwise in the order in
# which they appear. "all" (no subset) comes first, and combinations of
# subsets ("male & old") come after the single subsets they combine.
choice_options <- function(col, values) {
  if (is.factor(col)) {
    opts <- levels(col)[levels(col) %in% values]
    if ("all" %in% values) opts <- c("all", opts)
  } else {
    opts <- unique(values)
  }
  n_parts <- lengths(strsplit(opts, " & ", fixed = TRUE))
  n_parts[opts == "all"] <- 0
  opts[order(n_parts)]
}

choice_title <- function(key, labels) {
  if (!is.null(labels) && key %in% names(labels)) return(unname(labels[[key]]))
  defaults <- c(x = "Independent variable", y = "Dependent variable", model = "Model",
                controls = "Controls", subsets = "Subsets", term = "Term", data_choices = "Data")
  if (key %in% names(defaults)) unname(defaults[[key]]) else key
}

# Label of one option. Combinations ("c1 + c2", "male & old") without a label
# of their own are labelled part by part.
label_option <- function(value, labels) {
  if (is.null(labels)) return(value)
  if (value %in% names(labels)) return(unname(labels[[value]]))
  for (sep in c(" + ", " & ")) {
    if (grepl(sep, value, fixed = TRUE)) {
      parts <- strsplit(value, sep, fixed = TRUE)[[1]]
      return(paste(vapply(parts, label_option, character(1), labels = labels, USE.NAMES = FALSE),
                   collapse = sep))
    }
  }
  value
}

# The page: the template with the logic (curve.js) and the data inlined.
curve_html <- function(payload) {
  dir <- system.file("explore_curve", package = "specr")
  if (dir == "") stop("The page template of specr is missing; please reinstall specr.", call. = FALSE)
  template <- paste(readLines(file.path(dir, "template.html"), encoding = "UTF-8", warn = FALSE),
                    collapse = "\n")
  logic <- paste(readLines(file.path(dir, "curve.js"), encoding = "UTF-8", warn = FALSE),
                 collapse = "\n")

  json <- jsonlite::toJSON(payload, dataframe = "rows", digits = NA, na = "null", null = "null")
  # inside <script>, "</" and "<!--" could end the script early (e.g. in a
  # label); both escapes keep the JSON valid (jsonlite already escapes "</",
  # but this does not rely on it)
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  json <- gsub("<!--", "\\u003c!--", json, fixed = TRUE)

  html <- replace_once(template, "__SPECR_TITLE__", html_escape(payload$title))
  html <- replace_once(html, "/*__SPECR_DATA__*/", paste0("window.SPECR_CURVE = ", json, ";"))
  html <- replace_once(html, "/*__SPECR_CURVE_JS__*/", logic)
  html
}

# Replaces the one occurrence of `pattern` literally (sub() would interpret
# backslashes in the replacement).
replace_once <- function(text, pattern, replacement) {
  pos <- regexpr(pattern, text, fixed = TRUE)
  if (pos == -1) stop("Placeholder ", pattern, " not found in the page template.", call. = FALSE)
  paste0(substr(text, 1, pos - 1), replacement,
         substr(text, pos + attr(pos, "match.length"), nchar(text)))
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}
