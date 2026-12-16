# Helpers for setup() and specr(): placeholders, missing values, terms, progress

# Fills the placeholders {x} and {y} of a template (`term` and `add_to_formula`
# in setup()) with the variables of each specification
fill_placeholders <- function(template, x, y) {

  if (length(x) == 0) return(character(0))

  unname(mapply(function(template, x, y) {
    gsub("{y}", y, gsub("{x}", x, template, fixed = TRUE), fixed = TRUE)
  }, template, x, y))
}

# Which rows are lost in which specifications because of missing values? Returns
# a logical matrix with one row per row of the data and one column for each
# distinct set of incomplete variables used in the formulas (NULL if none is)
missing_by_spec <- function(formulas, data) {

  data <- as.data.frame(data)
  incomplete <- names(data)[vapply(data, anyNA, logical(1))]
  if (length(incomplete) == 0 || length(formulas) == 0) return(NULL)

  sets <- unique(lapply(unique(as.character(formulas)), function(f) {
    sort(intersect(tryCatch(all.vars(str2lang(f)), error = function(e) character(0)), incomplete))
  }))

  do.call(cbind, lapply(sets, function(vars) {
    if (length(vars) == 0) rep(FALSE, nrow(data)) else !stats::complete.cases(data[vars])
  }))
}

# Is the extracted term an analytical choice of its own, i.e., is there more than
# one term for the same x and y (see `term` in setup())?
term_is_choice <- function(df) {

  if (!all(c("x", "y", "term") %in% names(df))) return(FALSE)

  nrow(unique(as.data.frame(df)[c("x", "y", "term")])) > nrow(unique(as.data.frame(df)[c("x", "y")]))
}

# Function that reports one step of progress via progressr (NULL if it is not
# installed). The progress ends when the calling function exits
make_progress <- function(steps, envir = parent.frame()) {

  if (steps < 1 || !requireNamespace("progressr", quietly = TRUE)) return(NULL)

  progressr::progressor(steps = steps, envir = envir)
}
