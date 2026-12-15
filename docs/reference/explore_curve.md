# Explore the specification curve interactively

Writes the results of a specification curve analysis to a self-contained
HTML page and opens it in the web browser. The page shows the
specification curve and the panel of analytical choices below it (as
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) does), but
every option of every analytical choice can be switched on and off: the
curve then only contains the specifications that use the selected
options, and the summary below the curve (number of specifications,
median estimate, share of positive, non-significant and negative
estimates) is updated accordingly. Hovering over the curve (or using the
arrow keys) shows the details of each specification.

This makes it easy to see which analytical choices drive the results,
e.g., whether the curve only turns significant for one dependent
variable or within one subset.

## Usage

``` r
explore_curve(
  x,
  choices = c("x", "y", "model", "controls", "subsets"),
  labels = NULL,
  null = 0,
  desc = FALSE,
  title = "Specification curve",
  ylab = "Estimate",
  digits = 3,
  file = NULL,
  open = interactive()
)
```

## Arguments

- x:

  A `specr.object` (the result of
  [`specr()`](https://masurp.github.io/specr/reference/specr.md)) or a
  data frame with the results (e.g., a filtered `as_tibble(results)`).
  It needs a column `estimate` and one column for each analytical
  choice.

- choices:

  A vector specifying which analytical choices can be switched on and
  off. By default, all choices of
  [`setup()`](https://masurp.github.io/specr/reference/setup.md) (`"x"`,
  `"y"`, `"model"`, `"controls"`, `"subsets"`) that are present in the
  results. You can also use the columns of single subset variables
  (e.g., `"group1"`). Choices with only one option are listed in the
  details of each specification, but not shown as a row of the choice
  panel.

- labels:

  An optional named character vector with labels for the options and
  choices, e.g.
  `c(x1 = "Media use", y1 = "Well-being", subsets = "Age group")`. Names
  are the values in the results. Combinations of control variables
  (e.g., `"c1 + c2"`) and subsets (e.g., `"male & old"`) are labelled
  part by part, unless they have a label of their own.

- null:

  Indicates what value represents the null hypothesis (defaults to
  zero). As in
  [`plot.specr.object()`](https://masurp.github.io/specr/reference/plot.specr.object.md),
  estimates whose confidence interval lies above `null` are shown in
  blue, those whose interval lies below `null` in red, all others in
  grey.

- desc:

  Logical value indicating whether the curve should be arranged in
  descending order. Defaults to `FALSE`.

- title:

  Title of the page.

- ylab:

  Label of the y-axis.

- digits:

  Number of decimals for the estimates shown on the page.

- file:

  Path of the HTML file to write. By default, a temporary file (which is
  deleted at the end of the R session). Give a path to keep the page,
  e.g. to share it: it needs no internet connection and no other files.

- open:

  Logical value indicating whether the page should be opened in the web
  browser. Defaults to `TRUE` in interactive sessions.

## Value

The path of the written HTML file (invisibly).

## Details

The page can be adapted through its address: e.g.,
`file.html?x=x1,x2&controls=c1` opens it with only these options
switched on, `?hl=12` highlights the 12th specification, `?dark` or
`?light` choose the background (by default, it follows the system), and
`?compact` hides title and footnote (e.g., for presentations).

Within the page, click an option to switch it on or off, and shift-click
or double-click an option to keep only this option of its choice.

## See also

[`plot.specr.object()`](https://masurp.github.io/specr/reference/plot.specr.object.md)
for the static version of the plot.

## Examples

``` r
# Setup specifications
specs <- setup(data = example_data,
               y = c("y1", "y2"),
               x = c("x1", "x2"),
               model = "lm",
               controls = c("c1", "c2"),
               subsets = list(group1 = unique(example_data$group1)))

# Run analysis
results <- specr(specs)

# Write the interactive curve to a temporary file and open it
page <- explore_curve(results, open = FALSE)
if (interactive()) utils::browseURL(page)

# With labels and fewer choices
explore_curve(results,
              choices = c("x", "y", "subsets"),
              labels = c(x1 = "Media use", x2 = "Social media use"),
              open = FALSE)
```
