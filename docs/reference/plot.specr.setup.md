# Plot visualization of the specification setup

This function plots the "garden of forking paths" of the specification
setup: a tree that starts at the raw data and branches at every
analytical choice (model, independent variable, dependent variable,
control variables, subsets) into its options, so that every path from
the top to the bottom is one specification. It requires an object of
class `specr.setup`, usually the result of calling
[`setup()`](https://masurp.github.io/specr/reference/setup.md).

Each level of the tree is labelled with the analytical choice and its
number of options. The options are written at the nodes. On levels with
too many nodes to label them all, the options are listed below the name
of the level instead (in the circular layout, only the first group of
options is labelled).

## Usage

``` r
# S3 method for class 'specr.setup'
plot(x, layout = "dendrogram", circular = FALSE, labels = TRUE, ...)
```

## Arguments

- x:

  A `specr.setup` object, usually resulting from calling
  [`setup()`](https://masurp.github.io/specr/reference/setup.md).

- layout:

  The type of layout to create for the garden of forking path. Defaults
  to "dendrogram". See `?ggraph` for options.

- circular:

  Should the layout be transformed into a radial representation. Only
  possible for some layouts. Defaults to FALSE.

- labels:

  Logical value indicating whether the options should be written at the
  nodes. Defaults to TRUE.

- ...:

  further arguments passed to or from other methods (currently ignored).

## Value

A [ggplot](https://ggplot2.tidyverse.org/reference/ggplot.html) object
that can be customized further.

## Examples

``` r
# \donttest{
specs <- setup(data = example_data,
   x = c("x1", "x2", "x3"),
   y = c("y1", "y2"),
   model = c("lm", "glm"),
   controls = "c1",
   subsets = list(group2 = unique(example_data$group2)))

plot(specs)

plot(specs, circular = TRUE)

# }
```
