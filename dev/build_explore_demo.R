# ============================================================================
# Demo page of explore_curve() for the website.
#
# Writes pkgdown/assets/explore-curve-demo.html, which pkgdown copies to the
# root of the site (docs/explore-curve-demo.html). The article
# vignettes/articles/explore-curve.Rmd embeds it in an iframe.
#
# Rerun after changes to explore_curve() or its page template, then rebuild
# the site. Run from the package root:  Rscript dev/build_explore_demo.R
# ============================================================================

devtools::load_all(quiet = TRUE)

# the specifications of vignette("custom-plot")
specs <- setup(data = example_data,
               y = c("y1", "y2"),
               x = c("x1", "x2"),
               model = "lm",
               controls = c("c1", "c2"),
               subsets = list(group1 = c("young", "middle", "old"),
                              group2 = c("female", "male")))
results <- specr(specs)

explore_curve(results,
              title = "Specification curve of the example data",
              file = file.path("pkgdown", "assets", "explore-curve-demo.html"),
              open = FALSE)
message("Wrote pkgdown/assets/explore-curve-demo.html (", nrow(results$data), " specifications)")
