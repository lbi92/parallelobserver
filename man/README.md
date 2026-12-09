# man/ - the help pages

The `.Rd` files here are the help pages you see with `?monitored_run` or
`help(package = "parallelobserver")`. There is one file per topic, plus
`parallelobserver-package.Rd`, the overview page (`?parallelobserver`).

Do not edit these files by hand. roxygen2 makes them from the `#'` lines
above the functions in `R/` and overwrites them on every run. To change a
help page, change the `#'` lines in `R/` and run, from the package folder:

```r
roxygen2::roxygenise()
```

This also remakes `NAMESPACE`. Commit the changed files in `man/` and
`NAMESPACE` together with the change in `R/`, because installing from
GitHub uses the files as they are and does not run roxygen2.

This README is left out of the built package (see `.Rbuildignore`).
