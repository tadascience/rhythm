# Developing rhythm

Follow the [tidyverse style guide](https://style.tidyverse.org/) for R code
and the workflows in [R Packages](https://r-pkgs.org/).

- Format R code with [Air](https://posit-dev.github.io/air/), configured in
  `air.toml`. CI checks the formatting.
- Document with roxygen2 and Markdown. Commit `man/` and `NAMESPACE` with the
  change that updates them.
- Write focused testthat tests with each function.
- Add a dependency only with the code that needs it.
- Add a line to `NEWS.md` for a change that users can see.
