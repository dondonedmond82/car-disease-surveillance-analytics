# Install the R packages used by the project (run once):
#   Rscript install.R
pkgs <- c("shiny", "bslib", "plotly", "DT", "dplyr", "tidyr", "readr", "yaml",
          "DBI", "RSQLite", "httr2", "rmarkdown", "knitr", "ggplot2", "testthat")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
message("All packages are installed.")
