# Install the R packages this project uses (run once).
#   Rscript R/00_install_packages.R
pkgs <- c(
  "dplyr", "tidyr", "readr", "forcats", "stringr", "purrr", "tibble",
  "ggplot2", "scales", "patchwork", "systemfonts",
  "broom", "knitr", "rmarkdown", "testthat"
)
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
message("All packages installed: ", paste(pkgs, collapse = ", "))
