# Install the R packages this project uses (run once).
#   Rscript R/00_install_packages.R
pkgs <- c(
  "dplyr", "tidyr", "readr", "forcats", "stringr", "purrr", "tibble",
  "ggplot2", "scales", "patchwork", "systemfonts",
  "broom", "knitr", "rmarkdown", "testthat"
)
# Use the package mirror R is already set up with (CI sets one with prebuilt Linux
# packages); fall back to CRAN when none is chosen.
repos <- getOption("repos")
if (is.na(repos["CRAN"]) || repos["CRAN"] == "@CRAN@") repos <- c(CRAN = "https://cloud.r-project.org")

missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = repos)

# install.packages() only warns when a package fails, so check and stop here.
failed <- setdiff(pkgs, rownames(installed.packages()))
if (length(failed)) stop("Could not install: ", paste(failed, collapse = ", "))
message("All packages installed: ", paste(pkgs, collapse = ", "))
