# Download the raw Himalayan Database extract (already committed in data/raw/).
#
# Source: The Himalayan Database (https://www.himalayandatabase.com/), the
# expedition archive of Elizabeth Hawley, as cleaned by Alex Cookson and
# published through TidyTuesday on 2020-09-22. Covers 1905-2019.
#
# Run this only if you want to re-fetch the files:
#   Rscript R/01_download_data.R

base_url <- paste0(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/",
  "master/data/2020/2020-09-22/"
)
files <- c("expeditions.csv", "members.csv", "peaks.csv")

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
for (f in files) {
  dest <- file.path("data/raw", f)
  download.file(paste0(base_url, f), dest, mode = "wb", quiet = TRUE)
  message("Saved ", dest, " (", format(file.size(dest), big.mark = ","), " bytes)")
}
