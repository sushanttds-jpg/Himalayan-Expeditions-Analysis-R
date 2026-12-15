# Load the project functions, and build a tiny members table with known answers.
suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
})
root <- if (file.exists("R/02_prepare.R")) "." else "../.."
for (f in list.files(file.path(root, "R"), pattern = "^0[2-5]_.*\\.R$", full.names = TRUE)) source(f)

tiny <- function() {
  members <- tibble(
    hired   = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE),
    is_8000 = c(TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  FALSE, TRUE),
    year    = c(2000,  2000,  2005,  2005,  2012,  2012,  2012,  2012),
    age     = c(25L,   28L,   35L,   62L,   65L,   NA,    30L,   30L),
    sex     = c("M",   "F",   "M",   "F",   "M",   "M",   "F",   "M"),
    success = c(TRUE,  FALSE, TRUE,  FALSE, FALSE, TRUE,  TRUE,  TRUE),
    died    = c(FALSE, FALSE, FALSE, TRUE,  FALSE, FALSE, FALSE, FALSE),
    decade  = c(2000,  2000,  2000,  2000,  2010,  2010,  2010,  2010)
  )
  list(members = members)
}

# The real data, loaded from the project root whatever directory the tests run in.
real_data <- function() load_himalaya(file.path(root, "data", "raw"))
