# Load the raw tables and add the derived columns every analysis uses.
#
# Two decisions here shape every result downstream, so they are made once:
#
# 1. "Climbers" means expedition members who were NOT hired staff. Hired staff
#    (mostly Nepali Sherpa) are analysed separately, because the members table
#    records them incompletely (see hired_staff_coverage() below).
# 2. Analysis starts in 1950, the year Nepal opened to foreign climbers. The
#    handful of pre-1950 records describe a different world.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
})

FIRST_YEAR <- 1950

load_himalaya <- function(dir = "data/raw") {
  expeditions <- read_csv(
    file.path(dir, "expeditions.csv"),
    col_types = cols(
      basecamp_date = col_date(), highpoint_date = col_date(),
      termination_date = col_date(), oxygen_used = col_logical(),
      .default = col_guess()
    )
  )
  members <- read_csv(
    file.path(dir, "members.csv"),
    col_types = cols(
      age = col_integer(), highpoint_metres = col_double(),
      death_height_metres = col_double(), injury_height_metres = col_double(),
      .default = col_guess()
    )
  )
  peaks <- read_csv(file.path(dir, "peaks.csv"), col_types = cols())

  peak_height <- select(peaks, peak_id, height_metres)

  expeditions <- expeditions |>
    filter(year >= FIRST_YEAR) |>
    left_join(peak_height, by = "peak_id") |>
    mutate(
      decade = year %/% 10 * 10,
      is_everest = peak_id == "EVER",
      is_8000 = height_metres >= 8000,
      success = grepl("^Success \\((main peak|subpeak)\\)", termination_reason)
    )

  members <- members |>
    filter(year >= FIRST_YEAR) |>
    left_join(peak_height, by = "peak_id") |>
    mutate(
      decade = year %/% 10 * 10,
      period = cut(
        year,
        breaks = seq(1950, 2020, by = 5), right = FALSE,
        labels = paste0(seq(1950, 2015, by = 5), "-", substr(seq(1954, 2019, by = 5), 3, 4))
      ),
      is_everest = peak_id == "EVER",
      is_8000 = height_metres >= 8000,
      group = if_else(hired, "Hired staff", "Climbers")
    )

  list(expeditions = expeditions, members = members, peaks = peaks)
}

# The members table lists every death but not every hired worker: early
# expeditions often recorded only the staff who went high or who died. Compare
# hired rows in `members` with the headcount in `expeditions$hired_staff`.
hired_staff_coverage <- function(d) {
  listed <- d$members |>
    filter(hired) |>
    count(decade, name = "hired_rows_in_members")

  d$expeditions |>
    group_by(decade) |>
    summarise(hired_staff_headcount = sum(hired_staff, na.rm = TRUE), .groups = "drop") |>
    left_join(listed, by = "decade") |>
    mutate(coverage = hired_rows_in_members / hired_staff_headcount)
}

# Wilson score interval for a proportion: well-behaved for rare events like
# deaths, where the normal approximation breaks down.
wilson_ci <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2)
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  tibble(estimate = p, lower = centre - half, upper = centre + half)
}
