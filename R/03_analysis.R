# Summary tables behind each figure. Every number quoted in the report comes
# from one of these functions, so the text cannot drift from the data.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

# --- 1. Growth -------------------------------------------------------------

expeditions_per_year <- function(d) {
  d$expeditions |>
    count(year, is_everest) |>
    complete(year = FIRST_YEAR:2019, is_everest, fill = list(n = 0)) |>
    mutate(where = if_else(is_everest, "Everest", "All other peaks"))
}

# --- 2. Everest: success and death over time --------------------------------

everest_trend <- function(d) {
  d$members |>
    filter(is_everest, !hired) |>
    group_by(period) |>
    summarise(
      climbers = n(),
      summits = sum(success),
      deaths = sum(died),
      .groups = "drop"
    ) |>
    mutate(
      success_rate = summits / climbers,
      death_rate = deaths / climbers
    )
}

# --- 3. The denominator trap: hired staff vs climbers ------------------------

# Naive: both numerator and denominator from the members table.
# Corrected: deaths over the full headcounts recorded per expedition.
death_rates_by_group <- function(d) {
  naive <- d$members |>
    group_by(decade, group) |>
    summarise(people = n(), deaths = sum(died), .groups = "drop") |>
    mutate(method = "Naive: members table only")

  corrected <- d$expeditions |>
    group_by(decade) |>
    summarise(
      Climbers = sum(members, na.rm = TRUE),
      `Hired staff` = sum(hired_staff, na.rm = TRUE),
      climber_deaths = sum(member_deaths, na.rm = TRUE),
      hired_deaths = sum(hired_staff_deaths, na.rm = TRUE),
      .groups = "drop"
    ) |>
    transmute(
      decade,
      people_Climbers = Climbers, `people_Hired staff` = `Hired staff`,
      deaths_Climbers = climber_deaths, `deaths_Hired staff` = hired_deaths
    ) |>
    pivot_longer(-decade, names_to = c(".value", "group"), names_sep = "_") |>
    mutate(method = "Corrected: full expedition headcounts")

  bind_rows(naive, corrected) |>
    mutate(
      death_rate = deaths / people,
      method = factor(method, levels = c(
        "Naive: members table only", "Corrected: full expedition headcounts"
      ))
    )
}

overall_death_rates <- function(d) {
  d$expeditions |>
    summarise(
      climber_rate = sum(member_deaths) / sum(members),
      hired_rate = sum(hired_staff_deaths) / sum(hired_staff),
      climber_deaths = sum(member_deaths),
      hired_deaths = sum(hired_staff_deaths)
    )
}

# --- 4. How people die ------------------------------------------------------

death_causes <- function(d, top = 6) {
  deaths <- d$members |>
    filter(died) |>
    mutate(cause = case_when(
      death_cause %in% c("Avalanche", "Icefall collapse") ~ "Avalanche or icefall collapse",
      death_cause %in% c("AMS", "Exhaustion", "Exposure / frostbite") ~ "Altitude, exhaustion or cold",
      death_cause == "Fall" ~ "Fall",
      death_cause %in% c("Illness (non-AMS)") ~ "Illness (non-altitude)",
      death_cause %in% c("Falling rock / ice", "Crevasse") ~ "Rockfall, icefall or crevasse",
      death_cause == "Disappearance (unexplained)" ~ "Disappeared",
      TRUE ~ "Other or unknown"
    ))

  deaths |>
    count(group, cause) |>
    group_by(group) |>
    mutate(share = n / sum(n), total = sum(n)) |>
    ungroup()
}

# --- 5. Bottled oxygen on Everest --------------------------------------------

# Climbers usually start breathing bottled oxygen high on summit day, so
# anyone who turned back low never "used oxygen". Comparing everyone therefore
# flatters oxygen on success and penalises it on deaths. Restricting to
# climbers who reached at least 8,000 m compares people at the same point.
oxygen_everest <- function(d, since = 1990, threshold = 8000) {
  ev <- d$members |>
    filter(is_everest, !hired, year >= since)

  bind_rows(
    ev |> mutate(subset = "All climbers"),
    ev |> filter(highpoint_metres >= threshold) |>
      mutate(subset = paste0("Reached ", format(threshold, big.mark = ","), " m or higher"))
  ) |>
    mutate(oxygen = if_else(oxygen_used, "With bottled oxygen", "Without")) |>
    group_by(subset, oxygen) |>
    summarise(climbers = n(), summits = sum(success), deaths = sum(died), .groups = "drop") |>
    mutate(success_rate = summits / climbers, death_rate = deaths / climbers)
}

highpoint_missing_everest <- function(d, since = 1990) {
  d$members |>
    filter(is_everest, !hired, year >= since) |>
    group_by(success) |>
    summarise(missing = mean(is.na(highpoint_metres)), .groups = "drop")
}

# --- 6. Which peaks kill ----------------------------------------------------

peak_risk <- function(d, min_climbers = 1000) {
  d$members |>
    filter(!hired) |>
    group_by(peak_name, height_metres) |>
    summarise(climbers = n(), deaths = sum(died), summits = sum(success), .groups = "drop") |>
    filter(climbers >= min_climbers) |>
    mutate(wilson_ci(deaths, climbers), success_rate = summits / climbers) |>
    arrange(desc(estimate))
}

# --- 7. Age: who summits ---------------------------------------------------------

# Climbers (not hired staff) on 8,000 m peaks, 1990 onwards, the same group the
# model in R/04_model.R uses. Age is missing for under 3% of climbers; those are dropped.
summit_by_age_band <- function(d, since = 1990) {
  d$members |>
    filter(!hired, is_8000, year >= since, !is.na(age), age >= 14) |>
    mutate(age_band = cut(
      age,
      breaks = c(13, 19, 29, 39, 49, 59, Inf),
      labels = c("14-19", "20-29", "30-39", "40-49", "50-59", "60+")
    )) |>
    group_by(age_band) |>
    summarise(climbers = n(), summits = sum(success), deaths = sum(died), .groups = "drop") |>
    mutate(
      wilson_ci(summits, climbers),   # adds estimate, lower, upper for the summit rate
      death_rate = deaths / climbers
    ) |>
    rename(summit_rate = estimate)
}

# --- 8. Women among climbers -------------------------------------------------------

# Share of climbers (not hired staff) who are women, by decade. Two rows have no
# recorded sex and are left out.
women_share_by_decade <- function(d) {
  d$members |>
    filter(!hired, sex %in% c("F", "M")) |>
    group_by(decade) |>
    summarise(climbers = n(), women = sum(sex == "F"), .groups = "drop") |>
    mutate(wilson_ci(women, climbers)) |>
    rename(women_share = estimate)
}

