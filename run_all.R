# Rebuild every figure and summary table from the raw data.
#   Rscript run_all.R
# Then render the full report with:
#   quarto render analysis.qmd

for (f in list.files("R", pattern = "^0[2-5]_.*\\.R$", full.names = TRUE)) source(f)

d <- load_himalaya()
md <- model_data(d)

dir.create("figures", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

figures <- list(
  "01_growth.png" = list(fig_growth(d), 9, 5),
  "02_everest_success_and_deaths.png" = list(fig_everest(d), 9, 7),
  "03_denominator_trap.png" = list(fig_denominator(d), 10, 5.6),
  "04_causes_of_death.png" = list(fig_causes(d), 9, 5.4),
  "05_oxygen_everest.png" = list(fig_oxygen(d), 10, 5.6),
  "06_deadliest_peaks.png" = list(fig_peaks(d), 9, 6.4),
  "07_model_odds_ratios.png" = list(fig_model(md), 9, 5.4),
  "08_age_and_summit_rate.png" = list(fig_age_bands(d), 9, 5.4),
  "09_women_among_climbers.png" = list(fig_women(d), 9, 5.4)
)
for (name in names(figures)) {
  f <- figures[[name]]
  save_figure(f[[1]], file.path("figures", name), width = f[[2]], height = f[[3]])
  message("figures/", name)
}

tables <- list(
  everest_by_period = everest_trend(d),
  death_rates_naive_vs_corrected = death_rates_by_group(d),
  hired_staff_coverage = hired_staff_coverage(d),
  causes_of_death = death_causes(d),
  oxygen_everest = oxygen_everest(d),
  peak_risk = peak_risk(d),
  summit_by_age_band = summit_by_age_band(d),
  women_share_by_decade = women_share_by_decade(d),
  model_evaluation = evaluate_models(md),
  model_odds_ratios_with_oxygen = odds_ratios(md),
  model_odds_ratios_without_oxygen = odds_ratios(md, FORMULAS[["+ climber and season"]])
)
for (name in names(tables)) {
  readr::write_csv(tables[[name]], file.path("outputs", paste0(name, ".csv")))
  message("outputs/", name, ".csv")
}
