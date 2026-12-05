# What predicts reaching the summit of an 8,000 m peak?
#
# Logistic regression on individual climbers (not hired staff), 1990-2019.
# Two jobs, kept separate:
#   * Explanation: odds ratios from a model fitted on all years.
#   * Prediction: fit on 1990-2014, score on 2015-2019 (a time split, so the
#     model never sees the future), compared with simpler baselines.
#
# This is associational. Oxygen in particular is partly a *consequence* of
# getting high (you put the mask on for the summit push), so its odds ratio
# overstates what a bottle would do for any one climber.

suppressPackageStartupMessages({
  library(dplyr)
  library(forcats)
  library(broom)
})

model_data <- function(d, since = 1990, min_peak_climbers = 300) {
  d$members |>
    filter(!hired, is_8000, year >= since, !is.na(age), age >= 14, sex %in% c("F", "M")) |>
    mutate(
      peak = fct_lump_min(peak_name, min = min_peak_climbers, other_level = "Other 8,000 m peaks"),
      peak = fct_relevel(peak, "Everest"),
      season = fct_relevel(fct_other(season, keep = c("Spring", "Autumn"), other_level = "Winter or summer"), "Spring"),
      sex = fct_recode(factor(sex), Female = "F", Male = "M"),
      sex = fct_relevel(sex, "Male"),
      age_10 = (age - 40) / 10,     # per decade of age, centred at 40
      year_5 = (year - 2005) / 5    # per 5 years, centred at 2005
    )
}

# Rank-based AUC (Mann-Whitney): probability a random summiter is scored above
# a random non-summiter.
auc <- function(prob, outcome) {
  r <- rank(prob)
  n_pos <- sum(outcome)
  n_neg <- sum(!outcome)
  (sum(r[outcome]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

FORMULAS <- list(
  "Peak and year only" = success ~ peak + year_5,
  "+ climber and season" = success ~ peak + year_5 + age_10 + sex + season,
  "+ bottled oxygen" = success ~ peak + year_5 + age_10 + sex + season + oxygen_used
)

evaluate_models <- function(md, test_from = 2015, drop_test_years = integer()) {
  train <- filter(md, year < test_from)
  test <- filter(md, year >= test_from, !year %in% drop_test_years)
  base_rate <- mean(train$success)

  rows <- lapply(names(FORMULAS), function(nm) {
    fit <- glm(FORMULAS[[nm]], family = binomial(), data = train)
    p <- predict(fit, newdata = test, type = "response")
    tibble(
      model = nm,
      auc = auc(p, test$success),
      brier = mean((p - test$success)^2),
      accuracy = mean((p >= 0.5) == test$success)
    )
  })

  bind_rows(
    tibble(
      model = "Guess the training summit rate",
      auc = 0.5,
      brier = mean((base_rate - test$success)^2),
      accuracy = mean((base_rate >= 0.5) == test$success)
    ),
    bind_rows(rows)
  ) |>
    mutate(n_train = nrow(train), n_test = nrow(test))
}

# Odds ratios from the model with and without oxygen, so the reader can see
# how much the climber-level effects move once oxygen is accounted for.
# 95% Wald intervals: with ~30k rows they match profile-likelihood intervals
# to the second decimal and are far quicker.
odds_ratios <- function(md, formula = FORMULAS[["+ bottled oxygen"]]) {
  fit <- glm(formula, family = binomial(), data = md)
  tidy(fit) |>
    filter(term != "(Intercept)") |>
    mutate(
      odds_ratio = exp(estimate),
      conf.low = exp(estimate - 1.96 * std.error),
      conf.high = exp(estimate + 1.96 * std.error),
      block = case_when(
        startsWith(term, "peak") ~ "Peak (vs Everest)",
        TRUE ~ "Climber and conditions"
      ),
      label = case_when(
        term == "oxygen_usedTRUE" ~ "Used bottled oxygen",
        term == "age_10" ~ "10 years older",
        term == "sexFemale" ~ "Female (vs male)",
        term == "seasonAutumn" ~ "Autumn (vs spring)",
        term == "seasonWinter or summer" ~ "Winter or summer (vs spring)",
        term == "year_5" ~ "5 years later",
        TRUE ~ sub("^peak", "", term)
      )
    )
}
