# Shared chart style and one function per figure. Each figure function takes
# the prepared data and returns a ggplot, so the Quarto report and the PNG
# export (run_all.R) draw exactly the same thing.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(forcats)
  library(patchwork)
})

# --- Style ------------------------------------------------------------------

# Categorical slots validated for colour-vision deficiency (adjacent and
# all-pairs). Orange sits under 3:1 contrast on white, so every chart that
# uses it also labels its series directly.
COL <- c(
  blue = "#257de0",    # climbers / primary series
  orange = "#f47230",  # hired staff / comparison series
  grey = "#b4bcc6",    # context
  ink = "#191919",
  ink_2 = "#5f6670",
  grid = "#e7e9ec"
)
GROUP_COL <- c("Climbers" = COL[["blue"]], "Hired staff" = COL[["orange"]])

FONT <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "sans"

SOURCE_NOTE <- "Data: The Himalayan Database (Elizabeth Hawley archive), via TidyTuesday 2020. Nepal Himalaya, 1950-2019."

theme_himalaya <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = FONT) +
    theme(
      text = element_text(colour = COL[["ink"]]),
      plot.title = element_text(face = "bold", size = rel(1.3), margin = margin(b = 4)),
      plot.subtitle = element_text(colour = COL[["ink_2"]], size = rel(0.95), lineheight = 1.2, margin = margin(b = 14)),
      plot.caption = element_text(colour = COL[["ink_2"]], size = rel(0.72), hjust = 0, margin = margin(t = 12)),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = COL[["grid"]], linewidth = 0.35),
      axis.title = element_text(colour = COL[["ink_2"]], size = rel(0.85)),
      axis.text = element_text(colour = COL[["ink_2"]], size = rel(0.85)),
      axis.ticks = element_blank(),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_blank(),
      legend.text = element_text(size = rel(0.85)),
      legend.margin = margin(0, 0, 0, 0),
      strip.text = element_text(face = "bold", hjust = 0, size = rel(0.95), margin = margin(b = 8)),
      panel.spacing = unit(1.6, "lines"),
      plot.margin = margin(18, 22, 14, 18),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

pct <- function(x, acc = 1) percent(x, accuracy = acc)

save_figure <- function(plot, file, width = 9, height = 5.6) {
  ggsave(file, plot, width = width, height = height, dpi = 200, device = png, type = "cairo", bg = "white")
  invisible(file)
}

# --- 1. Growth ----------------------------------------------------------------

fig_growth <- function(d) {
  yearly <- expeditions_per_year(d) |>
    mutate(where = factor(where, levels = c("All other peaks", "Everest")))
  totals <- yearly |> group_by(year) |> summarise(n = sum(n), .groups = "drop")
  peak_year <- totals |> slice_max(n, n = 1, with_ties = FALSE)
  y2015 <- totals |> filter(year == 2015)
  y2019 <- totals |> filter(year == 2019)

  ggplot(yearly, aes(year, n, fill = where)) +
    geom_col(width = 0.78) +
    annotate("text", x = peak_year$year, y = peak_year$n + 18, label = paste0(peak_year$n, " in ", peak_year$year),
             family = FONT, size = 3.2, colour = COL[["ink"]], hjust = 1) +
    annotate("segment", x = 2015, xend = 2015, y = y2015$n + 6, yend = 448, colour = COL[["ink_2"]], linewidth = 0.3) +
    annotate("text", x = 2015, y = 452, label = "2015 earthquake", family = FONT,
             size = 3, colour = COL[["ink_2"]], vjust = 0, hjust = 0.5) +
    annotate("text", x = 2019, y = y2019$n + 10, label = "2019:\nspring\nonly", family = FONT,
             size = 2.8, colour = COL[["ink_2"]], lineheight = 0.9, vjust = 0) +
    scale_fill_manual(values = c("All other peaks" = COL[["grey"]], "Everest" = COL[["blue"]])) +
    scale_x_continuous(breaks = seq(1950, 2010, 10), expand = expansion(mult = 0.01)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.04))) +
    coord_cartesian(ylim = c(0, 475), clip = "off") +
    labs(
      title = "Himalayan climbing went from a few expeditions to hundreds a year",
      subtitle = "Expeditions to Nepal Himalaya peaks per year. Everest is a growing share, but most climbing happens elsewhere.",
      x = NULL, y = "Expeditions", caption = SOURCE_NOTE
    ) +
    theme_himalaya()
}

# --- 2. Everest: success up, deaths down -----------------------------------

fig_everest <- function(d, min_climbers = 100) {
  tr <- everest_trend(d) |>
    filter(climbers >= min_climbers) |>
    droplevels() |>
    mutate(
      wilson_ci(summits, climbers) |> rename_with(~ paste0("s_", .x)),
      wilson_ci(deaths, climbers) |> rename_with(~ paste0("d_", .x)),
      x = as.integer(period)
    )
  breaks <- seq(1, nrow(tr), by = 2)
  x_scale <- scale_x_continuous(breaks = breaks, labels = levels(tr$period)[breaks], expand = expansion(mult = 0.03))
  s_lab <- tr |> filter(period %in% c("1985-89", "2015-19"))
  d_lab <- tr |> filter(period %in% c("1980-84", "2015-19"))

  top <- ggplot(tr, aes(x)) +
    geom_ribbon(aes(ymin = s_lower, ymax = s_upper), fill = COL[["blue"]], alpha = 0.14) +
    geom_line(aes(y = s_estimate), colour = COL[["blue"]], linewidth = 0.9) +
    geom_point(aes(y = s_estimate), colour = COL[["blue"]], size = 1.9) +
    geom_text(data = s_lab, aes(y = s_estimate, label = pct(s_estimate)), family = FONT, size = 3.3,
              vjust = -1.2, colour = COL[["ink"]]) +
    x_scale +
    scale_y_continuous(labels = percent, breaks = seq(0, 0.6, 0.2), expand = expansion(mult = c(0, 0.02))) +
    coord_cartesian(ylim = c(0, 0.65)) +
    labs(x = NULL, y = NULL, subtitle = "Share of climbers who reached the summit") +
    theme_himalaya() +
    theme(plot.subtitle = element_text(face = "bold", colour = COL[["ink"]], margin = margin(b = 6)))

  bottom <- ggplot(tr, aes(x)) +
    geom_ribbon(aes(ymin = d_lower, ymax = d_upper), fill = COL[["orange"]], alpha = 0.14) +
    geom_line(aes(y = d_estimate), colour = COL[["orange"]], linewidth = 0.9) +
    geom_point(aes(y = d_estimate), colour = COL[["orange"]], size = 1.9) +
    geom_text(data = d_lab, aes(y = d_estimate, label = pct(d_estimate, 0.1)), family = FONT, size = 3.3,
              vjust = -1.6, colour = COL[["ink"]]) +
    x_scale +
    scale_y_continuous(labels = percent_format(accuracy = 1), breaks = seq(0, 0.04, 0.01), expand = expansion(mult = c(0, 0.02))) +
    coord_cartesian(ylim = c(0, 0.045)) +
    labs(x = NULL, y = NULL, subtitle = "Share of climbers who died") +
    theme_himalaya() +
    theme(plot.subtitle = element_text(face = "bold", colour = COL[["ink"]], margin = margin(b = 6)))

  (top / bottom) +
    plot_annotation(
      title = "On Everest, summit rates rose from under 1 in 10 to over half, and deaths fell",
      subtitle = "Everest climbers (excluding hired staff), in 5-year periods from 1970, the first period with 100+ climbers.\nShaded bands are 95% intervals.",
      caption = SOURCE_NOTE,
      theme = theme_himalaya()
    )
}

# --- 3. The denominator trap --------------------------------------------------

fig_denominator <- function(d) {
  rates <- death_rates_by_group(d) |> filter(decade >= 1950)
  ends <- rates |> group_by(method, group) |> slice_max(decade, n = 1) |> ungroup() |>
    mutate(nudge = if_else(group == "Climbers", 0.0045, -0.0045))
  overall <- overall_death_rates(d)
  note <- tibble(
    method = factor("Corrected: full expedition headcounts", levels = levels(rates$method)),
    decade = 1950, death_rate = 0.08,
    label = paste0("Counted properly, the gap disappears.\nOver 1950-2019, ", pct(overall$hired_rate, 0.1),
                   " of hired staff died, vs ", pct(overall$climber_rate, 0.1), " of climbers.")
  )
  peak_naive <- rates |> filter(group == "Hired staff", grepl("Naive", method)) |> slice_max(death_rate, n = 1)

  ggplot(rates, aes(decade, death_rate, colour = group)) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 2) +
    geom_text(data = ends, aes(y = death_rate + nudge, label = group), family = FONT, size = 3.2, hjust = 0,
              nudge_x = 1.6, colour = COL[["ink"]], show.legend = FALSE) +
    geom_text(data = note, aes(decade, death_rate, label = label), family = FONT, size = 3.1, hjust = 0,
              lineheight = 1.1, colour = COL[["ink"]], inherit.aes = FALSE) +
    geom_text(data = peak_naive, aes(label = paste0(pct(death_rate, 0.1), " looks deadly...")), family = FONT,
              size = 3.1, hjust = 0, nudge_x = 1.8, colour = COL[["ink"]], show.legend = FALSE) +
    facet_wrap(~method) +
    scale_colour_manual(values = GROUP_COL) +
    scale_x_continuous(breaks = seq(1950, 2010, 20), labels = function(x) paste0(x, "s"),
                       expand = expansion(add = c(2, 14))) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.08)), limits = c(0, NA)) +
    labs(
      title = "Hired staff looked several times likelier to die, until the denominator was fixed",
      subtitle = paste0(
        "Deaths per person on an expedition, by decade. The members table lists every death but only some hired staff\n",
        "(as few as 16% of them in the 1970s), so dividing by it inflates their death rate."
      ),
      x = NULL, y = "Deaths per person", caption = SOURCE_NOTE
    ) +
    theme_himalaya() +
    theme(legend.position = "none", panel.grid.major.y = element_line(colour = COL[["grid"]], linewidth = 0.35))
}

# --- 4. How people die -------------------------------------------------------

fig_causes <- function(d) {
  causes <- death_causes(d) |>
    select(group, cause, share, total) |>
    complete(group, cause, fill = list(share = 0))
  totals <- death_causes(d) |> distinct(group, total)
  order <- causes |> filter(group == "Hired staff") |> arrange(share) |> pull(cause)
  causes <- causes |> mutate(cause = factor(cause, levels = order))
  wide <- causes |> select(group, cause, share) |> pivot_wider(names_from = group, values_from = share)
  labelled <- causes |> filter(cause %in% c("Avalanche or icefall collapse", "Fall"))

  legend_labels <- setNames(
    paste0(totals$group, " (", totals$total, " deaths)"),
    totals$group
  )

  ggplot(causes, aes(share, cause)) +
    geom_segment(data = wide, aes(x = Climbers, xend = `Hired staff`, y = cause, yend = cause),
                 colour = COL[["grid"]], linewidth = 2.2, inherit.aes = FALSE) +
    geom_point(aes(colour = group), size = 3.6, stroke = 1.6, shape = 21, fill = NA) +
    geom_point(aes(colour = group), size = 3.6) +
    geom_text(data = labelled, aes(label = pct(share)), family = FONT, size = 3.3,
              vjust = -1.25, colour = COL[["ink"]]) +
    scale_colour_manual(values = GROUP_COL, labels = legend_labels) +
    scale_x_continuous(labels = percent, limits = c(0, 0.6), expand = expansion(mult = c(0.01, 0.03))) +
    labs(
      title = "More than half of hired-staff deaths were avalanches; climbers died most often in falls",
      subtitle = "Share of each group's deaths by cause, 1950-2019. A likely reason: hired staff fix ropes and carry loads,\nso they cross avalanche terrain like the Khumbu Icefall many more times per expedition than clients do.",
      x = "Share of the group's deaths", y = NULL, caption = SOURCE_NOTE
    ) +
    theme_himalaya() +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = COL[["grid"]], linewidth = 0.35)
    )
}

# --- 5. Bottled oxygen --------------------------------------------------------

fig_oxygen <- function(d) {
  ox <- oxygen_everest(d) |>
    pivot_longer(c(success_rate, death_rate), names_to = "measure", values_to = "rate") |>
    mutate(
      measure = factor(measure, levels = c("success_rate", "death_rate"),
                       labels = c("Reached the summit", "Died")),
      oxygen = factor(oxygen, levels = c("Without", "With bottled oxygen")),
      label = if_else(measure == "Died", pct(rate, 0.1), pct(rate))
    )

  n_lab <- oxygen_everest(d) |>
    group_by(subset) |>
    summarise(lab = paste0(subset[1], "\n", paste0(comma(climbers[oxygen == "Without"]), " without / ",
                                                   comma(climbers[oxygen != "Without"]), " with")), .groups = "drop")
  ox <- ox |> left_join(n_lab, by = "subset")

  ggplot(ox, aes(lab, rate, fill = oxygen)) +
    geom_col(position = position_dodge(width = 0.74), width = 0.7) +
    geom_text(aes(label = label), position = position_dodge(width = 0.74), vjust = -0.5,
              family = FONT, size = 3.2, colour = COL[["ink"]]) +
    facet_wrap(~measure, scales = "free_y") +
    scale_fill_manual(values = c("Without" = COL[["grey"]], "With bottled oxygen" = COL[["blue"]])) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.14))) +
    labs(
      title = "Bottled oxygen looks deadlier, until you compare climbers who got equally high",
      subtitle = paste0(
        "Everest climbers 1990-2019. Across everyone, oxygen users die more, because only people high on the mountain use it.\n",
        "Among climbers who reached 8,000 m, those without oxygen died at about twice the rate and rarely summited."
      ),
      x = NULL, y = NULL, caption = SOURCE_NOTE
    ) +
    theme_himalaya()
}

# --- 6. Which peaks kill -------------------------------------------------------

fig_peaks <- function(d) {
  risk <- peak_risk(d) |>
    mutate(
      label = paste0(peak_name, "  ", comma(height_metres), " m"),
      label = fct_reorder(label, estimate),
      is_everest = peak_name == "Everest"
    )

  ggplot(risk, aes(estimate, label, colour = is_everest)) +
    geom_segment(aes(x = lower, xend = upper, yend = label), linewidth = 1.6, alpha = 0.35, lineend = "round") +
    geom_point(size = 3.2) +
    geom_text(aes(x = upper, label = paste0(pct(estimate, 0.1), "   ", deaths, " of ", comma(climbers))),
              nudge_x = 0.0012, family = FONT, size = 3, colour = COL[["ink_2"]], hjust = 0) +
    scale_colour_manual(values = c(`TRUE` = COL[["blue"]], `FALSE` = "#4a525c"), guide = "none") +
    scale_x_continuous(labels = percent_format(accuracy = 1), limits = c(0, 0.064), breaks = seq(0, 0.05, 0.01), expand = expansion(mult = c(0, 0))) +
    labs(
      title = "Annapurna I has killed climbers at three times Everest's rate",
      subtitle = "Share of climbers who died, peaks with at least 1,000 climbers (hired staff excluded), 1950-2019.\nLines are 95% intervals. Everest is busy, not uniquely deadly.",
      x = "Share of climbers who died", y = NULL, caption = SOURCE_NOTE
    ) +
    coord_cartesian(clip = "off") +
    theme_himalaya() +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = COL[["grid"]], linewidth = 0.35),
      axis.text.y = element_text(colour = COL[["ink"]], size = rel(0.9))
    )
}

# --- 7. Model odds ratios -----------------------------------------------------

fig_model <- function(md) {
  keep <- c("10 years older", "Female (vs male)", "Autumn (vs spring)", "Winter or summer (vs spring)", "5 years later")
  ors <- bind_rows(
    odds_ratios(md, FORMULAS[["+ climber and season"]]) |> mutate(model = "Without oxygen in the model"),
    odds_ratios(md, FORMULAS[["+ bottled oxygen"]]) |> mutate(model = "With oxygen in the model")
  ) |>
    filter(label %in% keep) |>
    mutate(
      label = factor(label, levels = rev(keep)),
      model = factor(model, levels = c("Without oxygen in the model", "With oxygen in the model"))
    )
  dodge <- position_dodge(width = 0.55)

  ggplot(ors, aes(odds_ratio, label, colour = model)) +
    geom_vline(xintercept = 1, colour = COL[["ink_2"]], linewidth = 0.4) +
    geom_linerange(aes(xmin = conf.low, xmax = conf.high), position = dodge, linewidth = 1.4, alpha = 0.45) +
    geom_point(position = dodge, size = 3) +
    scale_colour_manual(values = c(COL[["blue"]], COL[["orange"]])) +
    scale_x_log10(breaks = c(0.25, 0.5, 0.75, 1, 1.5, 2), labels = c("0.25x", "0.5x", "0.75x", "1x", "1.5x", "2x")) +
    annotate("text", x = 0.97, y = 5.75, label = "<- lower odds of summiting", hjust = 1, family = FONT, size = 3, colour = COL[["ink_2"]]) +
    annotate("text", x = 1.03, y = 5.75, label = "higher odds ->", hjust = 0, family = FONT, size = 3, colour = COL[["ink_2"]]) +
    coord_cartesian(clip = "off") +
    labs(
      title = "Age and season move the odds of summiting more than sex does",
      subtitle = paste0(
        "Odds ratios for reaching the summit, logistic regression on climbers attempting 8,000 m peaks, 1990-2019,\n",
        "also adjusted for the peak. Bottled oxygen itself (about 26x) is left off the scale. Lines are 95% intervals."
      ),
      x = "Odds ratio (log scale)", y = NULL, caption = SOURCE_NOTE
    ) +
    theme_himalaya() +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = COL[["grid"]], linewidth = 0.35),
      axis.text.y = element_text(colour = COL[["ink"]], size = rel(0.95))
    )
}

# --- 8. Age and summit rate --------------------------------------------------------

fig_age_bands <- function(d) {
  ag <- summit_by_age_band(d)
  prime <- ag |> filter(age_band %in% c("20-29", "30-39", "40-49"))
  oldest <- ag |> filter(age_band == "60+")
  prime_rate <- sum(prime$summits) / sum(prime$climbers)

  ggplot(ag, aes(age_band, summit_rate)) +
    geom_hline(yintercept = prime_rate, colour = COL[["grey"]], linetype = "dashed") +
    geom_linerange(aes(ymin = lower, ymax = upper), colour = COL[["blue"]], linewidth = 1.1) +
    geom_point(colour = COL[["blue"]], size = 3) +
    geom_text(aes(label = pct(summit_rate)), family = FONT, size = 3.4, hjust = -0.4,
              colour = COL[["ink"]]) +
    geom_text(aes(y = 0, label = paste0("n = ", comma(climbers))), family = FONT, size = 3,
              vjust = -0.6, colour = COL[["ink_2"]]) +
    annotate("text", x = 6.45, y = prime_rate, label = "ages 20-49", family = FONT, size = 3,
             vjust = -0.7, hjust = 1, colour = COL[["ink_2"]]) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.04))) +
    coord_cartesian(ylim = c(0, 0.62)) +
    labs(
      title = paste0("Summit odds hold at about ", pct(prime_rate), " until 50, then fall to ",
                     pct(oldest$summit_rate), " for climbers over 60"),
      subtitle = paste0(
        "Share of climbers who reached the summit of an 8,000 m peak, 1990-2019, by age. Bars are 95% intervals.\n",
        "The 14-19 group is small (", ag$climbers[1], " climbers), hence the wide interval."
      ),
      x = "Age when climbing", y = NULL, caption = SOURCE_NOTE
    ) +
    theme_himalaya()
}

# --- 9. Women among climbers -------------------------------------------------------

fig_women <- function(d) {
  w <- women_share_by_decade(d) |> mutate(label = paste0(decade, "s"))
  first <- w[1, ]
  last <- w[nrow(w), ]

  ggplot(w, aes(decade, women_share)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), fill = COL[["blue"]], alpha = 0.14) +
    geom_line(colour = COL[["blue"]], linewidth = 0.9) +
    geom_point(colour = COL[["blue"]], size = 2.4) +
    geom_text(data = rbind(first, last), aes(label = pct(women_share)), family = FONT, size = 3.4,
              vjust = -1.3, colour = COL[["ink"]]) +
    scale_x_continuous(breaks = w$decade, labels = w$label) +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.04))) +
    coord_cartesian(ylim = c(0, 0.2)) +
    labs(
      title = paste0("Women were ", pct(first$women_share), " of climbers in the ", first$decade,
                     "s and ", pct(last$women_share), " in the ", last$decade, "s"),
      subtitle = "Share of climbers (excluding hired staff) who are women, by decade, all peaks. Shaded band is a 95% interval.",
      x = NULL, y = NULL, caption = SOURCE_NOTE
    ) +
    theme_himalaya()
}

