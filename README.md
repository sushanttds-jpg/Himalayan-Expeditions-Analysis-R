# Who summits, who dies, and why

[![CI](https://github.com/sushanttds-jpg/Himalayan-Expeditions-Analysis-R/actions/workflows/ci.yml/badge.svg)](https://github.com/sushanttds-jpg/Himalayan-Expeditions-Analysis-R/actions)

**70 years of Himalayan expedition records, analysed in R.**

Nepal has eight of the world's fourteen 8,000 m peaks. This project uses the Himalayan Database, Elizabeth Hawley's archive of nearly every expedition in the Nepal Himalaya, to answer three questions: has climbing become safer, who carries the risk, and what predicts reaching the summit.

**[Read the full report →](docs/index.html)** (rendered with Quarto; every number in it is computed from the data, none typed by hand)

![Everest summit and death rates over time](figures/02_everest_success_and_deaths.png)

## Findings

**1. On Everest, success went up and deaths went down at the same time.** In 1985-89, 6% of Everest climbers reached the top; in 2015-19, 54% did. Over the same span the death rate fell from 2.5% (1980-84) to 0.9%.

**2. The obvious analysis says hired staff die far more often than clients. It's wrong.** The `members` table lists every death but, before 2000, only a fraction of hired staff (16% of them in the 1970s). Dividing by it gives a 1970s hired-staff death rate of 16.9%. Using the full headcounts from the `expeditions` table, 1.1% of hired staff died over 1950-2019, against 1.3% of climbers.

![The denominator trap](figures/03_denominator_trap.png)

**3. Hired staff and climbers die differently.** 54% of hired-staff deaths were avalanches or icefall collapses, against 27% for climbers, who die more often in falls. The data has no measure of time spent in danger, so per-person rates likely understate the risk of the job.

**4. Bottled oxygen looks deadlier, until you compare like with like.** Across all Everest climbers since 1990, oxygen users died more often (1.4% vs 0.7%), only because they were the ones who got high. Among climbers who reached 8,000 m, those **without** oxygen died at twice the rate (2.8% vs 1.4%) and summited far less often (29% vs 79%).

![Oxygen on Everest](figures/05_oxygen_everest.png)

**5. Everest isn't the deadliest mountain.** Per climber, Annapurna I (3.8%) has been about three times as deadly as Everest (1.2%).

**6. Age and season matter more than sex.** In a logistic regression on 27,729 climbers attempting 8,000 m peaks (1990-2019), each extra 10 years of age cuts the odds of summiting by about 19%, and autumn odds are about 19% lower than spring (model without oxygen; with it, 22% and 32%). Women and men summit at essentially the same rate. Adding oxygen to the model shrinks the improvement over time from 1.32x to 1.13x per 5 years: much of the progress is oxygen.

**7. Who you are predicts a summit only weakly.** Trained on 1990-2014 and tested on 2015-2019, a model using peak, year, age, sex and season reaches an AUC of only 0.62 (0.63 with the 2015 earthquake season left out). Adding oxygen use pushes it to 0.87, but that partly cheats, because oxygen use is recorded after the fact and depends on getting high.

**8. Summit odds hold steady until 50, then fall.** Among 27,729 climbers on 8,000 m peaks (1990-2019), 36-37% of climbers in their twenties, thirties and forties summited, against 32% in their fifties and 25% over 60. The over-60s also had the highest death rate (1.7%, against 1.2% in their thirties). This is a plain comparison by age; the regression in finding 6 separates age from peak and season.

![Summit rate by age](figures/08_age_and_summit_rate.png)

**9. Women went from 3% of climbers in the 1950s to 16% in the 2010s.** The share rose every decade after the 1960s (2,732 women among 16,644 climbers in the 2010s). It counts who was on the mountain, not who summited.

All nine charts are in [`figures/`](figures/) and the tables behind them in [`outputs/`](outputs/).

## How it's built

```
├── R/
│   ├── 00_install_packages.R   one-time setup
│   ├── 01_download_data.R      re-fetch the raw CSVs (already committed)
│   ├── 02_prepare.R            load, filter to 1950+, derive columns, Wilson intervals
│   ├── 03_analysis.R           one function per question, each returns a tidy table (incl. age bands, women's share)
│   ├── 04_model.R              logistic regression, odds ratios, out-of-time evaluation
│   └── 05_figures.R            shared ggplot theme and one function per chart
├── run_all.R                   rebuilds figures/ and outputs/
├── analysis.qmd                the report (Quarto), renders to docs/index.html
├── tests/                      testthat tests on a tiny table with known answers
├── data/raw/                   expeditions.csv, members.csv, peaks.csv
├── figures/                    PNG charts used here and in the report
├── outputs/                    CSV tables behind every chart
└── docs/                       rendered report (for GitHub Pages)
```

The report and the PNGs call the same figure functions, so they can't disagree. Numbers in the report text are inline R, not typed.

**Tools:** R 4.3, tidyverse (dplyr, tidyr, readr, forcats), ggplot2 + patchwork, broom, testthat, Quarto.

## Run it yourself

```bash
Rscript R/00_install_packages.R
Rscript run_all.R
quarto render analysis.qmd --output-dir docs
Rscript tests/testthat.R    # optional: runs the 21 tests
```

The whole pipeline, charts and report, rebuilds from the raw data in under 20 seconds.

## Limitations

- **Records, not measurements.** Everything comes from interviews with expedition leaders; some summit claims are disputed.
- **Missing high points.** The highest point reached is missing for 44% of Everest climbers who didn't summit, which limits the oxygen comparison.
- **No exposure data,** so death rates can't be converted into risk per hour on the mountain.
- **Ends after spring 2019,** before the pandemic closures and the record seasons since.
- **Associations, not causes.** Climbers who choose oxygen, spring or a particular peak differ in ways the data doesn't capture.

## Data

[The Himalayan Database](https://www.himalayandatabase.com/), the expedition archive of Elizabeth Hawley, via [TidyTuesday 2020-09-22](https://github.com/rfordatascience/tidytuesday/tree/master/data/2020/2020-09-22) (cleaned by Alex Cookson). Code is MIT licensed.
