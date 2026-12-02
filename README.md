# Maximizing Expected Win Probability in the NFL

An analysis of NFL coaches' decision making using logistic regression.

Bachelor thesis in statistics (STAH11) at Lund University, 2026.
Author Frederik Nielsen. Supervisor Timo Vilkas.

## About the project

The project builds a simple and interpretable decision model for two common coaching decisions in the NFL.

1. **Fourth down.** Go for it, punt or kick a field goal.
2. **After a touchdown.** Kick the extra point (PAT) or go for two (2PT).

A logistic regression model estimates the win probability (WP) of the team with the ball from the game state. For every decision, the possible outcomes are turned into counterfactual "after-states". The expected win probability (EWP) of each choice is then the probability weighted average of WP over those after-states. The model recommends the choice with the highest EWP, and the gap between that choice and the coach's actual choice is called regret.

## Data

Public NFL play-by-play data from [nflverse](https://nflverse.nflverse.com/), loaded with the `nflreadr` package.

| Part | Training seasons | Test seasons |
|---|---|---|
| WP model, FG model, fourth down | 2010–2022 | 2023–2024 |
| PAT / 2PT | 2015–2022 | 2023–2024 |

PAT and 2PT start in 2015 because the NFL moved the extra point kick back to the 15 yard line that year.

## Method

- **WP model.** Logistic regression with field position, down, yards to go, score difference and time remaining. Time is modeled with natural splines (df = 4) and interacts with score difference.
- **FG model.** Logistic regression of make probability on kick distance (yard line + 18), adjusted with a team and season kicker factor.
- **Go model.** League conversion rates on fourth down, grouped by field position and yards to go.
- **Punt model.** LOESS model for where the opponent starts after a punt.
- **PAT and 2PT.** League average success rates.
- **Decision rules.** No field goals beyond 70 yards or below a 15% make probability (except in the last 20 seconds), and no punts inside the opponent's 30 yard line.

## Results (test seasons 2023–2024)

- The WP model had AUC 0.846 and Brier score 0.161, with good calibration overall.
- Field goals dominate when in range, punts dominate outside field goal range, and going for it becomes more common on short yardage and late in close games.
- Coaches disagreed with the model on 19.7% of fourth downs, with an average cost of 1.08 percentage points in EWP.
- After touchdowns the disagreement was about 50%, but the cost was small (about 0.4% even in the most extreme cases).

## Repository contents

- `Ny_kod.R` contains all code, from data loading to models, evaluation, heatmaps and tables.
- `Link to thesis on Lund University student papers site: https://lup.lub.lu.se/student-papers/search/publication/9222176 

## How to run

Install the packages in R.

```r
install.packages(c("nflreadr", "dplyr", "ggplot2", "pROC", "car"))
```

Then run `Ny_kod.R` from top to bottom. The `splines` package comes with base R. The script downloads the data itself, so the first run needs an internet connection and can take a few minutes.

## Keywords

NFL, win probability, expected win probability, logistic regression, counterfactual after-states, regret, decision charts
