RQ3 Part 3: Renewed Complaints, Predicted Rates, and Robustness Checks
================

Parts 1 and 2 (`rq3_analysis.Rmd`, `rq3_models.Rmd`) compared how
quickly and in what way heat complaints were closed across neighborhood
income groups. This file extends that work in four directions:

1.  **Renewed complaints.** A fast closure does not show that the heat
    came back. We ask how often another heat complaint came from the
    same building soon after a complaint was closed.
2.  **Predicted rates.** We convert the adjusted logistic models into
    predicted percentages for each income group, which are easier to
    read than odds ratios.
3.  **Neighborhood-level models.** Complaints from the same building and
    neighborhood are not independent. We refit the main comparisons with
    one observation per ZCTA and season.
4.  **Sensitivity checks.** We use poverty rate instead of income, drop
    closing messages without an inspection result, refit the
    closure-time model by season and for earlier seasons only, and check
    whether very cold days change the picture.

The results are saved as small CSV files in `data/processed/` and read
by the RQ3 page of the website. Fitting the models takes several
minutes.

``` r
library(tidyverse)
library(lubridate)
library(broom)
library(modelr)

knitr::opts_chunk$set(
  message = FALSE, warning = FALSE,
  fig.width = 8, fig.height = 5, out.width = "90%")

theme_set(theme_minimal() + theme(legend.position = "bottom"))

processed_dir = "data/processed"

closed_flags = c("ok", "zero", "over 1 year")

rq3_df = read_rds(file.path(processed_dir, "rq3_analysis.rds"))

nrow(rq3_df)
```

    ## [1] 1484130

## 1. Renewed complaints

### Definition

For each closed complaint with a building ID (BBL), we find the next
HEAT/HOT WATER complaint created at the same BBL after the closing time.
A complaint is **renewed within 14 days** if that next complaint was
created within 14 days of closure. We also use 7 and 30 days.

Our data contain heating-season complaints only (October 1 to May 31),
so a later complaint can only be observed until May 31. A closed
complaint is therefore included for a given window only if the whole
window ends by May 31 of its season; otherwise a renewal could be
missed.

To find the next complaint efficiently, closure times and creation times
are stacked in one table, sorted by building and time, and each closure
takes the first creation time that follows it. When a creation and a
closure happen at the same moment, the creation is placed first, so it
does not count as coming after the closure.

``` r
creations =
  rq3_df |>
  filter(!is.na(bbl)) |>
  transmute(bbl, time = created, is_close = FALSE, next_create = created, unique_key = NA_character_)

closures =
  rq3_df |>
  filter(!is.na(bbl), flag %in% closed_flags) |>
  transmute(bbl, time = closed, is_close = TRUE, next_create = as_datetime(NA), unique_key)

next_complaint =
  bind_rows(creations, closures) |>
  arrange(bbl, time, is_close) |>
  group_by(bbl) |>
  fill(next_create, .direction = "up") |>
  ungroup() |>
  filter(is_close) |>
  select(unique_key, next_create)

stopifnot(n_distinct(next_complaint$unique_key) == nrow(next_complaint))

rm(creations, closures)
```

``` r
repeat_df =
  rq3_df |>
  left_join(next_complaint, by = "unique_key") |>
  mutate(
    days_to_next = as.numeric(difftime(next_create, closed, units = "days")),
    season_end = ymd_hms(str_c(as.numeric(str_sub(season, 1, 4)) + 1, "-06-01 00:00:00")),
    base_ok = flag %in% closed_flags & !is.na(bbl),
    repeat_7d = if_else(
      base_ok & closed + days(7) <= season_end,
      as.numeric(!is.na(days_to_next) & days_to_next <= 7), NA_real_),
    repeat_14d = if_else(
      base_ok & closed + days(14) <= season_end,
      as.numeric(!is.na(days_to_next) & days_to_next <= 14), NA_real_),
    repeat_30d = if_else(
      base_ok & closed + days(30) <= season_end,
      as.numeric(!is.na(days_to_next) & days_to_next <= 30), NA_real_))

stopifnot(nrow(repeat_df) == nrow(rq3_df))

rm(next_complaint)
```

### Sample

``` r
renewed_counts =
  tibble(
    window = c(7, 14, 30),
    closed_with_bbl = sum(repeat_df$base_ok),
    included = c(
      sum(!is.na(repeat_df$repeat_7d)),
      sum(!is.na(repeat_df$repeat_14d)),
      sum(!is.na(repeat_df$repeat_30d)))) |>
  mutate(excluded_window = closed_with_bbl - included)

renewed_counts |>
  knitr::kable(format.args = list(big.mark = ","))
```

| window | closed_with_bbl |  included | excluded_window |
|-------:|----------------:|----------:|----------------:|
|      7 |       1,461,627 | 1,451,933 |           9,694 |
|     14 |       1,461,627 | 1,444,038 |          17,589 |
|     30 |       1,461,627 | 1,415,408 |          46,219 |

``` r
write_csv(renewed_counts, file.path(processed_dir, "rq3_repeat_counts.csv"))
```

### Renewed complaints by income group and closure type

``` r
renewed_summary =
  repeat_df |>
  filter(!is.na(income_q), !is.na(repeat_14d)) |>
  group_by(income_q) |>
  summarize(
    n_14d = n(),
    repeat_7d = mean(repeat_7d, na.rm = TRUE),
    repeat_14d = mean(repeat_14d),
    repeat_30d = mean(repeat_30d, na.rm = TRUE))

renewed_summary |>
  knitr::kable(digits = 3, format.args = list(big.mark = ","))
```

| income_q     |   n_14d | repeat_7d | repeat_14d | repeat_30d |
|:-------------|--------:|----------:|-----------:|-----------:|
| Q1 (lowest)  | 656,933 |     0.601 |      0.702 |      0.791 |
| Q2           | 394,625 |     0.591 |      0.692 |      0.780 |
| Q3           | 194,873 |     0.547 |      0.636 |      0.718 |
| Q4           |  99,333 |     0.495 |      0.592 |      0.681 |
| Q5 (highest) |  98,133 |     0.446 |      0.535 |      0.623 |

``` r
write_csv(renewed_summary, file.path(processed_dir, "rq3_repeat_summary.csv"))

renewed_by_type =
  repeat_df |>
  filter(!is.na(income_q), !is.na(repeat_14d)) |>
  group_by(res_cat, income_q) |>
  summarize(n = n(), repeat_14d = mean(repeat_14d), .groups = "drop")

renewed_by_type |>
  filter(res_cat %in% c("restored", "duplicate", "no_access", "inspection_unclear", "no_violation", "violation")) |>
  select(-n) |>
  pivot_wider(names_from = income_q, values_from = repeat_14d) |>
  knitr::kable(digits = 3)
```

| res_cat            | Q1 (lowest) |    Q2 |    Q3 |    Q4 | Q5 (highest) |
|:-------------------|------------:|------:|------:|------:|-------------:|
| duplicate          |       0.811 | 0.819 | 0.785 | 0.748 |        0.684 |
| inspection_unclear |       0.883 | 0.882 | 0.868 | 0.844 |        0.801 |
| no_access          |       0.562 | 0.535 | 0.471 | 0.453 |        0.433 |
| no_violation       |       0.591 | 0.589 | 0.508 | 0.496 |        0.443 |
| restored           |       0.665 | 0.623 | 0.555 | 0.509 |        0.428 |
| violation          |       0.658 | 0.611 | 0.553 | 0.545 |        0.570 |

``` r
write_csv(renewed_by_type, file.path(processed_dir, "rq3_repeat_by_type.csv"))
```

## 2. Model data

The models use the same sample and controls as `rq3_models.Rmd`: closed
complaints with an income group and a residential building, adjusted for
season, month, complaint scope, problem type, borough, filing channel,
and log residential units. Q5 is the reference group.

``` r
model_df =
  repeat_df |>
  filter(flag %in% closed_flags, !is.na(income_q), !is.na(size)) |>
  transmute(
    unique_key,
    zip,
    created,
    season,
    month,
    income_q   = fct_relevel(income_q, "Q5 (highest)"),
    poverty_grp,
    descriptor = factor(descriptor),
    problem    = factor(problem),
    borough    = factor(borough),
    channel    = factor(open_data_channel_type),
    res_cat,
    unitsres,
    log_units  = log(unitsres),
    days,
    log_hours  = log(hours + 1),
    closed_3d,
    duplicate  = as.integer(res_cat == "duplicate"),
    no_access  = as.integer(res_cat == "no_access"),
    violation  = as.integer(res_cat == "violation"),
    repeat_7d,
    repeat_14d,
    repeat_30d)

stopifnot(nrow(model_df) == 1439549)

rm(repeat_df)

# Keep only the income coefficients of a fitted model
tidy_income = function(fit) {

  tidy(fit) |>
    filter(str_detect(term, "^income_q")) |>
    mutate(
      income_q = str_remove(term, "^income_q"),
      ratio = exp(estimate),
      low   = exp(estimate - 1.96 * std.error),
      high  = exp(estimate + 1.96 * std.error))
}
```

## 3. Models for renewed complaints

``` r
renewed_14 = filter(model_df, !is.na(repeat_14d))
renewed_7  = filter(model_df, !is.na(repeat_7d))
renewed_30 = filter(model_df, !is.na(repeat_30d))
renewed_small = filter(renewed_14, unitsres <= 20)

c(window_14 = nrow(renewed_14), window_7 = nrow(renewed_7),
  window_30 = nrow(renewed_30), small_buildings = nrow(renewed_small))
```

    ##       window_14        window_7       window_30 small_buildings 
    ##         1422309         1430063         1394137          427136

``` r
repeat_models =
  bind_rows(
    glm(repeat_14d ~ income_q, family = binomial(), data = renewed_14) |>
      tidy_income() |>
      mutate(analysis = "14 days", model = "Unadjusted", n = nrow(renewed_14)),
    glm(repeat_14d ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = renewed_14) |>
      tidy_income() |>
      mutate(analysis = "14 days", model = "Adjusted", n = nrow(renewed_14)),
    glm(repeat_7d ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = renewed_7) |>
      tidy_income() |>
      mutate(analysis = "7 days", model = "Adjusted", n = nrow(renewed_7)),
    glm(repeat_30d ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = renewed_30) |>
      tidy_income() |>
      mutate(analysis = "30 days", model = "Adjusted", n = nrow(renewed_30)),
    glm(repeat_14d ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = renewed_small) |>
      tidy_income() |>
      mutate(analysis = "14 days, buildings with 1-20 units", model = "Adjusted", n = nrow(renewed_small)))

repeat_models |>
  select(analysis, model, income_q, ratio, low, high) |>
  knitr::kable(digits = 3)
```

| analysis                           | model      | income_q    | ratio |   low |  high |
|:-----------------------------------|:-----------|:------------|------:|------:|------:|
| 14 days                            | Unadjusted | Q1 (lowest) | 2.017 | 1.989 | 2.045 |
| 14 days                            | Unadjusted | Q2          | 1.932 | 1.905 | 1.961 |
| 14 days                            | Unadjusted | Q3          | 1.512 | 1.488 | 1.536 |
| 14 days                            | Unadjusted | Q4          | 1.252 | 1.230 | 1.275 |
| 14 days                            | Adjusted   | Q1 (lowest) | 1.446 | 1.423 | 1.469 |
| 14 days                            | Adjusted   | Q2          | 1.781 | 1.753 | 1.810 |
| 14 days                            | Adjusted   | Q3          | 1.659 | 1.630 | 1.689 |
| 14 days                            | Adjusted   | Q4          | 1.412 | 1.384 | 1.440 |
| 7 days                             | Adjusted   | Q1 (lowest) | 1.327 | 1.306 | 1.348 |
| 7 days                             | Adjusted   | Q2          | 1.629 | 1.604 | 1.654 |
| 7 days                             | Adjusted   | Q3          | 1.603 | 1.575 | 1.631 |
| 7 days                             | Adjusted   | Q4          | 1.331 | 1.305 | 1.357 |
| 30 days                            | Adjusted   | Q1 (lowest) | 1.611 | 1.584 | 1.638 |
| 30 days                            | Adjusted   | Q2          | 1.977 | 1.944 | 2.011 |
| 30 days                            | Adjusted   | Q3          | 1.743 | 1.710 | 1.776 |
| 30 days                            | Adjusted   | Q4          | 1.507 | 1.475 | 1.539 |
| 14 days, buildings with 1-20 units | Adjusted   | Q1 (lowest) | 1.192 | 1.165 | 1.220 |
| 14 days, buildings with 1-20 units | Adjusted   | Q2          | 1.668 | 1.628 | 1.709 |
| 14 days, buildings with 1-20 units | Adjusted   | Q3          | 1.231 | 1.200 | 1.263 |
| 14 days, buildings with 1-20 units | Adjusted   | Q4          | 1.271 | 1.235 | 1.308 |

``` r
write_csv(
  select(repeat_models, analysis, model, n, income_q, estimate, std.error, ratio, low, high),
  file.path(processed_dir, "rq3_repeat_models.csv"))

rm(renewed_7, renewed_30, renewed_small)
```

## 4. Adjusted predicted rates

For each adjusted logistic model, we set every complaint in the model
sample to each income group in turn, keep all other characteristics as
observed, predict the probability with `add_predictions()`, and average.
The difference between groups is then a difference in percentage points
for otherwise similar complaints.

``` r
income_levels = c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")

predict_by_income = function(fit, data) {

  map(income_levels, \(q) {
    data |>
      mutate(income_q = factor(q, levels = levels(data$income_q))) |>
      add_predictions(fit, type = "response") |>
      summarize(predicted = mean(pred)) |>
      mutate(income_q = q)
  }) |>
    bind_rows()
}

fit = glm(closed_3d ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
          family = binomial(), data = model_df)
pred_closed_3d = predict_by_income(fit, model_df) |> mutate(outcome = "closed_3d")
rm(fit)

fit = glm(duplicate ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
          family = binomial(), data = model_df)
pred_duplicate = predict_by_income(fit, model_df) |> mutate(outcome = "duplicate")
rm(fit)

fit = glm(no_access ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
          family = binomial(), data = model_df)
pred_no_access = predict_by_income(fit, model_df) |> mutate(outcome = "no_access")
rm(fit)

fit = glm(violation ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
          family = binomial(), data = model_df)
pred_violation = predict_by_income(fit, model_df) |> mutate(outcome = "violation")
rm(fit)

fit = glm(repeat_14d ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
          family = binomial(), data = renewed_14)
pred_repeat = predict_by_income(fit, renewed_14) |> mutate(outcome = "repeat_14d")
rm(fit)

observed_rates =
  bind_rows(
    model_df |> group_by(income_q) |> summarize(observed = mean(closed_3d)) |> mutate(outcome = "closed_3d"),
    model_df |> group_by(income_q) |> summarize(observed = mean(duplicate)) |> mutate(outcome = "duplicate"),
    model_df |> group_by(income_q) |> summarize(observed = mean(no_access)) |> mutate(outcome = "no_access"),
    model_df |> group_by(income_q) |> summarize(observed = mean(violation)) |> mutate(outcome = "violation"),
    renewed_14 |> group_by(income_q) |> summarize(observed = mean(repeat_14d)) |> mutate(outcome = "repeat_14d")) |>
  mutate(income_q = as.character(income_q))

predicted_rates =
  bind_rows(pred_closed_3d, pred_duplicate, pred_no_access, pred_violation, pred_repeat) |>
  left_join(observed_rates, by = c("outcome", "income_q"))

predicted_rates |>
  select(outcome, income_q, observed, predicted) |>
  knitr::kable(digits = 3)
```

| outcome    | income_q     | observed | predicted |
|:-----------|:-------------|---------:|----------:|
| closed_3d  | Q1 (lowest)  |    0.813 |     0.779 |
| closed_3d  | Q2           |    0.779 |     0.798 |
| closed_3d  | Q3           |    0.766 |     0.800 |
| closed_3d  | Q4           |    0.745 |     0.787 |
| closed_3d  | Q5 (highest) |    0.737 |     0.771 |
| duplicate  | Q1 (lowest)  |    0.263 |     0.276 |
| duplicate  | Q2           |    0.320 |     0.306 |
| duplicate  | Q3           |    0.311 |     0.305 |
| duplicate  | Q4           |    0.284 |     0.281 |
| duplicate  | Q5 (highest) |    0.284 |     0.267 |
| no_access  | Q1 (lowest)  |    0.123 |     0.146 |
| no_access  | Q2           |    0.140 |     0.133 |
| no_access  | Q3           |    0.166 |     0.138 |
| no_access  | Q4           |    0.188 |     0.150 |
| no_access  | Q5 (highest) |    0.193 |     0.164 |
| violation  | Q1 (lowest)  |    0.049 |     0.052 |
| violation  | Q2           |    0.040 |     0.041 |
| violation  | Q3           |    0.047 |     0.042 |
| violation  | Q4           |    0.051 |     0.042 |
| violation  | Q5 (highest) |    0.048 |     0.046 |
| repeat_14d | Q1 (lowest)  |    0.703 |     0.664 |
| repeat_14d | Q2           |    0.694 |     0.705 |
| repeat_14d | Q3           |    0.640 |     0.691 |
| repeat_14d | Q4           |    0.595 |     0.659 |
| repeat_14d | Q5 (highest) |    0.540 |     0.587 |

``` r
write_csv(predicted_rates, file.path(processed_dir, "rq3_predicted_rates.csv"))
```

Difference between Q1 and Q5, in percentage points:

``` r
predicted_rates |>
  filter(income_q %in% c("Q1 (lowest)", "Q5 (highest)")) |>
  select(outcome, income_q, observed, predicted) |>
  pivot_wider(names_from = income_q, values_from = c(observed, predicted)) |>
  mutate(
    observed_gap_pp = 100 * (`observed_Q1 (lowest)` - `observed_Q5 (highest)`),
    adjusted_gap_pp = 100 * (`predicted_Q1 (lowest)` - `predicted_Q5 (highest)`)) |>
  select(outcome, observed_gap_pp, adjusted_gap_pp) |>
  knitr::kable(digits = 1)
```

| outcome    | observed_gap_pp | adjusted_gap_pp |
|:-----------|----------------:|----------------:|
| closed_3d  |             7.6 |             0.8 |
| duplicate  |            -2.0 |             0.9 |
| no_access  |            -7.0 |            -1.8 |
| violation  |             0.1 |             0.6 |
| repeat_14d |            16.3 |             7.7 |

## 5. Neighborhood-level models

Each observation is one ZCTA in one heating season (cells with at least
10 complaints). The outcomes are the median closure time in days and the
shares of complaints closed within 3 days, closed for no access, closed
with a violation, and renewed within 14 days. The models adjust for
season, the share of whole-building complaints, the log of the median
building size, and the ZCTA’s main borough, and are weighted by the
number of complaints in each cell.

``` r
main_borough =
  model_df |>
  count(zip, borough) |>
  group_by(zip) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(zip, main_borough = borough)

zcta_df =
  model_df |>
  group_by(zip, season, income_q) |>
  summarize(
    n = n(),
    median_days = median(days),
    within_3d = mean(closed_3d),
    no_access = mean(no_access),
    violation = mean(violation),
    repeat_14d = mean(repeat_14d, na.rm = TRUE),
    pct_entire = mean(descriptor == "ENTIRE BUILDING"),
    median_units = median(unitsres),
    .groups = "drop") |>
  filter(n >= 10) |>
  left_join(main_borough, by = "zip")

c(cells = nrow(zcta_df), zcta = n_distinct(zcta_df$zip))
```

    ## cells  zcta 
    ##  1038   177

``` r
tidy_zcta = function(fit, outcome_name) {

  tidy(fit) |>
    filter(str_detect(term, "^income_q")) |>
    mutate(
      income_q = str_remove(term, "^income_q"),
      outcome = outcome_name,
      low  = estimate - 1.96 * std.error,
      high = estimate + 1.96 * std.error)
}

zcta_models =
  bind_rows(
    lm(median_days ~ income_q + season + pct_entire + log(median_units) + main_borough,
       weights = n, data = zcta_df) |>
      tidy_zcta("median_days"),
    lm(within_3d ~ income_q + season + pct_entire + log(median_units) + main_borough,
       weights = n, data = zcta_df) |>
      tidy_zcta("within_3d"),
    lm(no_access ~ income_q + season + pct_entire + log(median_units) + main_borough,
       weights = n, data = zcta_df) |>
      tidy_zcta("no_access"),
    lm(violation ~ income_q + season + pct_entire + log(median_units) + main_borough,
       weights = n, data = zcta_df) |>
      tidy_zcta("violation"),
    lm(repeat_14d ~ income_q + season + pct_entire + log(median_units) + main_borough,
       weights = n, data = filter(zcta_df, !is.na(repeat_14d))) |>
      tidy_zcta("repeat_14d")) |>
  mutate(cells = nrow(zcta_df))

zcta_models |>
  select(outcome, income_q, estimate, low, high) |>
  knitr::kable(digits = 3)
```

| outcome     | income_q    | estimate |    low |   high |
|:------------|:------------|---------:|-------:|-------:|
| median_days | Q1 (lowest) |   -0.031 | -0.086 |  0.024 |
| median_days | Q2          |   -0.102 | -0.157 | -0.048 |
| median_days | Q3          |   -0.155 | -0.215 | -0.095 |
| median_days | Q4          |   -0.071 | -0.139 | -0.003 |
| within_3d   | Q1 (lowest) |    0.009 | -0.006 |  0.024 |
| within_3d   | Q2          |    0.028 |  0.013 |  0.042 |
| within_3d   | Q3          |    0.035 |  0.019 |  0.051 |
| within_3d   | Q4          |    0.017 | -0.001 |  0.035 |
| no_access   | Q1 (lowest) |   -0.028 | -0.040 | -0.015 |
| no_access   | Q2          |   -0.039 | -0.052 | -0.027 |
| no_access   | Q3          |   -0.035 | -0.049 | -0.022 |
| no_access   | Q4          |   -0.017 | -0.033 | -0.001 |
| violation   | Q1 (lowest) |    0.007 |  0.002 |  0.011 |
| violation   | Q2          |   -0.006 | -0.010 | -0.002 |
| violation   | Q3          |   -0.006 | -0.011 | -0.001 |
| violation   | Q4          |   -0.004 | -0.009 |  0.002 |
| repeat_14d  | Q1 (lowest) |    0.089 |  0.069 |  0.109 |
| repeat_14d  | Q2          |    0.134 |  0.114 |  0.154 |
| repeat_14d  | Q3          |    0.121 |  0.099 |  0.143 |
| repeat_14d  | Q4          |    0.086 |  0.061 |  0.111 |

``` r
write_csv(
  select(zcta_models, outcome, income_q, estimate, std.error, low, high, cells),
  file.path(processed_dir, "rq3_zcta_models.csv"))
```

## 6. Sensitivity checks

### Poverty rate instead of income

The reference group is ZCTAs with a poverty rate below 10%.

``` r
poverty_df = filter(model_df, !is.na(poverty_grp))

tidy_poverty = function(fit, outcome_name) {

  tidy(fit) |>
    filter(str_detect(term, "^poverty_grp")) |>
    mutate(
      group = str_remove(term, "^poverty_grp"),
      outcome = outcome_name,
      ratio = exp(estimate),
      low   = exp(estimate - 1.96 * std.error),
      high  = exp(estimate + 1.96 * std.error))
}

poverty_models =
  bind_rows(
    lm(log_hours ~ poverty_grp + season + month + descriptor + problem + borough + channel + log_units,
       data = poverty_df) |>
      tidy_poverty("log_hours"),
    glm(closed_3d ~ poverty_grp + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = poverty_df) |>
      tidy_poverty("closed_3d"),
    glm(duplicate ~ poverty_grp + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = poverty_df) |>
      tidy_poverty("duplicate"),
    glm(no_access ~ poverty_grp + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = poverty_df) |>
      tidy_poverty("no_access"),
    glm(violation ~ poverty_grp + season + month + descriptor + problem + borough + channel + log_units,
        family = binomial(), data = poverty_df) |>
      tidy_poverty("violation"))

poverty_models |>
  select(outcome, group, ratio, low, high) |>
  knitr::kable(digits = 3)
```

| outcome   | group  | ratio |   low |  high |
|:----------|:-------|------:|------:|------:|
| log_hours | 10-20% | 0.964 | 0.959 | 0.970 |
| log_hours | 20-30% | 0.985 | 0.979 | 0.991 |
| log_hours | 30%+   | 1.003 | 0.996 | 1.009 |
| closed_3d | 10-20% | 1.104 | 1.085 | 1.123 |
| closed_3d | 20-30% | 1.037 | 1.018 | 1.056 |
| closed_3d | 30%+   | 0.975 | 0.955 | 0.995 |
| duplicate | 10-20% | 1.199 | 1.180 | 1.219 |
| duplicate | 20-30% | 1.040 | 1.022 | 1.058 |
| duplicate | 30%+   | 1.080 | 1.060 | 1.101 |
| no_access | 10-20% | 0.849 | 0.833 | 0.866 |
| no_access | 20-30% | 0.900 | 0.882 | 0.918 |
| no_access | 30%+   | 0.909 | 0.888 | 0.930 |
| violation | 10-20% | 1.018 | 0.984 | 1.054 |
| violation | 20-30% | 1.202 | 1.159 | 1.246 |
| violation | 30%+   | 1.393 | 1.340 | 1.449 |

``` r
rm(poverty_df)
```

### Violations, excluding messages without an inspection result

About 8% of closing messages say only that an inspection was conducted
or attempted. The main violation model counts them as “no violation”;
here they are removed.

``` r
violation_clear =
  glm(violation ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
      family = binomial(), data = filter(model_df, res_cat != "inspection_unclear")) |>
  tidy_income()

violation_clear |>
  select(income_q, ratio, low, high) |>
  knitr::kable(digits = 3)
```

| income_q    | ratio |   low |  high |
|:------------|------:|------:|------:|
| Q1 (lowest) | 1.139 | 1.100 | 1.179 |
| Q2          | 0.895 | 0.863 | 0.927 |
| Q3          | 0.922 | 0.887 | 0.959 |
| Q4          | 0.915 | 0.876 | 0.956 |

### Closure time by season, and in seasons with almost no open complaints

``` r
season_results =
  model_df |>
  nest(data = -season) |>
  mutate(
    estimates = map(data, \(d) {
      lm(log_hours ~ income_q + month + descriptor + problem + borough + channel + log_units,
         data = d) |>
        tidy_income()
    })) |>
  select(-data) |>
  unnest(estimates) |>
  mutate(
    pct_diff = 100 * (ratio - 1),
    pct_low  = 100 * (low - 1),
    pct_high = 100 * (high - 1)) |>
  arrange(season, income_q)

season_results |>
  filter(income_q == "Q1 (lowest)") |>
  select(season, pct_diff, pct_low, pct_high) |>
  knitr::kable(digits = 2)
```

| season  | pct_diff | pct_low | pct_high |
|:--------|---------:|--------:|---------:|
| 2020-21 |    -3.81 |   -5.51 |    -2.08 |
| 2021-22 |    -4.43 |   -5.96 |    -2.89 |
| 2022-23 |    -2.08 |   -3.63 |    -0.51 |
| 2023-24 |     2.49 |    1.01 |     4.00 |
| 2024-25 |    -0.58 |   -1.90 |     0.76 |
| 2025-26 |    -5.03 |   -6.15 |    -3.91 |

``` r
write_csv(
  select(season_results, season, income_q, estimate, std.error, ratio, low, high, pct_diff, pct_low, pct_high),
  file.path(processed_dir, "rq3_season_results.csv"))

early_seasons =
  lm(log_hours ~ income_q + season + month + descriptor + problem + borough + channel + log_units,
     data = filter(model_df, season %in% c("2020-21", "2021-22", "2022-23", "2023-24"))) |>
  tidy_income()

early_seasons |>
  select(income_q, ratio, low, high) |>
  knitr::kable(digits = 3)
```

| income_q    | ratio |   low |  high |
|:------------|------:|------:|------:|
| Q1 (lowest) | 0.985 | 0.977 | 0.993 |
| Q2          | 0.968 | 0.960 | 0.976 |
| Q3          | 0.937 | 0.929 | 0.945 |
| Q4          | 0.973 | 0.963 | 0.982 |

### Very cold days

Daily minimum temperatures come from the Central Park weather data
prepared for RQ1 (`rq1_daily.csv`). A **cold day** is a day with a
minimum temperature of 25°F or below, roughly the coldest 10% of
heating-season days. The model adds a cold-day indicator and its
interaction with income group to the adjusted closure-time model, so the
interaction shows whether cold days lengthen closure times more in some
income groups than in Q5.

``` r
daily_weather =
  read_csv(file.path(processed_dir, "rq1_daily.csv")) |>
  transmute(date = as_date(date), tmin)

mean(daily_weather$tmin <= 25)
```

    ## [1] 0.1014393

``` r
cold_df =
  model_df |>
  mutate(date = as_date(created)) |>
  left_join(daily_weather, by = "date") |>
  filter(!is.na(tmin)) |>
  mutate(cold_day = as.integer(tmin <= 25))

c(complaints = nrow(cold_df), on_cold_days = sum(cold_df$cold_day))
```

    ##   complaints on_cold_days 
    ##      1439549       353267

``` r
cold_results =
  lm(log_hours ~ income_q * cold_day + season + month + descriptor + problem + borough + channel + log_units,
     data = cold_df) |>
  tidy() |>
  filter(str_detect(term, "cold_day")) |>
  mutate(
    pct = 100 * (exp(estimate) - 1),
    pct_low = 100 * (exp(estimate - 1.96 * std.error) - 1),
    pct_high = 100 * (exp(estimate + 1.96 * std.error) - 1))

cold_results |>
  select(term, pct, pct_low, pct_high) |>
  knitr::kable(digits = 2)
```

| term                         |   pct | pct_low | pct_high |
|:-----------------------------|------:|--------:|---------:|
| cold_day                     | 38.89 |   37.20 |    40.60 |
| income_qQ1 (lowest):cold_day | -5.82 |   -7.02 |    -4.60 |
| income_qQ2:cold_day          | -5.33 |   -6.59 |    -4.05 |
| income_qQ3:cold_day          |  0.91 |   -0.57 |     2.41 |
| income_qQ4:cold_day          | -1.00 |   -2.65 |     0.68 |

``` r
write_csv(cold_results, file.path(processed_dir, "rq3_cold_results.csv"))

rm(cold_df)
```

### Saving the sensitivity results

``` r
sensitivity =
  bind_rows(
    poverty_models |>
      transmute(analysis = "Poverty rate groups (reference: below 10%)", outcome, group, ratio, low, high),
    violation_clear |>
      transmute(analysis = "Violation, excluding unclear inspections", outcome = "violation", group = income_q, ratio, low, high),
    early_seasons |>
      transmute(analysis = "Closure time, 2020-21 to 2023-24", outcome = "log_hours", group = income_q, ratio, low, high))

write_csv(sensitivity, file.path(processed_dir, "rq3_sensitivity.csv"))
```

## Summary

- **Renewed complaints** are common in every income group because large
  buildings generate many complaints, but they are more common in
  lower-income neighborhoods, before and after adjustment.
- **Predicted rates** show that, for otherwise similar complaints, the
  differences between Q1 and Q5 in closure type are a few percentage
  points or less, while the difference in renewed complaints is larger.
- **Neighborhood-level models** give the same direction as the
  complaint-level models for every outcome.
- **Sensitivity checks** using poverty rate, excluding unclear
  inspections, restricting to earlier seasons, and adding cold days do
  not change the main conclusions.

The exact numbers are in the tables above and in the saved CSV files.
