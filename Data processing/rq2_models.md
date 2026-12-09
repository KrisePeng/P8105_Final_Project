RQ2: Regression Models for Complaint Rates, Poverty, and Building Age
================

`rq2_analysis.Rmd` showed that heat complaint rates differ widely across
neighborhoods and that both the poverty rate and the share of old
buildings are related to them. This file asks how the complaint rate
relates to poverty and building age when each is estimated holding the
other constant.

The outcome is a count of complaints, and neighborhoods differ a great
deal in size, so we model counts with the number of renter households as
an offset. As in RQ1, we start with a Poisson model, check for
overdispersion, and use negative binomial regression (`MASS::glm.nb`).

All models describe associations between neighborhood characteristics
and complaints. They are not causal effects, and they describe
neighborhoods, not individual tenants.

``` r
library(tidyverse)
library(broom)

knitr::opts_chunk$set(
  message = FALSE, warning = FALSE,
  fig.width = 8, fig.height = 5, out.width = "90%")

theme_set(theme_minimal() + theme(legend.position = "bottom"))

processed_dir = here::here("Data processing", "data", "processed")

income_levels = c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")
```

## Model data

The main models use one observation per ZCTA: complaints summed over the
six heating seasons, with renter household-seasons (renter households
times six) as the exposure. Using one row per ZCTA, not one per ZCTA and
season, avoids counting the same neighborhood six times as if these were
independent observations.

Predictors:

- `poverty_grp`: poverty rate in four groups (under 10%, 10-20%, 20-30%,
  30% or more), the same groups as in RQ3. The section “How should
  poverty enter the model?” below explains why groups are used and not a
  straight line.
- `old_10`: share of residential units in buildings built before 1940,
  in units of 10 percentage points
- `six_10`: share of residential units in buildings with six or more
  units, in units of 10 percentage points

ZCTA `10162` has no building variables and is left out, which leaves 177
ZCTAs. Queens, the borough with the most ZCTAs, is the reference
borough.

``` r
rq2_zcta_season =
  read_csv(file.path(processed_dir, "rq2_zcta_season.csv"),
           col_types = cols(zcta = col_character())) |>
  filter(!is.na(pct_units_pre1940)) |>
  mutate(
    income_q = fct_relevel(factor(income_q, levels = income_levels), "Q5 (highest)"),
    borough = fct_relevel(factor(str_to_title(borough)), "Queens"),
    poverty_grp = cut(poverty_rate, c(-Inf, 0.10, 0.20, 0.30, Inf),
                      labels = c("<10%", "10-20%", "20-30%", "30%+")),
    poverty_10 = poverty_rate * 10,
    poverty_log2 = log2(poverty_rate),
    old_10 = pct_units_pre1940 * 10,
    six_10 = pct_units_6plus * 10,
    decades_old = (2026 - median_year_built) / 10)

model_df =
  rq2_zcta_season |>
  group_by(
    zcta, borough, income_q, renter_hh, poverty_rate, pct_units_pre1940,
    poverty_grp, poverty_10, poverty_log2, old_10, six_10, decades_old) |>
  summarize(
    complaints = sum(complaints),
    heat_complaints = sum(heat_complaints),
    building_seasons = sum(complaint_buildings),
    .groups = "drop") |>
  mutate(hh_seasons = renter_hh * 6)

stopifnot(
  nrow(model_df) == 177,
  !anyNA(model_df))

model_df |>
  group_by(poverty_grp) |>
  summarize(
    n_zcta = n(),
    n_bronx = sum(borough == "Bronx"),
    renter_hh = sum(renter_hh),
    rate = 1000 * sum(complaints) / sum(hh_seasons),
    median_pct_pre1940 = median(pct_units_pre1940)) |>
  knitr::kable(digits = c(0, 0, 0, 0, 0, 3), format.args = list(big.mark = ","))
```

| poverty_grp | n_zcta | n_bronx | renter_hh | rate | median_pct_pre1940 |
|:------------|-------:|--------:|----------:|-----:|-------------------:|
| \<10%       |     45 |       2 |   312,408 |   50 |              0.370 |
| 10-20%      |     86 |       6 | 1,027,347 |   97 |              0.467 |
| 20-30%      |     29 |       6 |   522,039 |  132 |              0.533 |
| 30%+        |     17 |      11 |   377,805 |  166 |              0.512 |

## Poisson baseline and overdispersion

``` r
poisson_fit =
  glm(complaints ~ poverty_grp + old_10 + offset(log(hh_seasons)),
      family = poisson(), data = model_df)

# A Pearson dispersion statistic much greater than 1 signals overdispersion
poisson_dispersion =
  sum(residuals(poisson_fit, type = "pearson")^2) / df.residual(poisson_fit)

poisson_dispersion
```

    ## [1] 2609.462

The dispersion statistic is far above 1, so the Poisson model would give
standard errors that are much too small. The models below are negative
binomial.

## Negative binomial models

Four models are fit:

| Model             | Predictors                                |
|-------------------|-------------------------------------------|
| Poverty only      | `poverty_grp`                             |
| Building age only | `old_10`                                  |
| Poverty + age     | `poverty_grp + old_10`                    |
| Full              | `poverty_grp + old_10 + six_10 + borough` |

The full model adds building size, because RQ3 showed that large
buildings produce many complaints, and borough, because boroughs differ
in housing stock and in ways we do not measure.

``` r
nb_poverty =
  MASS::glm.nb(complaints ~ poverty_grp + offset(log(hh_seasons)), data = model_df)

nb_age =
  MASS::glm.nb(complaints ~ old_10 + offset(log(hh_seasons)), data = model_df)

nb_both =
  MASS::glm.nb(complaints ~ poverty_grp + old_10 + offset(log(hh_seasons)), data = model_df)

nb_full =
  MASS::glm.nb(complaints ~ poverty_grp + old_10 + six_10 + borough + offset(log(hh_seasons)),
               data = model_df)

# Rate ratios with Wald 95% confidence intervals
tidy_rr = function(fit, model_name) {

  tidy(fit) |>
    filter(term != "(Intercept)") |>
    mutate(
      model = model_name,
      rate_ratio = exp(estimate),
      low  = exp(estimate - 1.96 * std.error),
      high = exp(estimate + 1.96 * std.error))
}

model_results =
  bind_rows(
    tidy_rr(nb_poverty, "Poverty only"),
    tidy_rr(nb_age, "Building age only"),
    tidy_rr(nb_both, "Poverty + age"),
    tidy_rr(nb_full, "Full")) |>
  mutate(model = fct_inorder(model))

write_csv(
  select(model_results, model, term, estimate, std.error, p.value, rate_ratio, low, high),
  file.path(processed_dir, "rq2_model_results.csv"))
```

``` r
tibble(
  model = c("Poisson (poverty + age)", "Poverty only", "Building age only", "Poverty + age", "Full"),
  converged = c(poisson_fit$converged, nb_poverty$converged, nb_age$converged,
                nb_both$converged, nb_full$converged),
  theta = c(NA, nb_poverty$theta, nb_age$theta, nb_both$theta, nb_full$theta),
  AIC = c(AIC(poisson_fit), AIC(nb_poverty), AIC(nb_age), AIC(nb_both), AIC(nb_full))) |>
  knitr::kable(digits = 2, format.args = list(big.mark = ","))
```

| model                   | converged | theta |        AIC |
|:------------------------|:----------|------:|-----------:|
| Poisson (poverty + age) | TRUE      |    NA | 425,556.85 |
| Poverty only            | TRUE      |  2.11 |   3,311.26 |
| Building age only       | TRUE      |  2.08 |   3,310.50 |
| Poverty + age           | TRUE      |  2.54 |   3,276.42 |
| Full                    | TRUE      |  3.12 |   3,246.05 |

## Results

Each cell is a rate ratio (95% CI). Poverty rows compare each poverty
group with ZCTAs where under 10% of people are below the poverty line.
For `old_10` and `six_10` the ratio compares neighborhoods that differ
by 10 percentage points; 1.20 means a 20% higher complaint rate. Borough
rows compare each borough with Queens.

``` r
model_results |>
  mutate(est = str_c(
    format(round(rate_ratio, 2), nsmall = 2), " (",
    format(round(low, 2), nsmall = 2), ", ",
    format(round(high, 2), nsmall = 2), ")")) |>
  select(term, model, est) |>
  pivot_wider(names_from = model, values_from = est, values_fill = "") |>
  knitr::kable()
```

| term | Poverty only | Building age only | Poverty + age | Full |
|:---|:---|:---|:---|:---|
| poverty_grp10-20% | 1.85 (1.44, 2.37) |  | 1.57 (1.24, 1.98) | 1.54 (1.24, 1.90) |
| poverty_grp20-30% | 2.59 (1.88, 3.57) |  | 2.15 (1.59, 2.89) | 1.90 (1.42, 2.54) |
| poverty_grp30%+ | 3.44 (2.34, 5.04) |  | 2.86 (2.00, 4.09) | 1.76 (1.20, 2.58) |
| old_10 |  | 1.19 (1.14, 1.24) | 1.15 (1.10, 1.20) | 1.17 (1.12, 1.22) |
| six_10 |  |  |  | 1.02 (0.98, 1.06) |
| boroughBronx |  |  |  | 1.85 (1.33, 2.57) |
| boroughBrooklyn |  |  |  | 0.79 (0.60, 1.03) |
| boroughManhattan |  |  |  | 0.75 (0.54, 1.05) |
| boroughStaten Island |  |  |  | 0.76 (0.52, 1.10) |

``` r
model_results |>
  filter(str_detect(term, "^poverty_grp") | term == "old_10") |>
  mutate(
    label = if_else(
      term == "old_10",
      "Units built before 1940 (+10 points)",
      str_c("Poverty ", str_remove(term, "^poverty_grp"), " (vs <10%)")),
    label = fct_inorder(label)) |>
  ggplot(aes(x = rate_ratio, y = fct_rev(label), color = model)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(xmin = low, xmax = high), position = position_dodge(width = 0.6)) +
  scale_color_viridis_d(end = 0.9) +
  labs(x = "Rate ratio", y = NULL, color = NULL)
```

<img src="rq2_models_files/figure-gfm/results-plot-1.png" alt="" width="90%" />

## How should poverty enter the model?

A simpler model would use the poverty rate as a straight line (one rate
ratio per 10 percentage points). We compared four ways of including
poverty in the full model: a straight line, the logarithm of the poverty
rate, a natural cubic spline with 3 degrees of freedom (as in RQ1), and
the four poverty groups.

``` r
nb_linear =
  MASS::glm.nb(complaints ~ poverty_10 + old_10 + six_10 + borough + offset(log(hh_seasons)),
               data = model_df)

nb_log =
  MASS::glm.nb(complaints ~ poverty_log2 + old_10 + six_10 + borough + offset(log(hh_seasons)),
               data = model_df)

nb_spline =
  MASS::glm.nb(
    complaints ~ splines::ns(poverty_10, df = 3) + old_10 + six_10 + borough + offset(log(hh_seasons)),
    data = model_df)

# For reference: the single-number summaries from the straight-line and log models
bind_rows(
  tidy_rr(nb_linear, "Straight line: per 10 percentage points"),
  tidy_rr(nb_log, "Log: per doubling of the poverty rate")) |>
  filter(term %in% c("poverty_10", "poverty_log2", "old_10")) |>
  select(model, term, rate_ratio, low, high) |>
  knitr::kable(digits = 2)
```

| model                                   | term         | rate_ratio |  low | high |
|:----------------------------------------|:-------------|-----------:|-----:|-----:|
| Straight line: per 10 percentage points | poverty_10   |       1.34 | 1.19 | 1.51 |
| Straight line: per 10 percentage points | old_10       |       1.17 | 1.13 | 1.22 |
| Log: per doubling of the poverty rate   | poverty_log2 |       1.51 | 1.34 | 1.70 |
| Log: per doubling of the poverty rate   | old_10       |       1.16 | 1.12 | 1.21 |

For each model the table shows the AIC and the fitted complaint rate in
each poverty group (fitted complaints divided by renter
household-seasons), next to the observed rate.

``` r
form_fits =
  list(
    "Straight line" = nb_linear,
    "Log of poverty rate" = nb_log,
    "Natural spline (3 df)" = nb_spline,
    "Poverty groups (main model)" = nb_full)

form_check =
  bind_rows(
    model_df |>
      group_by(poverty_grp) |>
      summarize(rate = 1000 * sum(complaints) / sum(hh_seasons)) |>
      mutate(model = "Observed", AIC = NA_real_),
    imap(form_fits, \(fit, label) {
      model_df |>
        mutate(fitted = fitted(fit)) |>
        group_by(poverty_grp) |>
        summarize(rate = 1000 * sum(fitted) / sum(hh_seasons)) |>
        mutate(model = label, AIC = AIC(fit))
    }) |>
      bind_rows())

write_csv(form_check, file.path(processed_dir, "rq2_form_check.csv"))

form_check |>
  pivot_wider(names_from = poverty_grp, values_from = rate) |>
  knitr::kable(digits = c(0, 1, 0, 0, 0, 0))
```

| model                       |    AIC | \<10% | 10-20% | 20-30% | 30%+ |
|:----------------------------|-------:|------:|-------:|-------:|-----:|
| Observed                    |     NA |    50 |     97 |    132 |  166 |
| Straight line               | 3242.3 |    60 |     83 |    128 |  231 |
| Log of poverty rate         | 3226.3 |    53 |     86 |    134 |  221 |
| Natural spline (3 df)       | 3223.4 |    50 |     94 |    131 |  179 |
| Poverty groups (main model) | 3246.1 |    52 |     90 |    136 |  176 |

The straight-line and log models fit the poorest neighborhoods badly:
they predict a much higher complaint rate in ZCTAs with a poverty rate
of 30% or more than was observed. The complaint rate rises with poverty
at low and moderate poverty rates and then levels off. The spline and
the poverty groups both allow this. We use the poverty groups as the
main model because the results can be read directly from the table; the
spline has a lower AIC and is kept as a check.

## Predicted complaint rates

Rate ratios are hard to picture, so we convert the full model into
predicted rates, in the same way as RQ3: every ZCTA is set to a given
poverty group and share of old buildings, all other characteristics are
kept as observed, and the predicted complaints are added up and divided
by renter household-seasons.

``` r
predict_rate = function(fit, data, poverty, old) {

  new_data =
    data |>
    mutate(
      poverty_grp = factor(poverty, levels = levels(data$poverty_grp)),
      old_10 = old * 10)

  1000 * sum(predict(fit, newdata = new_data, type = "response")) / sum(data$hh_seasons)
}

predicted_rates =
  expand_grid(
    poverty_grp = levels(model_df$poverty_grp),
    pct_units_pre1940 = c(0.25, 0.50, 0.75)) |>
  mutate(
    predicted_rate =
      map2_dbl(poverty_grp, pct_units_pre1940, \(p, o) predict_rate(nb_full, model_df, p, o)),
    poverty_grp = fct_inorder(poverty_grp))

write_csv(predicted_rates, file.path(processed_dir, "rq2_predicted_rates.csv"))

predicted_rates |>
  mutate(pct_units_pre1940 = str_c(scales::percent(pct_units_pre1940), " built before 1940")) |>
  pivot_wider(names_from = pct_units_pre1940, values_from = predicted_rate) |>
  knitr::kable(digits = 0)
```

| poverty_grp | 25% built before 1940 | 50% built before 1940 | 75% built before 1940 |
|:---|---:|---:|---:|
| \<10% | 44 | 65 | 96 |
| 10-20% | 68 | 100 | 147 |
| 20-30% | 84 | 124 | 182 |
| 30%+ | 78 | 115 | 169 |

``` r
predicted_rates |>
  mutate(old = fct_inorder(str_c(scales::percent(pct_units_pre1940), " of units"))) |>
  ggplot(aes(x = poverty_grp, y = predicted_rate, color = old, group = old)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(end = 0.9) +
  labs(
    x = "Poverty rate of the ZCTA",
    y = "Predicted complaints per 1,000 renter households per season",
    color = "Built before 1940")
```

<img src="rq2_models_files/figure-gfm/predicted-plot-1.png" alt="" width="90%" />

## Do poverty and building age reinforce each other?

The full model assumes that the rate ratio for building age is the same
in every poverty group. Adding interaction terms checks this; a lower
AIC would favor the model with interactions.

``` r
nb_interaction =
  MASS::glm.nb(
    complaints ~ poverty_grp * old_10 + six_10 + borough + offset(log(hh_seasons)),
    data = model_df)

tidy_rr(nb_interaction, "Interaction") |>
  filter(str_detect(term, ":")) |>
  select(term, rate_ratio, low, high, p.value) |>
  knitr::kable(digits = 3)
```

| term                     | rate_ratio |   low |  high | p.value |
|:-------------------------|-----------:|------:|------:|--------:|
| poverty_grp10-20%:old_10 |      1.012 | 0.926 | 1.106 |   0.797 |
| poverty_grp20-30%:old_10 |      0.988 | 0.891 | 1.095 |   0.820 |
| poverty_grp30%+:old_10   |      0.970 | 0.797 | 1.181 |   0.762 |

``` r
c(AIC_full = AIC(nb_full), AIC_interaction = AIC(nb_interaction))
```

    ##        AIC_full AIC_interaction 
    ##        3246.054        3251.697

## Did the associations change across seasons?

The full model is refit separately for each heating season. If the
2025-26 spike had been concentrated in poorer neighborhoods, the rate
ratios for the poverty groups would rise in the last season.

``` r
season_results =
  rq2_zcta_season |>
  nest(data = -season) |>
  mutate(
    estimates = map(data, \(d) {
      MASS::glm.nb(
        complaints ~ poverty_grp + old_10 + six_10 + borough + offset(log(renter_hh)),
        data = d) |>
        tidy_rr("Full")
    })) |>
  select(-data) |>
  unnest(estimates) |>
  filter(str_detect(term, "^poverty_grp") | term == "old_10") |>
  arrange(term, season)

write_csv(
  select(season_results, season, term, estimate, std.error, rate_ratio, low, high),
  file.path(processed_dir, "rq2_season_results.csv"))

season_results |>
  select(term, season, rate_ratio) |>
  pivot_wider(names_from = season, values_from = rate_ratio) |>
  knitr::kable(digits = 2)
```

| term              | 2020-21 | 2021-22 | 2022-23 | 2023-24 | 2024-25 | 2025-26 |
|:------------------|--------:|--------:|--------:|--------:|--------:|--------:|
| old_10            |    1.19 |    1.17 |    1.15 |    1.18 |    1.16 |    1.16 |
| poverty_grp10-20% |    1.60 |    1.61 |    1.67 |    1.62 |    1.51 |    1.34 |
| poverty_grp20-30% |    2.05 |    2.00 |    1.97 |    1.93 |    1.83 |    1.74 |
| poverty_grp30%+   |    1.93 |    2.00 |    1.84 |    1.75 |    1.63 |    1.58 |

``` r
season_results |>
  mutate(
    label = if_else(
      term == "old_10",
      "Units built before 1940 (+10 points)",
      str_c("Poverty ", str_remove(term, "^poverty_grp"), " (vs <10%)")),
    label = fct_inorder(label)) |>
  ggplot(aes(x = season, y = rate_ratio, group = label)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey50") +
  geom_line(color = "#2c7fb8") +
  geom_pointrange(aes(ymin = low, ymax = high), color = "#2c7fb8", size = 0.3) +
  facet_wrap(~ label, nrow = 1) +
  labs(x = NULL, y = "Rate ratio") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

<img src="rq2_models_files/figure-gfm/by-season-plot-1.png" alt="" width="90%" />

## Sensitivity checks

Each check changes one thing in the full model:

- **No borough**: borough is removed. Most of the poorest ZCTAs are in
  the Bronx, so poverty and borough are hard to separate.
- **Income quintiles** instead of poverty groups (the groups used in
  RQ3; reference Q5).
- **Heat complaints only**: complaints that involve a lack of heat, as
  in RQ1.
- **Buildings, not complaints**: the outcome is the number of
  building-seasons with at least one complaint, which is not inflated by
  many tenants reporting the same outage.
- **Larger ZCTAs only**: ZCTAs with at least 2,000 renter households.
- **Median year built** instead of the share of units built before 1940
  (`decades_old` is the age of the median residential building in
  decades).

``` r
sensitivity =
  bind_rows(
    MASS::glm.nb(complaints ~ poverty_grp + old_10 + six_10 + offset(log(hh_seasons)),
                 data = model_df) |>
      tidy_rr("No borough"),
    MASS::glm.nb(complaints ~ income_q + old_10 + six_10 + borough + offset(log(hh_seasons)),
                 data = model_df) |>
      tidy_rr("Income quintiles instead of poverty groups"),
    MASS::glm.nb(heat_complaints ~ poverty_grp + old_10 + six_10 + borough + offset(log(hh_seasons)),
                 data = model_df) |>
      tidy_rr("Heat complaints only"),
    MASS::glm.nb(building_seasons ~ poverty_grp + old_10 + six_10 + borough + offset(log(hh_seasons)),
                 data = model_df) |>
      tidy_rr("Buildings with a complaint"),
    MASS::glm.nb(complaints ~ poverty_grp + old_10 + six_10 + borough + offset(log(hh_seasons)),
                 data = filter(model_df, renter_hh >= 2000)) |>
      tidy_rr("ZCTAs with 2,000+ renter households"),
    MASS::glm.nb(complaints ~ poverty_grp + decades_old + six_10 + borough + offset(log(hh_seasons)),
                 data = model_df) |>
      tidy_rr("Median year built instead of pre-1940 share")) |>
  filter(str_detect(term, "poverty_grp|old_10|decades_old|income_q")) |>
  select(analysis = model, term, rate_ratio, low, high)

c(n_main = nrow(model_df), n_larger_zcta = sum(model_df$renter_hh >= 2000))
```

    ##        n_main n_larger_zcta 
    ##           177           166

``` r
write_csv(sensitivity, file.path(processed_dir, "rq2_sensitivity.csv"))

sensitivity |>
  knitr::kable(digits = 2)
```

| analysis | term | rate_ratio | low | high |
|:---|:---|---:|---:|---:|
| No borough | poverty_grp10-20% | 1.56 | 1.24 | 1.97 |
| No borough | poverty_grp20-30% | 2.14 | 1.58 | 2.90 |
| No borough | poverty_grp30%+ | 2.85 | 1.97 | 4.12 |
| No borough | old_10 | 1.15 | 1.10 | 1.20 |
| Income quintiles instead of poverty groups | income_qQ1 (lowest) | 2.75 | 2.08 | 3.65 |
| Income quintiles instead of poverty groups | income_qQ2 | 2.74 | 2.06 | 3.64 |
| Income quintiles instead of poverty groups | income_qQ3 | 2.36 | 1.76 | 3.17 |
| Income quintiles instead of poverty groups | income_qQ4 | 1.84 | 1.38 | 2.46 |
| Income quintiles instead of poverty groups | old_10 | 1.15 | 1.10 | 1.19 |
| Heat complaints only | poverty_grp10-20% | 1.53 | 1.22 | 1.91 |
| Heat complaints only | poverty_grp20-30% | 1.86 | 1.38 | 2.52 |
| Heat complaints only | poverty_grp30%+ | 1.71 | 1.15 | 2.55 |
| Heat complaints only | old_10 | 1.18 | 1.13 | 1.23 |
| Buildings with a complaint | poverty_grp10-20% | 1.16 | 1.00 | 1.34 |
| Buildings with a complaint | poverty_grp20-30% | 1.33 | 1.09 | 1.62 |
| Buildings with a complaint | poverty_grp30%+ | 1.56 | 1.20 | 2.03 |
| Buildings with a complaint | old_10 | 1.15 | 1.12 | 1.18 |
| ZCTAs with 2,000+ renter households | poverty_grp10-20% | 1.58 | 1.26 | 1.97 |
| ZCTAs with 2,000+ renter households | poverty_grp20-30% | 1.88 | 1.40 | 2.52 |
| ZCTAs with 2,000+ renter households | poverty_grp30%+ | 1.71 | 1.17 | 2.50 |
| ZCTAs with 2,000+ renter households | old_10 | 1.16 | 1.11 | 1.21 |
| Median year built instead of pre-1940 share | poverty_grp10-20% | 1.80 | 1.44 | 2.25 |
| Median year built instead of pre-1940 share | poverty_grp20-30% | 2.29 | 1.68 | 3.11 |
| Median year built instead of pre-1940 share | poverty_grp30%+ | 2.13 | 1.42 | 3.18 |
| Median year built instead of pre-1940 share | decades_old | 1.13 | 1.08 | 1.18 |

## Model check

Observed and fitted complaint rates from the full model. Points far from
the dashed line are neighborhoods that the model describes poorly.
Complaint rates are right-skewed, so a few neighborhoods lie far above
the line while most lie slightly below it.

``` r
fit_df =
  model_df |>
  mutate(
    observed_rate = 1000 * complaints / hh_seasons,
    fitted_rate = 1000 * fitted(nb_full) / hh_seasons,
    pearson = residuals(nb_full, type = "pearson"))

fit_df |>
  ggplot(aes(x = fitted_rate, y = observed_rate)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(aes(color = borough), alpha = 0.6) +
  scale_x_log10() +
  scale_y_log10() +
  scale_color_viridis_d(end = 0.9) +
  labs(
    x = "Fitted complaints per 1,000 renter households per season",
    y = "Observed",
    color = NULL)
```

<img src="rq2_models_files/figure-gfm/diagnostics-1.png" alt="" width="90%" />

``` r
# Squared correlation between observed and fitted rates on the log scale
cor(log(fit_df$observed_rate), log(fit_df$fitted_rate))^2
```

    ## [1] 0.5129961

The neighborhoods with the largest residuals:

``` r
fit_df |>
  slice_max(abs(pearson), n = 8) |>
  select(zcta, borough, renter_hh, poverty_rate, pct_units_pre1940,
         observed_rate, fitted_rate, pearson) |>
  knitr::kable(digits = c(0, 0, 0, 3, 3, 0, 0, 2), format.args = list(big.mark = ","))
```

| zcta | borough | renter_hh | poverty_rate | pct_units_pre1940 | observed_rate | fitted_rate | pearson |
|:---|:---|---:|---:|---:|---:|---:|---:|
| 10026 | Manhattan | 11,964 | 0.177 | 0.695 | 261 | 103 | 2.69 |
| 10037 | Manhattan | 9,014 | 0.290 | 0.228 | 157 | 62 | 2.67 |
| 10034 | Manhattan | 13,527 | 0.162 | 0.743 | 282 | 112 | 2.67 |
| 10039 | Manhattan | 11,195 | 0.285 | 0.467 | 216 | 91 | 2.44 |
| 11226 | Brooklyn | 32,796 | 0.159 | 0.661 | 236 | 101 | 2.38 |
| 10040 | Manhattan | 13,347 | 0.173 | 0.734 | 250 | 111 | 2.21 |
| 11363 | Queens | 769 | 0.080 | 0.391 | 108 | 49 | 2.11 |
| 11236 | Brooklyn | 15,014 | 0.132 | 0.200 | 95 | 44 | 2.06 |

## Notes for interpretation

- A rate ratio compares neighborhoods, not people. A higher complaint
  rate in poorer ZCTAs does not show that poorer tenants complain more.
- 311 complaints measure reporting. They depend on whether the heat
  fails and on whether tenants call, and the two cannot be separated
  here.
- Poverty and borough overlap: 11 of the 17 ZCTAs with a poverty rate of
  30% or more are in the Bronx. The full model compares neighborhoods
  within the same borough, which is why its rate ratio for the poorest
  group is smaller than in the model without borough.
- The poverty rate and median income come from the 2020-2024 ACS and
  building characteristics from one version of PLUTO; both are treated
  as fixed over the six seasons.
- Neighboring ZCTAs resemble each other, so the 177 observations are not
  fully independent and the confidence intervals are somewhat too
  narrow.
- ZIP codes in 311 and PLUTO are treated as equal to Census ZCTAs, as in
  the rest of the project.
