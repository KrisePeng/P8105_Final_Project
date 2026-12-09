RQ2: Which Neighborhoods Have the Most Heat Complaints?
================

This file describes heat complaint rates across New York City
neighborhoods. It uses the neighborhood-level dataset made by
`clean_rq2.Rmd` (one row per ZCTA and heating season) and answers the
first half of RQ2: which neighborhoods have the most complaints per
renter household? It also takes a first look at how complaint rates
relate to poverty and building age. The regression models are in
`rq2_models.Rmd`.

``` r
library(tidyverse)
library(sf)

knitr::opts_chunk$set(
  message = FALSE, warning = FALSE,
  fig.width = 8, fig.height = 5, out.width = "90%")

theme_set(theme_minimal() + theme(legend.position = "bottom"))

processed_dir = here::here("Data processing", "data", "processed")

income_levels = c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")
```

## Read the data

``` r
rq2_zcta_season =
  read_csv(file.path(processed_dir, "rq2_zcta_season.csv"),
           col_types = cols(zcta = col_character())) |>
  mutate(
    income_q = factor(income_q, levels = income_levels),
    borough = str_to_title(borough))

stopifnot(
  nrow(rq2_zcta_season) == 1068,
  !anyNA(rq2_zcta_season$income_q))
```

## One row per neighborhood

Most of this file uses one row per ZCTA. The complaint rate is the
number of complaints over all six heating seasons, divided by the number
of renter households and by six, so it is the average number of
complaints per 1,000 renter households per season.

``` r
rq2_zcta =
  rq2_zcta_season |>
  group_by(
    zcta, borough, income_q, renter_hh, renter_share, median_income, poverty_rate,
    median_year_built, pct_units_pre1940, pct_units_6plus) |>
  summarize(
    complaints = sum(complaints),
    heat_complaints = sum(heat_complaints),
    rate_2020 = rate_per_1000[season == "2020-21"],
    rate_2025 = rate_per_1000[season == "2025-26"],
    .groups = "drop") |>
  mutate(
    rate = 1000 * complaints / renter_hh / 6,
    ratio_2025_2020 = rate_2025 / rate_2020) |>
  arrange(desc(rate))

stopifnot(
  nrow(rq2_zcta) == 178,
  sum(rq2_zcta$complaints) == sum(rq2_zcta_season$complaints))
```

## How much do complaint rates differ?

``` r
rq2_zcta |>
  summarize(
    n_zcta = n(),
    citywide_rate = 1000 * sum(complaints) / sum(renter_hh) / 6,
    min = min(rate),
    q25 = quantile(rate, 0.25),
    median = median(rate),
    q75 = quantile(rate, 0.75),
    max = max(rate)) |>
  knitr::kable(digits = 1)
```

| n_zcta | citywide_rate | min |  q25 | median |   q75 |   max |
|-------:|--------------:|----:|-----:|-------:|------:|------:|
|    178 |         110.4 | 0.7 | 39.5 |   70.1 | 115.6 | 371.2 |

``` r
rq2_zcta |>
  ggplot(aes(x = rate)) +
  geom_histogram(bins = 30, fill = "#2c7fb8", color = "white") +
  labs(
    x = "Complaints per 1,000 renter households per season",
    y = "Number of ZCTAs")
```

<img src="rq2_analysis_files/figure-gfm/distribution-plot-1.png" alt="" width="90%" />

Complaints are concentrated in a small number of neighborhoods. The
table shows the share of all complaints, and the share of all renter
households, in the ZCTAs with the highest rates.

``` r
rq2_zcta |>
  arrange(desc(rate)) |>
  mutate(
    rank = row_number(),
    share_of_complaints = cumsum(complaints) / sum(complaints),
    share_of_renter_hh = cumsum(renter_hh) / sum(renter_hh)) |>
  filter(rank %in% c(10, 18, 36, 89)) |>
  select(top_n_zcta = rank, share_of_complaints, share_of_renter_hh) |>
  knitr::kable(digits = 3)
```

| top_n_zcta | share_of_complaints | share_of_renter_hh |
|-----------:|--------------------:|-------------------:|
|         10 |               0.211 |              0.086 |
|         18 |               0.363 |              0.159 |
|         36 |               0.563 |              0.283 |
|         89 |               0.848 |              0.615 |

## Highest and lowest rates

``` r
rq2_zcta |>
  slice_max(rate, n = 10) |>
  select(zcta, borough, income_q, rate, complaints, renter_hh, poverty_rate, pct_units_pre1940) |>
  knitr::kable(digits = c(0, 0, 0, 0, 0, 0, 3, 3), format.args = list(big.mark = ","))
```

| zcta | borough | income_q | rate | complaints | renter_hh | poverty_rate | pct_units_pre1940 |
|:---|:---|:---|---:|---:|---:|---:|---:|
| 10470 | Bronx | Q3 | 371 | 8,440 | 3,790 | 0.110 | 0.523 |
| 10457 | Bronx | Q1 (lowest) | 286 | 44,972 | 26,242 | 0.328 | 0.530 |
| 10468 | Bronx | Q1 (lowest) | 284 | 44,408 | 26,029 | 0.279 | 0.676 |
| 10034 | Manhattan | Q2 | 282 | 22,905 | 13,527 | 0.162 | 0.743 |
| 10458 | Bronx | Q1 (lowest) | 272 | 45,520 | 27,899 | 0.313 | 0.700 |
| 10462 | Bronx | Q1 (lowest) | 262 | 35,792 | 22,738 | 0.202 | 0.543 |
| 10026 | Manhattan | Q3 | 261 | 18,728 | 11,964 | 0.177 | 0.695 |
| 10032 | Manhattan | Q1 (lowest) | 253 | 30,031 | 19,748 | 0.224 | 0.865 |
| 10452 | Bronx | Q1 (lowest) | 253 | 42,101 | 27,776 | 0.346 | 0.665 |
| 10040 | Manhattan | Q2 | 250 | 20,002 | 13,347 | 0.173 | 0.734 |

``` r
rq2_zcta |>
  slice_min(rate, n = 10) |>
  select(zcta, borough, income_q, rate, complaints, renter_hh, poverty_rate, pct_units_pre1940) |>
  knitr::kable(digits = c(0, 0, 0, 1, 0, 0, 3, 3), format.args = list(big.mark = ","))
```

| zcta | borough | income_q | rate | complaints | renter_hh | poverty_rate | pct_units_pre1940 |
|:---|:---|:---|---:|---:|---:|---:|---:|
| 10162 | Manhattan | Q4 | 0.7 | 3 | 746 | 0.037 | NA |
| 11109 | Queens | Q5 (highest) | 1.8 | 36 | 3,281 | 0.029 | 0.000 |
| 10282 | Manhattan | Q5 (highest) | 4.7 | 59 | 2,104 | 0.058 | 0.000 |
| 10005 | Manhattan | Q5 (highest) | 6.2 | 160 | 4,323 | 0.043 | 0.523 |
| 10280 | Manhattan | Q5 (highest) | 6.4 | 107 | 2,780 | 0.037 | 0.000 |
| 11362 | Queens | Q4 | 9.5 | 103 | 1,800 | 0.052 | 0.104 |
| 11004 | Queens | Q4 | 10.2 | 88 | 1,438 | 0.089 | 0.011 |
| 10309 | Staten Island | Q4 | 10.4 | 180 | 2,892 | 0.071 | 0.055 |
| 10007 | Manhattan | Q5 (highest) | 11.9 | 166 | 2,326 | 0.022 | 0.335 |
| 10004 | Manhattan | Q5 (highest) | 12.7 | 81 | 1,060 | 0.035 | 0.542 |

## Boroughs and income groups

The borough rate is all complaints in the borough divided by all renter
households, not the average of its ZCTAs.

``` r
rq2_zcta |>
  group_by(borough) |>
  summarize(
    n_zcta = n(),
    complaints = sum(complaints),
    renter_hh = sum(renter_hh),
    median_zcta_rate = median(rate)) |>
  mutate(
    rate = 1000 * complaints / renter_hh / 6,
    share_of_complaints = complaints / sum(complaints),
    share_of_renter_hh = renter_hh / sum(renter_hh)) |>
  arrange(desc(rate)) |>
  knitr::kable(digits = c(0, 0, 0, 0, 1, 1, 3, 3), format.args = list(big.mark = ","))
```

| borough | n_zcta | complaints | renter_hh | median_zcta_rate | rate | share_of_complaints | share_of_renter_hh |
|:---|---:|---:|---:|---:|---:|---:|---:|
| Bronx | 25 | 531,039 | 429,990 | 207.2 | 205.8 | 0.358 | 0.192 |
| Manhattan | 45 | 339,099 | 580,150 | 46.1 | 97.4 | 0.229 | 0.259 |
| Brooklyn | 38 | 397,557 | 712,011 | 77.7 | 93.1 | 0.268 | 0.318 |
| Queens | 58 | 199,728 | 463,105 | 63.7 | 71.9 | 0.135 | 0.207 |
| Staten Island | 12 | 16,414 | 55,089 | 37.9 | 49.7 | 0.011 | 0.025 |

``` r
rq2_zcta |>
  mutate(borough = fct_reorder(borough, rate, .fun = median, .desc = TRUE)) |>
  ggplot(aes(x = borough, y = rate)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.5, color = "#2c7fb8") +
  labs(
    x = NULL,
    y = "Complaints per 1,000 renter households per season")
```

<img src="rq2_analysis_files/figure-gfm/borough-plot-1.png" alt="" width="90%" />

The same income groups as RQ3:

``` r
rq2_zcta |>
  ggplot(aes(x = income_q, y = rate)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.5, color = "#2c7fb8") +
  labs(
    x = "Income quintile of the ZCTA",
    y = "Complaints per 1,000 renter households per season")
```

<img src="rq2_analysis_files/figure-gfm/income-plot-1.png" alt="" width="90%" />

## Map

ZCTA boundaries are the Census Bureau’s 2020 cartographic boundary file,
downloaded with the `tigris` package. The national file is large, so the
New York City ZCTAs are saved as a small GeoJSON file in
`data/processed/` and committed; if that file exists, it is read from
disk and nothing is downloaded.

``` r
zcta_path = file.path(processed_dir, "nyc_zcta.geojson")

if (file.exists(zcta_path)) {

  nyc_zcta = st_read(zcta_path, quiet = TRUE)

} else {

  nyc_prefixes = c("100", "101", "102", "103", "104", "111", "112", "113", "114", "116",
                   "11004", "11005")

  nyc_zcta =
    tigris::zctas(cb = TRUE, year = 2020, starts_with = nyc_prefixes, progress_bar = FALSE) |>
    rename(zcta = matches("^ZCTA5CE")) |>
    select(zcta)

  st_write(nyc_zcta, zcta_path, quiet = TRUE)
}

# Every analysis ZCTA should have a boundary
c(boundaries = nrow(nyc_zcta),
  analysis_zcta = nrow(rq2_zcta),
  matched = sum(rq2_zcta$zcta %in% nyc_zcta$zcta))
```

    ##    boundaries analysis_zcta       matched 
    ##           211           178           178

``` r
stopifnot(all(rq2_zcta$zcta %in% nyc_zcta$zcta))

map_df =
  nyc_zcta |>
  left_join(rq2_zcta, by = "zcta")
```

Grey areas are ZCTAs that are not in the analysis (fewer than 100 renter
households or no income data), such as parks and airports. The color
scale is a square-root scale, so that differences among low-rate
neighborhoods stay visible.

``` r
map_df |>
  ggplot() +
  geom_sf(aes(fill = rate), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(
    option = "magma", direction = -1, trans = "sqrt",
    breaks = c(10, 50, 100, 200, 300), na.value = "grey90") +
  theme_void() +
  theme(legend.position = "bottom", legend.key.width = unit(1.5, "cm")) +
  labs(fill = "Complaints per 1,000\nrenter households per season")
```

<img src="rq2_analysis_files/figure-gfm/map-rate-1.png" alt="" width="90%" />

For comparison, the poverty rate and the share of residential units in
buildings built before 1940:

``` r
map_df |>
  ggplot() +
  geom_sf(aes(fill = poverty_rate), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(
    option = "magma", direction = -1, labels = scales::percent, na.value = "grey90") +
  theme_void() +
  theme(legend.position = "bottom", legend.key.width = unit(1.5, "cm")) +
  labs(fill = "Poverty rate")
```

<img src="rq2_analysis_files/figure-gfm/map-poverty-1.png" alt="" width="90%" />

``` r
map_df |>
  ggplot() +
  geom_sf(aes(fill = pct_units_pre1940), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c(
    option = "magma", direction = -1, labels = scales::percent, na.value = "grey90") +
  theme_void() +
  theme(legend.position = "bottom", legend.key.width = unit(1.5, "cm")) +
  labs(fill = "Residential units in\nbuildings built before 1940")
```

<img src="rq2_analysis_files/figure-gfm/map-age-1.png" alt="" width="90%" />

## Poverty and building age

Spearman correlations between the complaint rate and neighborhood
characteristics (one observation per ZCTA):

``` r
rq2_zcta |>
  select(rate, poverty_rate, median_income, renter_share,
         pct_units_pre1940, median_year_built, pct_units_6plus) |>
  pivot_longer(-rate, names_to = "variable", values_to = "value") |>
  group_by(variable) |>
  summarize(
    n = sum(!is.na(value)),
    spearman = cor(rate, value, method = "spearman", use = "complete.obs")) |>
  arrange(desc(abs(spearman))) |>
  knitr::kable(digits = 3)
```

| variable          |   n | spearman |
|:------------------|----:|---------:|
| median_income     | 178 |   -0.622 |
| poverty_rate      | 178 |    0.533 |
| pct_units_pre1940 | 177 |    0.470 |
| renter_share      | 178 |    0.312 |
| median_year_built | 177 |   -0.188 |
| pct_units_6plus   | 177 |    0.043 |

In the two plots below the vertical axis is on a log scale, each point
is a ZCTA, and larger points have more renter households.

``` r
rq2_zcta |>
  ggplot(aes(x = poverty_rate, y = rate)) +
  geom_point(aes(color = borough, size = renter_hh), alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "grey30", linewidth = 0.7) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_log10() +
  scale_size_area(max_size = 5, guide = "none") +
  scale_color_viridis_d(end = 0.9) +
  labs(
    x = "Poverty rate",
    y = "Complaints per 1,000 renter households per season",
    color = NULL)
```

<img src="rq2_analysis_files/figure-gfm/poverty-plot-1.png" alt="" width="90%" />

``` r
rq2_zcta |>
  filter(!is.na(pct_units_pre1940)) |>
  ggplot(aes(x = pct_units_pre1940, y = rate)) +
  geom_point(aes(color = borough, size = renter_hh), alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "grey30", linewidth = 0.7) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_log10() +
  scale_size_area(max_size = 5, guide = "none") +
  scale_color_viridis_d(end = 0.9) +
  labs(
    x = "Residential units in buildings built before 1940",
    y = "Complaints per 1,000 renter households per season",
    color = NULL)
```

<img src="rq2_analysis_files/figure-gfm/age-plot-1.png" alt="" width="90%" />

Poverty and building age together. Poverty groups are the same as in
RQ3; each cell is all complaints divided by all renter households in
those ZCTAs.

``` r
poverty_age =
  rq2_zcta |>
  filter(!is.na(pct_units_pre1940)) |>
  mutate(
    poverty_grp = cut(poverty_rate, c(-Inf, 0.10, 0.20, 0.30, Inf),
                      labels = c("<10%", "10-20%", "20-30%", "30%+")),
    old_grp = cut(pct_units_pre1940, c(-Inf, 1 / 3, 2 / 3, Inf),
                  labels = c("Under 1/3 pre-1940", "1/3 to 2/3", "Over 2/3 pre-1940"))) |>
  group_by(poverty_grp, old_grp) |>
  summarize(
    n_zcta = n(),
    rate = 1000 * sum(complaints) / sum(renter_hh) / 6,
    .groups = "drop")

poverty_age |>
  select(-n_zcta) |>
  pivot_wider(names_from = old_grp, values_from = rate) |>
  knitr::kable(digits = 0)
```

| poverty_grp | Under 1/3 pre-1940 | 1/3 to 2/3 | Over 2/3 pre-1940 |
|:------------|-------------------:|-----------:|------------------:|
| \<10%       |                 52 |         42 |                72 |
| 10-20%      |                 58 |         99 |               133 |
| 20-30%      |                 75 |        127 |               191 |
| 30%+        |                119 |        170 |               191 |

``` r
# Number of ZCTAs in each cell
poverty_age |>
  select(-rate) |>
  pivot_wider(names_from = old_grp, values_from = n_zcta, values_fill = 0) |>
  knitr::kable()
```

| poverty_grp | Under 1/3 pre-1940 | 1/3 to 2/3 | Over 2/3 pre-1940 |
|:------------|-------------------:|-----------:|------------------:|
| \<10%       |                 20 |         20 |                 5 |
| 10-20%      |                 25 |         42 |                19 |
| 20-30%      |                  9 |         13 |                 7 |
| 30%+        |                  2 |         12 |                 3 |

How strongly are the neighborhood characteristics related to each other?
This matters for the regression models.

``` r
rq2_zcta |>
  select(poverty_rate, pct_units_pre1940, pct_units_6plus, renter_share) |>
  cor(method = "spearman", use = "complete.obs") |>
  knitr::kable(digits = 2)
```

|  | poverty_rate | pct_units_pre1940 | pct_units_6plus | renter_share |
|:---|---:|---:|---:|---:|
| poverty_rate | 1.00 | 0.22 | 0.21 | 0.64 |
| pct_units_pre1940 | 0.22 | 1.00 | -0.02 | 0.27 |
| pct_units_6plus | 0.21 | -0.02 | 1.00 | 0.70 |
| renter_share | 0.64 | 0.27 | 0.70 | 1.00 |

## Changes across heating seasons

``` r
rq2_zcta_season |>
  group_by(season, borough) |>
  summarize(rate = 1000 * sum(complaints) / sum(renter_hh), .groups = "drop") |>
  ggplot(aes(x = season, y = rate, color = borough, group = borough)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(end = 0.9) +
  labs(x = NULL, y = "Complaints per 1,000 renter households", color = NULL)
```

<img src="rq2_analysis_files/figure-gfm/season-borough-1.png" alt="" width="90%" />

``` r
rq2_zcta_season |>
  group_by(season, income_q) |>
  summarize(rate = 1000 * sum(complaints) / sum(renter_hh), .groups = "drop") |>
  ggplot(aes(x = season, y = rate, color = income_q, group = income_q)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(end = 0.9) +
  labs(x = NULL, y = "Complaints per 1,000 renter households", color = "Income quintile")
```

<img src="rq2_analysis_files/figure-gfm/season-income-1.png" alt="" width="90%" />

Do the same neighborhoods have high rates every season? Spearman
correlations between seasons:

``` r
rq2_zcta_season |>
  select(zcta, season, rate_per_1000) |>
  pivot_wider(names_from = season, values_from = rate_per_1000) |>
  select(-zcta) |>
  cor(method = "spearman") |>
  knitr::kable(digits = 2)
```

|         | 2020-21 | 2021-22 | 2022-23 | 2023-24 | 2024-25 | 2025-26 |
|:--------|--------:|--------:|--------:|--------:|--------:|--------:|
| 2020-21 |    1.00 |    0.93 |    0.91 |    0.90 |    0.88 |    0.88 |
| 2021-22 |    0.93 |    1.00 |    0.92 |    0.91 |    0.89 |    0.89 |
| 2022-23 |    0.91 |    0.92 |    1.00 |    0.93 |    0.89 |    0.87 |
| 2023-24 |    0.90 |    0.91 |    0.93 |    1.00 |    0.95 |    0.92 |
| 2024-25 |    0.88 |    0.89 |    0.89 |    0.95 |    1.00 |    0.96 |
| 2025-26 |    0.88 |    0.89 |    0.87 |    0.92 |    0.96 |    1.00 |

Each point is a ZCTA; points above the dashed line had a higher rate in
2025-26 than in 2020-21.

``` r
rq2_zcta |>
  ggplot(aes(x = rate_2020, y = rate_2025)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(aes(color = borough), alpha = 0.6) +
  scale_x_log10() +
  scale_y_log10() +
  scale_color_viridis_d(end = 0.9) +
  labs(
    x = "Complaints per 1,000 renter households, 2020-21",
    y = "Complaints per 1,000 renter households, 2025-26",
    color = NULL)
```

<img src="rq2_analysis_files/figure-gfm/first-last-1.png" alt="" width="90%" />

``` r
rq2_zcta |>
  summarize(
    n_zcta = n(),
    n_higher_in_2025 = sum(rate_2025 > rate_2020),
    median_ratio = median(ratio_2025_2020)) |>
  knitr::kable(digits = 2)
```

| n_zcta | n_higher_in_2025 | median_ratio |
|-------:|-----------------:|-------------:|
|    178 |              166 |         1.96 |

Where did the increase from 2020-21 to 2025-26 come from?

``` r
rq2_zcta_season |>
  filter(season %in% c("2020-21", "2025-26")) |>
  group_by(income_q, season) |>
  summarize(complaints = sum(complaints), .groups = "drop") |>
  pivot_wider(names_from = season, values_from = complaints) |>
  mutate(
    increase = `2025-26` - `2020-21`,
    pct_increase = increase / `2020-21`,
    share_of_increase = increase / sum(increase)) |>
  knitr::kable(digits = 3, format.args = list(big.mark = ","))
```

| income_q     | 2020-21 | 2025-26 | increase | pct_increase | share_of_increase |
|:-------------|--------:|--------:|---------:|-------------:|------------------:|
| Q1 (lowest)  |  81,730 | 154,496 |   72,766 |        0.890 |             0.445 |
| Q2           |  49,797 |  94,822 |   45,025 |        0.904 |             0.276 |
| Q3           |  23,866 |  44,113 |   20,247 |        0.848 |             0.124 |
| Q4           |  11,991 |  22,892 |   10,901 |        0.909 |             0.067 |
| Q5 (highest) |  10,961 |  25,423 |   14,462 |        1.319 |             0.089 |

## Save

One row per ZCTA, used by the regression models and the website.

``` r
write_csv(rq2_zcta, file.path(processed_dir, "rq2_zcta.csv"))

nrow(rq2_zcta)
```

    ## [1] 178

## Notes for the models

- Complaint rates are strongly right-skewed, so the models use counts
  with the number of renter households as an offset, not the raw rate.
- Poverty and the share of old buildings are both related to the
  complaint rate; the models estimate each while holding the other
  constant.
- 311 complaints measure reporting, not verified heat outages. A
  building with many tenants can produce many complaints about one
  outage.
- ZCTA `10162` has no residential buildings under its own ZIP code in
  PLUTO, so it has no building variables and is left out of the models.
