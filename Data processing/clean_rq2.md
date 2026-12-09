RQ2 Cleaning: Complaint Rates by Neighborhood
================

This file prepares the neighborhood-level data for RQ2: which
neighborhoods have the most heat complaints per renter household, and
how does this relate to poverty and building age? It counts complaints
in each ZIP Code Tabulation Area (ZCTA) and heating season, and adds
neighborhood characteristics from the ACS and the age and size of
residential buildings from PLUTO.

It uses the outputs of `clean_rq3.Rmd`, `acs_from_csv.Rmd`, and
`download_pluto.Rmd`, so those three files must be run first.

``` r
library(tidyverse)
```

    ## Warning: package 'tidyverse' was built under R version 4.6.2

``` r
knitr::opts_chunk$set(message = FALSE, warning = FALSE)

processed_dir = here::here("Data processing", "data", "processed")

seasons = str_c(2020:2025, "-", 21:26)

boroughs = c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND")
```

## Read the three inputs

``` r
rq3_complaints = read_rds(file.path(processed_dir, "rq3_complaints.rds"))

acs_zcta =
  read_csv(file.path(processed_dir, "acs_zcta.csv"), col_types = cols(zcta = col_character()))

pluto = read_rds(file.path(processed_dir, "pluto_bbl.rds"))

stopifnot(
  nrow(rq3_complaints) == 1484130,
  n_distinct(acs_zcta$zcta) == nrow(acs_zcta),
  n_distinct(pluto$bbl) == nrow(pluto))

c(complaints = nrow(rq3_complaints), zcta = nrow(acs_zcta), tax_lots = nrow(pluto))
```

    ## complaints       zcta   tax_lots 
    ##    1484130        211     858312

## Neighborhoods in the analysis

The same rule as RQ3 is used, so that both questions describe the same
neighborhoods: ZCTAs with fewer than 100 renter households or no median
income are dropped, because their rates are unstable. The remaining
ZCTAs are split into five equal-sized groups by median household income
(Q1 = lowest).

``` r
neighborhoods =
  acs_zcta |>
  filter(renter_hh >= 100, !is.na(median_income)) |>
  mutate(
    income_q = ntile(median_income, 5),
    income_q = factor(income_q, levels = 1:5,
                      labels = c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")))

stopifnot(
  nrow(neighborhoods) == 178,
  !anyNA(neighborhoods$poverty_rate))

neighborhoods |>
  select(renter_hh, renter_share, median_income, poverty_rate) |>
  summary()
```

    ##    renter_hh      renter_share    median_income     poverty_rate    
    ##  Min.   :  500   Min.   :0.1532   Min.   : 24086   Min.   :0.02222  
    ##  1st Qu.: 4277   1st Qu.:0.4921   1st Qu.: 67210   1st Qu.:0.09986  
    ##  Median :11952   Median :0.6609   Median : 88106   Median :0.13904  
    ##  Mean   :12586   Mean   :0.6331   Mean   : 96340   Mean   :0.15997  
    ##  3rd Qu.:18959   3rd Qu.:0.8175   3rd Qu.:114558   3rd Qu.:0.20229  
    ##  Max.   :32910   Max.   :0.9933   Max.   :250000   Max.   :0.45197

## Complaints by ZCTA and season

ZIP codes are cut to five digits, as in RQ3. Besides all HEAT/HOT WATER
complaints, two other counts are kept for sensitivity checks: complaints
that involve a lack of heat (as in RQ1), and the number of different
buildings (BBLs) that complained, which is not inflated by many tenants
reporting the same outage.

``` r
complaints_zip =
  rq3_complaints |>
  mutate(zip = str_sub(incident_zip, 1, 5))

complaints_zcta =
  complaints_zip |>
  group_by(zip, season) |>
  summarize(
    complaints = n(),
    heat_complaints = sum(problem %in% c("heat", "heat and hot water")),
    complaint_buildings = n_distinct(bbl, na.rm = TRUE),
    .groups = "drop")

# Share of all complaints that fall in an analysis ZCTA
complaints_zcta |>
  summarize(
    n_complaints = sum(complaints),
    n_in_analysis = sum(complaints[zip %in% neighborhoods$zcta])) |>
  mutate(pct_in_analysis = n_in_analysis / n_complaints) |>
  knitr::kable(digits = 4, format.args = list(big.mark = ","))
```

| n_complaints | n_in_analysis | pct_in_analysis |
|-------------:|--------------:|----------------:|
|    1,484,130 |     1,483,837 |          0.9998 |

Each ZCTA is assigned to the borough that most of its complaints come
from, as in `rq3_extensions.Rmd`.

``` r
main_borough =
  complaints_zip |>
  filter(borough %in% boroughs) |>
  count(zip, borough) |>
  group_by(zip) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(zcta = zip, borough)
```

## Residential buildings by ZCTA

PLUTO has one row per tax lot. Only lots with at least one residential
unit and a known year built are used. For each ZIP code we compute the
median year built, the share of residential units in buildings built
before 1940, and the share of residential units in buildings with six or
more units. The two shares are weighted by units, because renters live
in units, not in tax lots.

``` r
residential =
  pluto |>
  filter(unitsres > 0, !is.na(zipcode))

# Residential lots without a year built are left out
residential |>
  summarize(
    n_lots = n(),
    n_units = sum(unitsres),
    pct_lots_missing_year = mean(is.na(yearbuilt)),
    pct_units_missing_year = sum(unitsres[is.na(yearbuilt)]) / sum(unitsres)) |>
  knitr::kable(digits = 4, format.args = list(big.mark = ","))
```

|  n_lots |   n_units | pct_lots_missing_year | pct_units_missing_year |
|--------:|----------:|----------------------:|-----------------------:|
| 767,442 | 3,738,258 |                 6e-04 |                 0.0052 |

``` r
building_stock =
  residential |>
  filter(!is.na(yearbuilt)) |>
  group_by(zcta = zipcode) |>
  summarize(
    res_buildings = n(),
    res_units = sum(unitsres),
    median_year_built = median(yearbuilt),
    pct_units_pre1940 = sum(unitsres[yearbuilt < 1940]) / sum(unitsres),
    pct_units_6plus = sum(unitsres[unitsres >= 6]) / sum(unitsres))
```

## Combine

Every analysis ZCTA gets one row for each of the six seasons. A ZCTA
with no complaints in a season has a count of zero, not a missing value.
The complaint rate is the number of complaints per 1,000 renter
households in that season.

``` r
rq2_zcta_season =
  expand_grid(zcta = neighborhoods$zcta, season = seasons) |>
  left_join(complaints_zcta, by = c("zcta" = "zip", "season")) |>
  mutate(
    across(c(complaints, heat_complaints, complaint_buildings), \(x) replace_na(x, 0L))) |>
  left_join(neighborhoods, by = "zcta") |>
  left_join(main_borough, by = "zcta") |>
  left_join(building_stock, by = "zcta") |>
  mutate(
    rate_per_1000 = 1000 * complaints / renter_hh,
    heat_rate_per_1000 = 1000 * heat_complaints / renter_hh,
    buildings_per_1000 = 1000 * complaint_buildings / renter_hh)

stopifnot(
  nrow(rq2_zcta_season) == 178 * 6,
  nrow(distinct(rq2_zcta_season, zcta, season)) == nrow(rq2_zcta_season),
  !anyNA(rq2_zcta_season$complaints),
  !anyNA(rq2_zcta_season$rate_per_1000))
```

## Checks

Missing values in the joined columns (counted in ZCTAs, not rows):

``` r
rq2_zcta_season |>
  distinct(zcta, borough, median_year_built, pct_units_pre1940) |>
  summarize(
    n_zcta = n(),
    missing_borough = sum(is.na(borough)),
    missing_building_stock = sum(is.na(pct_units_pre1940))) |>
  knitr::kable()
```

| n_zcta | missing_borough | missing_building_stock |
|-------:|----------------:|-----------------------:|
|    178 |               0 |                      1 |

Complaints and rates by season:

``` r
rq2_zcta_season |>
  group_by(season) |>
  summarize(
    complaints = sum(complaints),
    zcta_with_zero = sum(complaints == 0),
    median_rate = median(rate_per_1000),
    max_rate = max(rate_per_1000)) |>
  knitr::kable(digits = 1, format.args = list(big.mark = ","))
```

| season  | complaints | zcta_with_zero | median_rate | max_rate |
|:--------|-----------:|---------------:|------------:|---------:|
| 2020-21 |    178,345 |              0 |        50.2 |    273.7 |
| 2021-22 |    222,638 |              0 |        64.5 |    325.1 |
| 2022-23 |    225,109 |              0 |        63.4 |    291.6 |
| 2023-24 |    235,617 |              0 |        64.4 |    368.9 |
| 2024-25 |    280,382 |              0 |        76.6 |    530.9 |
| 2025-26 |    341,746 |              0 |        91.7 |    607.1 |

Complaints per 1,000 renter households per season by income group. These
should equal Figure 1 on the RQ3 page, which uses the same complaints
and the same income groups.

``` r
rq2_zcta_season |>
  group_by(income_q) |>
  summarize(
    n_zcta = n_distinct(zcta),
    complaints = sum(complaints),
    renter_hh = sum(renter_hh) / 6) |>
  mutate(
    share = complaints / sum(complaints),
    per_1000 = complaints / renter_hh / 6 * 1000) |>
  knitr::kable(digits = 3, format.args = list(big.mark = ","))
```

| income_q     | n_zcta | complaints | renter_hh | share | per_1000 |
|:-------------|-------:|-----------:|----------:|------:|---------:|
| Q1 (lowest)  |     36 |    675,949 |   734,726 | 0.456 |  153.334 |
| Q2           |     36 |    404,097 |   512,223 | 0.272 |  131.485 |
| Q3           |     36 |    200,131 |   365,768 | 0.135 |   91.192 |
| Q4           |     35 |    101,997 |   260,424 | 0.069 |   65.276 |
| Q5 (highest) |     35 |    101,663 |   367,204 | 0.069 |   46.143 |

Building characteristics by borough:

``` r
rq2_zcta_season |>
  distinct(zcta, borough, median_year_built, pct_units_pre1940, pct_units_6plus, poverty_rate) |>
  group_by(borough) |>
  summarize(
    n_zcta = n(),
    median_year_built = median(median_year_built, na.rm = TRUE),
    pct_units_pre1940 = median(pct_units_pre1940, na.rm = TRUE),
    pct_units_6plus = median(pct_units_6plus, na.rm = TRUE),
    poverty_rate = median(poverty_rate)) |>
  knitr::kable(digits = 3)
```

| borough | n_zcta | median_year_built | pct_units_pre1940 | pct_units_6plus | poverty_rate |
|:---|---:|---:|---:|---:|---:|
| BRONX | 25 | 1930.0 | 0.512 | 0.837 | 0.279 |
| BROOKLYN | 38 | 1922.5 | 0.610 | 0.587 | 0.184 |
| MANHATTAN | 45 | 1910.0 | 0.455 | 0.982 | 0.126 |
| QUEENS | 58 | 1934.5 | 0.377 | 0.362 | 0.111 |
| STATEN ISLAND | 12 | 1970.0 | 0.219 | 0.154 | 0.111 |

## Save

The file is small (one row per ZCTA and season), so it is committed to
the repository.

``` r
write_csv(rq2_zcta_season, file.path(processed_dir, "rq2_zcta_season.csv"))

nrow(rq2_zcta_season)
```

    ## [1] 1068

Sources: NYC 311 Service Requests (`erm2-nwe9`), 2020-2024 American
Community Survey 5-year estimates, and PLUTO (`64uk-42ks`).
