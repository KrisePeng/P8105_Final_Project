# Cold Apartments: NYC Heat Complaints, Temperature, and Inequality

Final project for P8105 Data Science I, Columbia University Mailman School of Public Health, Fall 2026.

**Website:** <https://krisepeng.github.io/P8105_Final_Project/>

New York City law requires landlords to keep apartments heated from October 1 through May 31. Even so, New Yorkers filed about 1.48 million heat and hot water complaints to 311 over six heating seasons (2020-21 to 2025-26), and the 2025-26 season set a record. This project asks what is behind those complaints: the weather, the neighborhood, or the way complaints are handled.

## Team

| Name | UNI |
|---|---|
| Zhenghong Chen | zc2959 |
| Xinyan Xu | xx2554 |
| Changshen Chen | cc5604 |
| Yan Peng | yp2846 |
| Tianqing Wang | tw3131 |

## Questions and main findings

**1. Temperature** ([page](https://krisepeng.github.io/P8105_Final_Project/rq1.html), `rq1.Rmd`). Can the 2025-26 spike be explained by cold weather?

- A model trained on the first five seasons, using temperature alone, predicted 298,374 complaints for 2025-26; 341,824 were recorded (14.6% more).
- Colder weather reproduced about two thirds (65.5%) of the increase over the previous season.
- Almost all of the gap appeared in October and November, and it reversed when only complaints about a lack of heat were counted.

**2. Inequality** ([page](https://krisepeng.github.io/P8105_Final_Project/rq2.html), `rq2.Rmd`). Which neighborhoods have the most complaints per renter household, and how does this relate to poverty and building age?

- Complaint rates range from under 1 to 371 per 1,000 renter households per season across 178 ZCTAs. The ten highest-rate ZCTAs, all in the Bronx and Upper Manhattan, have 9% of renter households and 21% of complaints.
- Compared with ZCTAs under 10% poverty, the adjusted rate is 1.5 times as high at 10-20% poverty and 1.9 times as high at 20-30%; it does not rise further above 30% once borough is accounted for.
- Each 10 percentage points more housing units built before 1940 goes with a 17% higher rate, in every model we fit.

**3. Complaint handling** ([page](https://krisepeng.github.io/P8105_Final_Project/rq3.html), `rq3.Rmd`). Are complaints from lower-income neighborhoods closed more slowly, or more often without an inspection result?

- Complaints from the lowest-income neighborhoods close faster, not slower (median 1.7 days against 2.0), and most of that difference is explained by building size.
- Closure types differ little once similar buildings are compared, and violations are rare everywhere (4% to 5% of complaints).
- Complaints are renewed more often in lower-income neighborhoods: within 14 days of closure, another complaint came from the same building for 70% of complaints in the lowest income group and 54% in the highest.

## Data

| Source | Used for | How it is obtained |
|---|---|---|
| [311 Service Requests from 2020 to Present](https://data.cityofnewyork.us/Social-Services/311-Service-Requests-from-2020-to-Present/erm2-nwe9/about_data) | All HEAT/HOT WATER complaints (1,484,133 records) | NYC Open Data API, `Data processing/download_311.Rmd` |
| [NOAA daily weather, Central Park](https://www.ncei.noaa.gov/products/land-based-station/global-historical-climatology-network-daily) | Daily temperature (RQ1) | NOAA API, `Data processing/rq1/rq1_datacleaning.Rmd` |
| [American Community Survey 2020-2024](https://data.census.gov) | Renter households, income, poverty by ZCTA (RQ2, RQ3) | Downloaded by hand, saved in `Data processing/data/acs/` |
| [NYC PLUTO](https://data.cityofnewyork.us/d/64uk-42ks) | Residential units and year built by tax lot (RQ2, RQ3) | NYC Open Data API, `Data processing/download_pluto.Rmd` |
| Census 2020 ZCTA boundaries | Maps (RQ2) | `tigris` package, saved as `nyc_zcta.geojson` |

The raw 311 and PLUTO files and the complaint-level `.rds` files are too large for GitHub and are excluded by `.gitignore`. The small result files in `Data processing/data/processed/` are committed.

## Repository structure

```
├── index.Rmd, about.Rmd          Home and About pages
├── rq1.Rmd, rq2.Rmd, rq3.Rmd     One website page per question
├── report.Rmd                    Project report
├── dashboard.Rmd                 Interactive dashboard (flexdashboard)
├── _site.yml                     Website navigation and theme
├── *.html, *_files/, site_libs/  Rendered website (do not edit by hand)
├── proposal.Rmd                  Project proposal
├── rq1/                          RQ1 exploratory analysis and modeling
└── Data processing/
    ├── import_311.Rmd            Checks the 311 API before downloading
    ├── download_311.Rmd          Downloads 311 complaints
    ├── download_pluto.Rmd        Downloads and cleans PLUTO
    ├── acs_from_csv.Rmd          Reads and cleans the ACS tables
    ├── clean_rq3.Rmd             Cleans complaints (used by all three questions)
    ├── rq1/rq1_datacleaning.Rmd  Daily complaints and weather (RQ1)
    ├── clean_rq2.Rmd             Complaints by ZCTA and season (RQ2)
    ├── rq2_analysis.Rmd          Descriptive analysis and maps (RQ2)
    ├── rq2_models.Rmd            Regression models (RQ2)
    ├── rq3_analysis.Rmd          Links complaints to income and buildings (RQ3)
    ├── rq3_models.Rmd            Regression models (RQ3)
    ├── rq3_extensions.Rmd        Renewed complaints and robustness checks (RQ3)
    └── data/
        ├── acs/                  ACS tables as downloaded
        ├── processed/            Small result files (committed)
        └── raw/                  Raw downloads (not committed)
```

Each `.Rmd` in `Data processing/` has a knitted `.md` next to it, which shows the code together with its output.

## Reproducing the analysis

The files must be run in this order, because each step reads what an earlier step saved.

1. **Download and clean** (needed by everything else)
   1. `Data processing/download_311.Rmd`
   2. `Data processing/clean_rq3.Rmd`
   3. `Data processing/acs_from_csv.Rmd` and `Data processing/download_pluto.Rmd`
2. **RQ1:** `Data processing/rq1/rq1_datacleaning.Rmd`, then `rq1/rq1_analysis.Rmd` and `rq1/rq1_modeling.Rmd`
3. **RQ2:** `Data processing/clean_rq2.Rmd`, `rq2_analysis.Rmd`, `rq2_models.Rmd`
4. **RQ3:** `Data processing/rq3_analysis.Rmd`, `rq3_models.Rmd`, `rq3_extensions.Rmd` (the last one also needs the RQ1 daily file)
5. **Website:** render the pages one at a time from the project root, then the dashboard:

   ```r
   for (page in c("index.Rmd", "rq1.Rmd", "rq2.Rmd", "rq3.Rmd", "report.Rmd", "about.Rmd")) rmarkdown::render_site(page)
   rmarkdown::render("dashboard.Rmd", output_format = "flexdashboard::flex_dashboard")
   ```

Notes:

- `rq1.Rmd` and `rq2.Rmd` read only committed files, so they can be knit straight after cloning. `rq3.Rmd` needs `rq3_analysis.rds`, so step 1 and `rq3_analysis.Rmd` must be run first.
- The 311 download is about 1.48 million rows in 63 pages and can take an hour or more. The NYC Open Data API sometimes returns `503 Service unavailable`; if a download stops, knit the file again and it continues with the seasons that are not yet saved.
- Complaint counts on NYC Open Data can change over time. The cleaning files check that the download matches our snapshot (1,484,133 records; 1,484,130 after cleaning) and stop if it does not.
- `Data processing/download_311.Rmd`, `download_pluto.Rmd`, `acs_from_csv.Rmd`, `clean_rq3.Rmd`, and the `rq3_*.Rmd` files use paths relative to `Data processing/`, so knit them with the knit directory set to the document directory (the RStudio default).

R packages used: `tidyverse`, `lubridate`, `httr`, `janitor`, `here`, `broom`, `modelr`, `MASS`, `scales`, `plotly`, `sf`, `tigris`, `flexdashboard`, `knitr`, `rmarkdown`.
