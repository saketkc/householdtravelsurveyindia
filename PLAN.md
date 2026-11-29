# Build plan: householdtravelsurveyindia

Agreed with Saket on 2026-11-28: plan in the long mospiR session, build in a fresh session here. Function prefix `nhts_`, with plain-English names where `goals.md` asks for them (`attach_geometry()`).

## 1. Package and data access

- Scaffold from `~/github/dtesindia` (DESCRIPTION, `R/read.R`, `R/estimate.R`, `R/geometry.R`, `R/labels.R`). Suggests `mospiR`.
- `nhts_download(dir)`: `mospiR::download_dataset("DDI-IND-NSO-DTES-2025-26", dir, Sys.getenv("MOSPI_KEY"))`, then unzip. Returns `NULL` with a message on failure.
- `nhts_read(dir)`: parse the 7 fixed-width files with positions from the layout xlsx (store the computed layout as CSV in `inst/extdata/`, not in code), attach code labels from the codes xlsx, and save Parquet (or `.rds`, as `dtesindia` does) per file. Check record counts and lengths against the README.
- Derived tables: `households`, `persons`, `school_commute` (5.1), `work_commute` (6.1), `daily_trips` (7), `overnight_trips_member` (8), `overnight_journeys` (9). Add `age_group`, sector, state and district names, and the final weight.

## 2. Utility functions (weighted, grouped by any of state, district, sector, gender, age group)

- `nhts_estimate(data, value, by, stat = c("mean", "share", "total"))`: the one general estimator; the rest wrap it.
- `commute_time(who = c("student", "worker"), by)`: minutes to reach school or workplace, and the share within 30 minutes.
- `commute_cost(who, by)`: monthly travel cost.
- `mode_share(who, by)`: primary mode shares.
- `departure_profile(who, by)`: share of commuters leaving in each hour of the day (the peak-hour view).
- `trip_rate(by)`: share of persons with at least one within-day trip of 1 km or more.
- `vehicle_ownership(by)`, `overnight_trips(by)`.
- `attach_geometry(df, level = c("state", "district"))`: reuse from `dtesindia`.

## 3. Vignette 1: reproduce the PIB factsheet

`vignettes/pib-factsheet.Rmd`: get the factsheet indicators from the PDF (URL in CLAUDE.md; read its tables with `~/github/pdfexorcist`, never by eye), recompute each one with the package functions, and print a side-by-side table (published, computed, difference). Known headline values from news reports, to confirm against the PDF:
- Average time to reach: students 23 min (rural 23, urban 22); workers to fixed workplace 25 min (rural 23, urban 27); 83.4% of workers reach within 30 minutes.
- Average monthly commute cost for workers: Rs 785 (urban 1,044, rural 612; male 835, female 533).
- Two-wheelers are the top mode to a fixed workplace (42.6% of workers). Buses lead household overnight journeys (55.8%), then railways (17.7%).
- Students aged 6+ with within-day trips of at least 1 km: 65.6% rural, 68.1% urban.

Stop and fix the methodology until every row matches to the factsheet's rounding. Do not start vignette 2 before that.

## 4. Vignette 2: deep dive into the `goals.md` questions

One section per question, each with a map or chart and a plain answer:
1. Where do students and workers spend the most time travelling? `commute_time()` by state and district, mapped.
2. Which places have the most traffic at a given time, adjusted for overall traffic? Use departure-hour shares from `departure_profile()`: the share of a district's commuters who leave in the peak hour, compared with the national profile. Say clearly that this is commuter departures, not measured traffic, and districts, not cities.
3. How does traffic change with time of day in a state or district? Departure profiles by state, urban and rural.
4. Which modes dominate, and at what times? `mode_share()` crossed with departure hour, urban districts.
5. How much does an average student or worker spend on travel? `commute_cost()` by state, sector, gender.
6. How long does it take to reach work or school, and how does it vary by state? `commute_time()` distributions and maps.
7. How do patterns change with age group and gender? Break each of the above down by them.

Questions about cities and localities are only partly answerable: the data has districts, not cities.

## 5. Tests, sample, site

- A small sample (a few hundred households across sectors and several states) in `inst/extdata/sample/`; tests run offline on it.
- pkgdown site; add the package to `~/github/saketlab.r-universe.dev/packages.json` and to the package list in `~/github/CLAUDE.md`.

## Open questions for the build session

- Weight divisor and sub-round pooling rule (`Estimation Procedure_NHTS.pdf`).
- Exact denominators behind each factsheet indicator (all workers or only those with a fixed workplace; students aged 6+ only), from the factsheet notes.
