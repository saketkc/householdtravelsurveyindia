# householdtravelsurveyindia <img src="man/figures/logo.png" align="right" height="139" alt="householdtravelsurveyindia logo" />

Read and analyse India's first **National Household Travel Survey** (NHTS),
NSS 80th round, July 2025 to June 2026, in R. The package labels every code
of the unit-level data and calculates survey-weighted commute times, costs,
mode shares, departure times and trip rates by state, district, sector,
gender and age group. It joins the results to state and district boundaries
for maps.

The package reproduces all 222 numbers in the NSO factsheet of 5 October
2026 exactly. See the article [Reproduce the NHTS factsheet](https://householdtravelsurveyindia.saketlab.org/articles/pib-factsheet.html).

## Install

```r
# install.packages("remotes")
remotes::install_github("saketkc/householdtravelsurveyindia")
```

## Get the data

The unit-level data is free, but you must register on the
[MoSPI microdata portal](https://microdata.gov.in/NADA/index.php/catalog/310).
Download `Data_NHTS_2025_2026.zip`, or let the package download it with your
MoSPI API key:

```r
library(householdtravelsurveyindia)
zip <- nhts_download("~/data/nhts")      # needs MOSPI_KEY and the mospiR package
Sys.setenv(NHTS_PATH = zip)
```

The package includes a small sample (`nhts_example()`) to try the functions.

## Use

```r
commute_time("worker", by = "sector")            # minutes to work; share within 30 minutes
commute_cost("student", by = c("sector", "gender"))
mode_share("worker", by = "state")
departure_profile("worker", by = "sector", bands = "hour")
trip_rate("worker", by = c("gender", "age_group"))

# Maps
est <- commute_time("student", by = "district")
map <- attach_geometry(est, "district")
ggplot2::ggplot(map) + ggplot2::geom_sf(ggplot2::aes(fill = mean_minutes))
```

`nhts_read()` returns any of the seven tables (`households`, `persons`,
`school_commute`, `work_commute`, `work_trips`, `other_trips`,
`overnight_trips`), and `nhts_estimate()` calculates a weighted share or mean
of any column.

## Limits of the data

* The data has districts, not cities or localities. Use the urban sector of
  a district for a city.
* Commute times, costs and departure times are known for students who attend
  a basic course in person and for workers with a fixed workplace. Trips of
  less than 1 km are not recorded.
* The data records departures of commuters, not road traffic.
