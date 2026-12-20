# householdtravelsurveyindia 0.1.0

* First release. Reads the unit-level data of the National Household Travel
  Survey (NSS 80th round, 2025-26), labels every code and computes the
  survey-weighted indicators of the NSO factsheet (all 222 published numbers
  are reproduced).
* `nhts_couples()` and `couple_commutes()` compare the commutes of husbands and
  wives in the same household. `state_zone()` groups states into zones.
  `domain_contrast()` and `fay_herriot()` give design-based domain contrasts
  and Fay-Herriot small-area shrinkage. `tidy_svyglm_by()` gives the effect of
  a term in each level of an interacting factor; `tidy_svy_term()` reports
  coefficients on their own scale.
* New command-line tool `nhts`: list, search and explain the indicators, show the
  published values, download the data and calculate estimates from a terminal.
  `nhts_install_cli()` puts it on your `PATH`; `nhts_cli()` runs it from R.
* `nhts_indicators()` lists and searches the indicators.
* New logo.
* New articles: "Marriage, couples and women's travel" and "Free buses for
  women: what changed".
