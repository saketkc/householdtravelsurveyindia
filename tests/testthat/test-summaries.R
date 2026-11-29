path <- nhts_example()

test_that("weighted_total and age_heaping agree with direct calculations", {
  hh <- nhts_read("households", path)
  tot <- weighted_total(hh, "sector", scale = 1e6)
  expect_equal(tot$total, as.numeric(tapply(hh$weight, hh$sector, sum)) / 1e6)
  expect_equal(tot$n, as.integer(table(hh$sector)))

  per <- nhts_read("persons", path)
  ah <- age_heaping(per, "sector")
  rural <- per$sector == "Rural"
  expect_equal(ah$whipple[ah$sector == "Rural"],
               round(whipple_index(per$age[rural], per$weight[rural]), 1))
  expect_equal(nrow(age_heaping(per)), 1L)
})

test_that("commute_burden and mpce_summary give one row per group", {
  hh <- add_mpce_groups(nhts_read("households", path))
  expect_equal(nrow(mpce_summary(hh)), nlevels(droplevels(hh$mpce_q)))
  hh <- add_household_commute_cost(hh, commuters("student", path), commuters("worker", path))
  cb <- commute_burden(hh, "sector")
  pay <- hh[hh$sector == "Urban" & hh$comm_cost_rs > 0, ]
  expect_equal(cb$paying_hh_share_pct[cb$sector == "Urban"],
               100 * sum(pay$comm_cost_rs * pay$weight) / sum(pay$monthly_consumption_rs * pay$weight))
  expect_equal(cb$n_paying[cb$sector == "Urban"], nrow(pay))
})

test_that("trip and workday summaries, record flags and peaks", {
  per <- nhts_read("persons", path)
  wc <- commuters("worker", path)
  flag <- has_record(per, wc)
  expect_equal(sum(flag), nrow(unique(wc[c("hh_id", "person_no")])))

  ot <- nhts_read("other_trips", path)
  expect_true("accompanied_pct" %in% names(trip_summary(ot, "sector")))
  expect_false("accompanied_pct" %in% names(trip_summary(nhts_read("work_trips", path), "sector")))

  wd <- workday_summary(wc, "sector")
  expect_equal(sum(wd$n), nrow(wc))
  expect_equal(has_secondary_mode(c(NA, "no secondary mode", "Walk")), c(FALSE, FALSE, TRUE))

  prof <- departure_profile("worker", by = "sector", bands = "hour", path = path)
  pk <- peak_band(prof, "sector")
  expect_equal(pk$pct[pk$sector == "Urban"], max(prof$pct[prof$sector == "Urban"]))
})

test_that("zero_fsu_excess and overnight_recall_lag", {
  hh <- nhts_read("households", path)
  hh$any_ov <- as.numeric(hh$n_overnight_trips_28d > 0)
  z <- zero_fsu_excess(hh, "any_ov", "sector")
  expect_equal(z$excess, z$obs_zero - z$exp_zero)
  expect_true(all(z$obs_zero >= 0 & z$obs_zero <= 100))

  lag <- overnight_recall_lag(nhts_read("overnight_trips", path), min_households = 2)
  expect_true(all(lag$lag_days >= 0 & lag$lag_days <= 27))
  expect_false(any(is.na(lag$lag_wk)))
})

test_that("estimate_margins passes named arguments to fn", {
  a <- estimate_margins(commute_time, "sector", who = "student", path = path)
  b <- estimate_margins(function(by) commute_time("student", by = by, path = path), "sector")
  expect_equal(a, b)
})

test_that("axis formatters", {
  expect_equal(fmt_abs_pct(c(-1.5, 2)), c("1.5%", "2%"))
  expect_equal(fmt_hour(c(5, 12)), c("05", "12"))
  expect_equal(fmt_key_label("Pune___Bus"), "Bus")
})
