test_that("weighted_mean and weighted_share handle weights and missing values", {
  expect_equal(weighted_mean(c(10, 20, NA), c(1, 3, 5)), 17.5)
  expect_equal(weighted_share(c(TRUE, FALSE, NA), c(3, 1, 10)), 75)
  expect_true(is.na(weighted_mean(c(NA_real_), c(1))))
  expect_true(is.na(weighted_share(c(NA), c(1))))
})

test_that("estimate_margins stacks all subsets with marginal labels", {
  path <- nhts_example()
  res <- estimate_margins(function(by) commute_time("student", by = by, path = path), "sector")
  expect_true("Rural+Urban" %in% res$sector)
  expect_true(all(c("Rural", "Urban") %in% res$sector))
})

test_that("whipple_index and myers_index return expected benchmarks", {
  # Uniform ages 10..79 give Whipple = 100 and Myers = 0
  ages <- 10:79
  expect_equal(whipple_index(ages), 100)
  expect_equal(myers_index(ages), 0)
  # Complete heaping on multiples of 5 gives Whipple = 500
  expect_equal(whipple_index(rep(c(25, 30, 35, 40), 5)), 500)
})

test_that("clock_minutes and display label formatters work cleanly", {
  expect_equal(clock_minutes(c("08:00", "08:30", "bad", NA), "minute"), c(0L, 30L, NA_integer_, NA_integer_))
  expect_equal(clock_minutes(c("08:00", "10:15"), "total"), c(480L, 615L))
  expect_equal(clean_state_name(c("Tamilnadu", "Puduchery", "Kerala")),
               c("Tamil Nadu", "Puducherry", "Kerala"))
  expect_equal(format_hour_band(c("07:00-08:00", "after 23:00")),
               c("7\u20138", "after 23:00"))
  expect_equal(short_mode_label("metro/suburban rail/monorail/tram", title_case = TRUE),
               "Metro & suburban rail")
})

test_that("MPCE groups, joins, commute cost, variance decomposition and profiles run on sample", {
  path <- nhts_example()
  hh  <- add_mpce_groups(nhts_read("households", path))
  per <- attach_household(nhts_read("persons", path), hh)
  sc  <- commuters("student", path)
  wc  <- attach_person(attach_household(commuters("worker", path), hh), per)

  expect_true(all(c("mpce", "mpce_q", "mpce_d", "has_motor_veh", "no_vehicle") %in% names(hh)))
  expect_true("mpce_q" %in% names(per))
  expect_true(all(c("mpce_q", "education") %in% names(wc)))

  hh2 <- add_household_commute_cost(hh, sc, wc)
  expect_true("comm_cost_rs" %in% names(hh2))
  expect_true(all(hh2$comm_cost_rs >= 0))

  vp <- vehicle_profile(hh, "sector")
  expect_true(all(c("group", "no_vehicle_pct", "motor_veh_pct", "n") %in% names(vp)))

  vd <- variance_decomposition(wc, "minutes")
  expect_equal(length(vd), 4L)
  expect_equal(sum(vd), 100, tolerance = 1e-6)

  hd <- hourly_departures(wc$leave_hour, wc$weight, "Work")
  expect_true(all(c("hour", "trips_m", "stream") %in% names(hd)))

  per$any_trip <- rep(c(TRUE, FALSE), length.out = nrow(per))
  cur <- daily_trip_curve(per, "any_trip", "Any trip")
  expect_true(all(c("sector", "gender", "age", "pct", "stream") %in% names(cur)))
})

test_that("nhts_cities and add_city_label tag urban districts cleanly", {
  c20 <- nhts_cities(include_satellites = FALSE)
  c26 <- nhts_cities(include_satellites = TRUE)
  expect_equal(length(unique(c20$city)), 20L)
  expect_equal(length(unique(c26$city)), 26L)

  df <- data.frame(
    sector = c("Urban", "Rural", "Urban", "Urban"),
    state_code = c("07", "07", "36", "27"),
    district = c("05", "05", "23", "21"),
    stringsAsFactors = FALSE
  )
  tagged <- add_city_label(df)
  expect_equal(tagged$city, c("Delhi NCT", NA_character_, "Hyderabad Metro", "Thane"))

  hh_s <- data.frame(
    hh_id = "h1", sector = "Urban", state_code = "07", district = "05", weight = 10,
    monthly_consumption_rs = 20000, has_two_wheeler = "yes", has_car = "no",
    has_bicycle = "no", has_auto = "no", n_overnight_trips_28d = 1L,
    stringsAsFactors = FALSE
  )
  per_s <- data.frame(
    hh_id = "h1", person_no = 1L, sector = "Urban", state_code = "07", district = "05",
    weight = 10, age = 30L, gender = "female", driving_licence = "yes", season_pass = "yes",
    stringsAsFactors = FALSE
  )
  sc_s <- data.frame(
    hh_id = "h1", sector = "Urban", state_code = "07", district = "05", weight = 10,
    minutes = 20, cost_both_rs = 300, stringsAsFactors = FALSE
  )
  wc_s <- data.frame(
    hh_id = "h1", person_no = 1L, sector = "Urban", state_code = "07", district = "05",
    weight = 10, minutes = 35, return_minutes = 35, work_hours = 8, cost_both_rs = 1200,
    leave_time = "08:30", mode_group = "bus", mode_secondary = "walk",
    stringsAsFactors = FALSE
  )
  ot_s <- data.frame(
    hh_id = "h1", sector = "Urban", state_code = "07", district = "05", weight = 10,
    minutes = 30, distance_km = 6, purpose = "shopping", stringsAsFactors = FALSE
  )
  ov_s <- data.frame(
    hh_id = "h1", sector = "Urban", state_code = "07", district = "05", weight = 10,
    mode = "Aircraft", stringsAsFactors = FALSE
  )
  cp <- city_profiles(hh_s, per_s, sc_s, wc_s, ot_s, ov_s, cities = "Delhi NCT")
  expect_equal(nrow(cp), 1L)
  expect_equal(cp$city, "Delhi NCT")
  expect_equal(cp$wc_min, 35)
  expect_equal(cp$p_transit, 100)
  expect_equal(cp$ot_spd, 12)
})

test_that("nhts_design and tidy survey helpers work with survey package", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "adjust")
  hh <- nhts_read("households", nhts_example())
  des <- nhts_design(hh)
  est <- survey::svymean(~monthly_consumption_rs, des, deff = TRUE)
  td <- tidy_svymean(est, labels = "Monthly consumption")
  expect_equal(nrow(td), 1L)
  expect_true(all(c("indicator", "estimate", "se", "ci_95", "rse_pct", "deff") %in% names(td)))

  hh$hi <- as.numeric(hh$monthly_consumption_rs > stats::median(hh$monthly_consumption_rs))
  hh$urb <- as.numeric(hh$sector == "Urban")
  mod <- survey::svyglm(hi ~ urb, design = nhts_design(hh), family = stats::quasibinomial())
  tm <- tidy_svyglm_term(mod, "urb", "Urban")
  expect_equal(tm$stage, "Urban")
  expect_true(tm$odds_ratio > 0)
})

test_that("Apple HIG palettes, formatters and themes return valid ggplot2 objects", {
  expect_equal(length(nhts_palette("series")), 8L)
  expect_equal(length(nhts_palette("blues")), 7L)
  expect_true("ink" %in% names(nhts_palette("neutral")))
  expect_equal(fmt_pct(50), "50%")
  expect_equal(fmt_min(30), "30 min")
  expect_equal(fmt_rs(1200), "Rs 1,200")
  expect_equal(fmt_kmh(15), "15 km/h")

  skip_if_not_installed("ggplot2")
  expect_s3_class(theme_nhts("x"), "theme")
  expect_s3_class(theme_nhts_map(), "theme")
  expect_s3_class(scale_fill_nhts_blues("Share"), "Scale")
})
