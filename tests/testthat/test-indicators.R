test_that("time bands are closed on the right", {
  expect_equal(as.character(time_band(c(30, 30.5, 60, 181))),
               c("up to 30 min", "30-60 min", "30-60 min", "more than 180 min"))
})

test_that("departure bands are closed on the right", {
  expect_equal(as.character(departure_band(c("06:00", "07:00", "07:01", "16:01"), "student")),
               c("up to 06:00", "06:00-07:00", "07:00-08:00", "after 16:00"))
  expect_equal(as.character(departure_band(c("08:00", "08:01", "10:00"), "worker")),
               c("06:00-08:00", "08:00-10:00", "08:00-10:00"))
  expect_true(is.na(departure_band("25:00", "hour")))
})

test_that("all 29 mode codes fall in one of the 11 factsheet groups", {
  codes <- utils::read.csv(system.file("extdata", "nhts_codes.csv", package = "householdtravelsurveyindia"))
  m <- codes[codes$var == "mode", ]
  g <- mode_group(m$label)
  expect_false(anyNA(g))
  expect_equal(as.character(g[m$code %in% 51:54]), rep("metro/suburban rail/monorail/tram", 4))
  expect_equal(as.character(g[m$code == 61]), "rail")
  expect_equal(as.character(g[m$code %in% 21:27]), rep("car", 7))
  expect_equal(as.character(g[m$code %in% c(81, 91, 92, 99)]), rep("others", 4))
})

test_that("trip rates match a direct calculation on the sample", {
  path <- nhts_example()
  p <- nhts_read("persons", path)
  sc <- nhts_read("school_commute", path)
  st <- p[p$activity_status %in% "student" & p$age >= 6, ]
  hit <- paste(st$hh_id, st$person_no) %in% paste(sc$hh_id, sc$person_no)
  expect_equal(trip_rate("student", path = path)$pct, 100 * sum(st$weight * hit) / sum(st$weight))
  r <- trip_rate("worker", by = "sector", path = path)
  expect_equal(r$total / r$population, r$pct / 100)
})

test_that("commute functions return one row per group", {
  path <- nhts_example()
  t <- commute_time("worker", by = "sector", path = path)
  expect_equal(nrow(t), 2)
  expect_true(all(t$pct_within_30 >= 0 & t$pct_within_30 <= 100))
  w <- commuters("worker", path)
  expect_equal(commute_cost("worker", path = path)$mean_rs,
               sum(w$weight * (w$cost_rs + w$return_cost_rs)) / sum(w$weight))
  d <- commute_time("student", distribution = TRUE, path = path)
  expect_equal(sum(d$pct), 100)
  dp <- departure_profile("worker", bands = "hour", path = path)
  expect_equal(sum(dp$pct), 100)
  expect_false(is.unsorted(as.integer(dp$departure_band)))
})

test_that("mode and purpose shares count each unit once per value", {
  path <- nhts_example()
  m <- mode_share("student", path = path)
  expect_gte(sum(m$pct), 100)
  o <- mode_share("overnight", level = "code", path = path)
  expect_true(all(o$pct <= 100))
  expect_true(any(trip_purpose("other", path = path)$pct > 90))
  v <- vehicle_ownership(path = path)
  expect_setequal(v$vehicle, c("bicycle", "two_wheeler", "rickshaw", "auto", "car", "tractor", "boat", "other"))
})
