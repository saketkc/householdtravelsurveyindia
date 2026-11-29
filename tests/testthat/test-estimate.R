df <- data.frame(
  mode = c("bus", "walk", "bus", "car"),
  minutes = c(20, 10, 35, 15),
  sector = c("Rural", "Rural", "Urban", "Urban"),
  weight = c(10, 5, 8, 2)
)

test_that("shares and means are ratios of weighted totals", {
  s <- nhts_estimate(df, "mode")
  expect_equal(s$pct[s$mode == "bus"], 100 * 18 / 25)
  expect_equal(sum(s$pct), 100)
  expect_equal(s$total[s$mode == "bus"], 18)
  m <- nhts_estimate(df, "minutes", by = "sector")
  expect_equal(m$mean[m$sector == "Rural"], (20 * 10 + 10 * 5) / 15)
  expect_equal(m$n, c(2L, 2L))
})

test_that("a unit with two values counts under both", {
  trips <- data.frame(person = c(1, 1, 2, 3), mode = c("bus", "walk", "bus", "car"),
                      weight = c(10, 10, 5, 5))
  s <- nhts_any_share(trips, "mode", unit = "person")
  expect_equal(s$pct[s$mode == "bus"], 100 * 15 / 20)
  expect_equal(s$pct[s$mode == "walk"], 100 * 10 / 20)
  expect_gt(sum(s$pct), 100)
  # The same mode twice for one person counts once.
  twice <- rbind(trips, data.frame(person = 1, mode = "bus", weight = 10))
  expect_equal(nhts_any_share(twice, "mode", unit = "person"), s)
})

test_that("district estimates are always grouped by state too", {
  d <- data.frame(state_code = c("01", "02"), state = c("A", "B"), district = c("01", "01"),
                  x = c(1, 3), weight = c(1, 1))
  e <- nhts_estimate(d, "x", by = "district")
  expect_equal(nrow(e), 2)
  expect_true(all(c("state_code", "state", "district") %in% names(e)))
})

test_that("missing columns give a clear error", {
  expect_error(nhts_estimate(df, "nope"), "not found")
})
