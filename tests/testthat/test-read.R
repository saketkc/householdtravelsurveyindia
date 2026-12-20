test_that("every table of the sample reads with labels and weights", {
  path <- nhts_example()
  counts <- c(
    households = 600, persons = 2448, school_commute = 425, work_commute = 453,
    work_trips = 109, other_trips = 857, overnight_trips = 155
  )
  for (t in names(counts)) {
    x <- nhts_read(t, path)
    expect_equal(nrow(x), counts[[t]], info = t)
    expect_true(all(x$weight > 0), info = t)
    expect_true(all(levels(x$sector) == c("Rural", "Urban")), info = t)
    expect_false(anyNA(x$state), info = t)
  }
})

test_that("weight is the multiplier divided by 100 and state comes from the NSS region", {
  path <- nhts_example()
  raw <- readLines(file.path(path, "NHTS80HH.TXT"))[1]
  hh <- nhts_read("households", path)
  expect_equal(hh$weight[1], as.numeric(substr(raw, 137, 146)) / 100)
  expect_equal(hh$state_code[1], substr(raw, 18, 19))
  expect_equal(hh$hh_id[1], paste0(substr(raw, 29, 33), substr(raw, 34, 35)))
})

test_that("person blocks get the member's age, gender and status", {
  sc <- nhts_read("school_commute", nhts_example())
  expect_false(anyNA(sc$age))
  expect_true(all(sc$age >= 6))
  expect_true(all(sc$activity_status == "student"))
  expect_true(all(is.na(sc$leave_hour) | sc$leave_hour %in% 0:23))
})

test_that("CRLF line endings and wrong record lengths are handled", {
  dir <- withr::local_tempdir()
  for (f in list.files(nhts_example(), full.names = TRUE)) {
    writeLines(readLines(f), file.path(dir, basename(f)), sep = "\r\n")
  }
  expect_equal(nrow(nhts_read("households", dir)), 600)
  writeLines(c(readLines(file.path(dir, "NHTS80HH.TXT"))[1], "short"), file.path(dir, "NHTS80HH.TXT"))
  expect_error(nhts_read("households", dir), "not 146 characters")
})

test_that("a missing path gives a clear error", {
  withr::local_envvar(NHTS_PATH = "")
  expect_error(nhts_read("households"), "NHTS_PATH")
  expect_error(nhts_read("households", tempfile()), "Not found")
})

test_that("age groups follow the factsheet cut points", {
  expect_equal(
    as.character(age_group(c(5, 6, 14, 15, 29, 30, 59, 60))),
    c("0-5", "6-14", "6-14", "15-29", "15-29", "30-44", "45-59", "60+")
  )
})

test_that("indicators read persons only when a grouping variable needs it", {
  path <- nhts_example()
  clear <- function() rm(list = ls(.cache), envir = .cache)
  cached <- function(table) paste(normalizePath(path), table) %in% ls(.cache)
  withr::defer(clear())

  clear()
  work <- nhts_read("work_commute", path)
  by_gender <- mode_share("worker", by = "gender", path = path)
  by_state <- mode_share("worker", by = "state", path = path)

  clear()
  expect_equal(mode_share("worker", by = "state", path = path), by_state)
  commute_time("worker", path = path)
  trip_purpose("other", by = "sector", path = path)
  expect_false(cached("persons"))

  # the person fields are added to the stored table, in the same column order
  expect_identical(nhts_read("work_commute", path), work)
  expect_true(cached("persons"))
  # work_commute has the person fields now, work_trips does not
  expect_equal(mode_share("worker", by = "state", path = path), by_state)
  expect_equal(mode_share("worker", by = "gender", path = path), by_gender)
})
