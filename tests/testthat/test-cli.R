run <- function(...) .nhts_cli_main(c(..., "--no-color"))
text <- function(expr) paste(capture.output(expr), collapse = "\n")

test_that("nhts_install_cli() writes a launcher that runs the CLI and blocks -e injection", {
  expect_true(file.exists(nhts_cli_path()))
  dir <- withr::local_tempdir()
  expect_message(path <- nhts_install_cli(dir), "Installed")
  expect_error(nhts_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(nhts_install_cli(dir, overwrite = TRUE)))
  skip_on_cran()
  skip_on_os("windows")
  out <- system2(path, "help", stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("download", out)))
  inj <- suppressWarnings(
    system2(path, shQuote(c("-e", "cat('INJECTED')")), stdout = TRUE, stderr = TRUE)
  )
  expect_false(any(grepl("INJECTED", inj, fixed = TRUE)))
  expect_true(any(grepl("Unknown command", inj, fixed = TRUE)))
})

test_that("nhts_install_cli() does not write to the home directory without consent", {
  skip_if(interactive())
  expect_error(nhts_install_cli(), "No launcher directory")
})

test_that("nhts_cli() returns the exit status", {
  expect_output(expect_equal(nhts_cli(character(0)), 0L), "Usage: nhts")
  expect_message(expect_equal(nhts_cli("nope"), 1L), "Unknown command")
})

test_that("a wrong path never reads other data", {
  withr::local_envvar(NHTS_PATH = nhts_example())
  expect_equal(.nhts_cli_data_path(), nhts_example())
  expect_error(.nhts_cli_data_path(tempfile("no_data_")), "no NHTS data")
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "Data_NHTS_2025_2026.zip"))
  expect_equal(basename(.nhts_cli_data_path(dir)), "Data_NHTS_2025_2026.zip")
})

test_that("CLI discovery commands work without data", {
  expect_match(text(run("indicators")), "worker_mean_minutes", fixed = TRUE)
  expect_match(text(run("indicators", "vehcle", "--fuzzy")), "vehicle_ownership", fixed = TRUE)
  expect_message(text(run("indicators", "vehcle")), "--fuzzy")
  expect_match(text(run("explain", "worker_mode_share")), "36 factsheet values", fixed = TRUE)
  expect_error(run("explain", "worker_mode_shar"), "worker_mode_share")
  expect_match(text(run("factsheet", "student_cost_rs")), "443", fixed = TRUE)
  expect_match(text(run("tables")), "school_commute", fixed = TRUE)
  expect_match(text(run("vars", "weight|multiplier")), "0 rows|No", ignore.case = TRUE)
  expect_match(text(run("vars", "religion", "--table", "households")), "religion", fixed = TRUE)
  expect_error(run("vars", "religion", "--table", "nosuch"), "Unknown table")
  expect_match(text(run("labels", "return_mode")), "Bicycle", ignore.case = TRUE)
  expect_error(run("labels", "nosuch"), "no coded values")
  expect_match(text(run("completion", "bash")), "state district sector", fixed = TRUE)
  expect_error(run("indicators", "--bogus"), "Unknown option")
  expect_match(text(run("status", nhts_example())), "NHTS80HH.TXT", fixed = TRUE)
})

test_that("every indicator of the catalogue can be estimated", {
  expect_false(anyDuplicated(.NHTS_INDICATORS$name) > 0)
  for (name in .NHTS_INDICATORS$name) {
    res <- .nhts_indicator_estimate(name, "sector", nhts_example())
    expect_true(nrow(res) > 0 && is.numeric(res$value) && !anyNA(res$value), label = name)
  }
  published <- setdiff(unique(pib_factsheet()$indicator), .NHTS_INDICATORS$name)
  expect_true(all(grepl("^sample_|_to_10$|before_10$|bus_and_rail$", published)))
})

test_that("CLI estimates agree with the R functions and reject options that cannot apply", {
  est <- function(...) run("estimate", ..., "--path", nhts_example())
  csv <- withr::local_tempfile(fileext = ".csv")
  suppressMessages(est("worker_mode_share", "--by", "sector", "--category", "bus", "--out", csv))
  want <- mode_share("worker", by = "sector", path = nhts_example())
  want <- want[want$mode == "bus", ]
  got <- utils::read.csv(csv)
  expect_equal(got$value, want$pct, tolerance = 1e-6)
  expect_equal(got$sector, as.character(want$sector))

  expect_match(text(est("worker_mean_minutes", "--by", "district", "--top", "3")), "district_name", fixed = TRUE)
  expect_error(est("worker_mean_minutes", "--state", "Keralla"), "No state matches")
  expect_error(est("worker_mean_minutes", "--category", "bus"), "no categories")
  expect_error(est("worker_mode_share", "--category", "boat"), "No category")
  expect_error(est("worker_mean_minutes", "--by", "nosuch"), "not found")
  expect_error(est("worker_mean_minutes", "student_mean_minutes"), "Unexpected argument")
})

test_that("options that cannot work fail before the data is read", {
  est <- function(...) run("estimate", "worker_mean_minutes", ..., "--path", tempfile("no_data_"))
  expect_error(est("--format", "xls"), "Unsupported")
  expect_error(est("--format", "parquet"), "requires")
  expect_error(est("--append"), "only with DuckDB")
  expect_error(est("--out", tempdir()), "existing directory")
  expect_error(est("--category", "bus"), "no categories")
})

test_that("--state accepts the usual spellings and fails before the data is read", {
  expect_equal(.nhts_cli_states("Puducherry"), "Puduchery")
  expect_equal(.nhts_cli_states("puduchery"), "Puduchery")
  expect_equal(.nhts_cli_states("Tamil Nadu"), "Tamilnadu")
  expect_equal(.nhts_cli_states("Andaman & Nicobar"), "Andaman & N. Island")
  expect_equal(.nhts_cli_states("Andaman and Nicobar Islands"), "Andaman & N. Island")
  expect_equal(.nhts_cli_states("Dadra and Nagar Haveli"), "D & N. Haveli & Daman & Diu")
  for (s in .state_names()) expect_true(s %in% .nhts_cli_states(s))
  expect_error(run("estimate", "worker_mean_minutes", "--state", "Atlantis", "--path", tempfile()), "No state matches")
})

test_that("labels shows both code lists of hh_type", {
  out <- text(run("labels", "hh_type"))
  expect_match(out, "hh_type_rural", fixed = TRUE)
  expect_match(out, "hh_type_urban", fixed = TRUE)
})

test_that("the small-sample warning says what n counts", {
  est <- function(ind) text(run("estimate", ind, "--by", "state", "--path", nhts_example()))
  expect_message(est("worker_mode_share"), "records in the category")
  expect_message(est("worker_mean_minutes"), "not reliable")
})

test_that("explain shows the R call that gives the indicator", {
  expect_match(text(run("explain", "student_time_band")), 'commute_time("student", distribution = TRUE)', fixed = TRUE)
  expect_match(text(run("explain", "overnight_trips")), "overnight_trips()", fixed = TRUE)
})

test_that("a download that fails gives exit status 1", {
  local_mocked_bindings(nhts_download = function(dir) NULL)
  expect_equal(suppressMessages(nhts_cli(c("download", tempdir()))), 1L)
  local_mocked_bindings(nhts_download = function(dir) file.path(dir, .NHTS_ZIP))
  expect_equal(suppressMessages(nhts_cli(c("download", tempdir()))), 0L)
})

test_that("a category that nobody uses in a group has the value 0", {
  est <- function(by) .nhts_indicator_estimate("worker_mode_share", by, nhts_example())
  res <- est(c("state", "sector"))
  expect_true(all(table(res$state, res$sector) %in% c(0L, length(unique(res$category)))))
  want <- as.data.frame(mode_share("worker", by = c("state", "sector"), path = nhts_example()))
  expect_equal(sum(res$value), sum(want$pct))
  expect_true(all(res$value[res$n == 0] == 0))
  expect_equal(nrow(est(NULL)), length(unique(est(NULL)$category)))
  expect_error(run("labels", "mode", "--table", "persons"), "not|Unknown option")
})
