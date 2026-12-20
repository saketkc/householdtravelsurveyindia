# names match pib_factsheet() where one exists
.NHTS_INDICATORS <- local({
  x <- matrix(c(
    "student_trip_rate", "Trip rate", "Students of age 6 and above who travel to the educational institution", "percent", "trip_rate", "student", "pct", "",
    "worker_trip_rate", "Trip rate", "Workers of age 15 and above who travel to work", "percent", "trip_rate", "worker", "pct", "",
    "other_trip_rate", "Trip rate", "Persons of age 6 and above with a trip for another purpose on the travel day", "percent", "trip_rate", "other", "pct", "",
    "student_mean_minutes", "Commute time", "Mean minutes to the educational institution", "minutes", "commute_time", "student", "mean_minutes", "",
    "worker_mean_minutes", "Commute time", "Mean minutes to the fixed workplace", "minutes", "commute_time", "worker", "mean_minutes", "",
    "student_within_30", "Commute time", "Students who reach the institution in 30 minutes or less", "percent", "commute_time", "student", "pct_within_30", "",
    "worker_within_30", "Commute time", "Workers who reach the fixed workplace in 30 minutes or less", "percent", "commute_time", "worker", "pct_within_30", "",
    "student_time_band", "Commute time", "Students by travel time to the institution", "percent", "commute_time", "student", "pct", "time_band",
    "worker_time_band", "Commute time", "Workers by travel time to the fixed workplace", "percent", "commute_time", "worker", "pct", "time_band",
    "student_departure", "Departure time", "Students by the usual time of leaving", "percent", "departure_profile", "student", "pct", "departure_band",
    "worker_departure", "Departure time", "Workers by the usual time of leaving", "percent", "departure_profile", "worker", "pct", "departure_band",
    "student_cost_rs", "Commute cost", "Mean monthly cost to and from the educational institution, per student", "rupees", "commute_cost", "student", "mean_rs", "",
    "worker_cost_rs", "Commute cost", "Mean monthly cost to and from the fixed workplace, per worker", "rupees", "commute_cost", "worker", "mean_rs", "",
    "student_mode_share", "Mode of transport", "Students who use each mode (a student can use more than one)", "percent", "mode_share", "student", "pct", "mode",
    "worker_mode_share", "Mode of transport", "Workers who use each mode (a worker can use more than one)", "percent", "mode_share", "worker", "pct", "mode",
    "other_trip_mode_share", "Mode of transport", "Persons with trips for other purposes who use each mode", "percent", "mode_share", "other", "pct", "mode",
    "overnight_mode_share", "Mode of transport", "Households with overnight trips that use each mode", "percent", "mode_share", "overnight", "pct", "mode",
    "other_trip_purpose", "Trip purpose", "Persons with trips for other purposes, by purpose", "percent", "trip_purpose", "other", "pct", "purpose",
    "overnight_purpose", "Trip purpose", "Households with overnight trips, by purpose", "percent", "trip_purpose", "overnight", "pct", "purpose",
    "overnight_trips", "Overnight trips", "Mean overnight trips per household in the last 28 travel days", "trips", "overnight_trips", "", "mean_trips", "",
    "overnight_households", "Overnight trips", "Households with an overnight trip in the last 28 travel days", "percent", "overnight_trips", "", "pct_with_trip", "",
    "vehicle_ownership", "Vehicles", "Households that own each vehicle for household use", "percent", "vehicle_ownership", "household", "pct", "vehicle",
    "commercial_vehicle_ownership", "Vehicles", "Households that own each vehicle for commercial use", "percent", "vehicle_ownership", "commercial", "pct", "vehicle"
  ), ncol = 8L, byrow = TRUE)
  colnames(x) <- c("name", "topic", "label", "unit", "fun", "arg", "column", "category")
  as.data.frame(x)
})

.NHTS_TABLE_LABELS <- c(
  households = "Household: size, social group, vehicles, spending, number of overnight trips",
  persons = "Person: age, gender, education, activity status",
  school_commute = "Usual trip of students to the educational institution",
  work_commute = "Usual trip of workers to a fixed workplace",
  work_trips = "Trips on the travel day to a workplace that is not fixed",
  other_trips = "Trips on the travel day for other purposes",
  overnight_trips = "Overnight trips of the household in the last 28 travel days"
)

#' List or search the NHTS indicators
#'
#' The catalogue of the indicators that this package can estimate. It works
#' without the data. The `fun` and `arg` columns give the function that
#' calculates the indicator and its first argument. Where the factsheet
#' publishes an indicator, `name` is also its name in [pib_factsheet()].
#'
#' @param search Optional text to find in the name, topic or label, in any
#'   case.
#' @param topic Optional topic, in any case, for example `"Commute time"`.
#' @param fuzzy If `TRUE`, `search` also matches near-spellings. The best match
#'   is first.
#' @param fuzzy_threshold Minimum similarity (0-1) for `fuzzy = TRUE`.
#' @return A data frame with `name`, `topic`, `label`, `unit`, `fun`, `arg`,
#'   `column` and `category` (plus `similarity` when `fuzzy = TRUE`).
#' @seealso [nhts_cli()]
#' @export
#' @examples
#' nhts_indicators("commute")
#' nhts_indicators("vehcle", fuzzy = TRUE)
nhts_indicators <- function(search = NULL, topic = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .nhts_filter_catalogue(.NHTS_INDICATORS, search, topic, fuzzy, fuzzy_threshold)
}

# arguments of the indicator function, without by and path
.nhts_indicator_args <- function(ind) {
  c(if (nzchar(ind$arg)) list(ind$arg), if (ind$category == "time_band") list(distribution = TRUE))
}

# one row per group and category: by columns, category, value, n
.nhts_indicator_estimate <- function(name, by = NULL, path) {
  ind <- .NHTS_INDICATORS[.NHTS_INDICATORS$name == name, ]
  res <- do.call(ind$fun, c(.nhts_indicator_args(ind), list(by = by, path = path)))
  by <- .expand_by(by)
  out <- res[by]
  if (nzchar(ind$category)) out$category <- res[[ind$category]]
  out$value <- res[[ind$column]]
  out$n <- res$n
  out <- as.data.frame(lapply(out, function(x) if (is.factor(x)) as.character(x) else x))
  if (nzchar(ind$category)) out <- .nhts_fill_categories(out, by)
  if ("district" %in% by) add_district_names(out) else out
}

# estimators return no row for an unused category; its value is 0
.nhts_fill_categories <- function(out, by) {
  groups <- if (length(by)) unique(out[by]) else data.frame(row.names = 1L)
  values <- unique(out$category)
  grid <- groups[rep(seq_len(nrow(groups)), each = length(values)), , drop = FALSE]
  grid$category <- rep(values, nrow(groups))
  new <- grid[!.key(grid) %in% .key(out[names(grid)]), , drop = FALSE]
  if (!nrow(new)) {
    return(out)
  }
  new$value <- 0
  new$n <- 0L
  res <- rbind(out, new)
  # keep new rows with their group
  if (length(by)) res <- res[order(match(.key(res[by]), .key(groups))), ]
  rownames(res) <- NULL
  res
}

.nhts_filter_catalogue <- function(out, search, topic, fuzzy, fuzzy_threshold) {
  if (length(fuzzy) != 1L || !is.logical(fuzzy) || is.na(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be {.code TRUE} or {.code FALSE}.")
  }
  if (length(fuzzy_threshold) != 1L || !is.numeric(fuzzy_threshold) ||
    !is.finite(fuzzy_threshold) || fuzzy_threshold < 0 || fuzzy_threshold > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a single number between 0 and 1.")
  }
  if (!is.null(topic)) {
    if (!.is_scalar_string(topic)) cli::cli_abort("{.arg topic} must be a single non-empty string.")
    topics <- unique(out$topic)
    if (!tolower(topic) %in% tolower(topics)) {
      cli::cli_abort(c("x" = "Unknown topic {.val {topic}}.", "i" = "Available topics: {.val {topics}}"))
    }
    out <- out[tolower(out$topic) == tolower(topic), ]
  }
  if (!is.null(search)) {
    if (!.is_scalar_string(search)) cli::cli_abort("{.arg search} must be a single non-empty string.")
    if (fuzzy) {
      out$similarity <- .nhts_fuzzy_score(search, out$name, out$label, out$topic)
      out <- out[out$similarity >= fuzzy_threshold, ]
      out <- out[order(-out$similarity), ]
    } else {
      out <- out[grepl(tolower(search), tolower(paste(out$name, out$topic, out$label)), fixed = TRUE), ]
    }
  }
  out
}
