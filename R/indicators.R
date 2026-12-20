# column col of estimate a, in the row order of estimate m
.align <- function(a, m, by, col) {
  if (!length(by)) {
    return(a[[col]])
  }
  a[[col]][match(.key(m[by]), .key(a[by]))]
}

.workers <- c("self-employed", "regular wage/salaried employee", "casual labour")

#' Group transport modes
#'
#' Puts the 29 NHTS mode codes into the 11 groups used in the NHTS
#' factsheet: walk, bicycle, cycle rickshaw, two-wheeler (codes 11-13), car
#' (21-27, including taxis), auto-rickshaw (31-32), bus (41-44),
#' "metro/suburban rail/monorail/tram" (51-54), rail (61, inter-city train),
#' water (71) and others (81, 91, 92, 99: aircraft, tractor, animal cart,
#' others).
#'
#' @param mode A factor or character vector of mode labels, as in the
#'   `mode` columns of [nhts_read()].
#' @return A factor of mode groups.
#' @export
#' @examples
#' mode_group(c("Walk", "Metro rail", "Inter-city train"))
mode_group <- function(mode) {
  codes <- .extdata("nhts_codes.csv")
  codes <- codes[codes$var == "mode", ]
  code <- as.integer(codes$code[match(as.character(mode), codes$label)])
  groups <- c(
    "walk", "bicycle", "cycle rickshaw", "two-wheeler", "car", "auto-rickshaw",
    "bus", "metro/suburban rail/monorail/tram", "rail", "water", "others"
  )
  idx <- ifelse(code == 1, 1L, ifelse(code == 2, 2L, ifelse(code == 3, 3L,
    findInterval(code, c(11, 21, 31, 41, 51, 61, 71, 81)) + 3L
  )))
  factor(groups[idx], levels = groups)
}

#' Commuters to school or work
#'
#' Returns block 5.1 (students) or block 6.1 (workers with a fixed place of
#' work) with derived columns used by the commute functions:
#' `mode_group`, `return_mode_group`, `cost_both_rs` (monthly cost to and
#' from the institution or workplace), `time_band` and `departure_band`.
#'
#' Block 5.1 holds students (current weekly status code 4) of age 6 and
#' above who attend a basic course in person and travelled to it on at
#' least one of the last 90 travel days. Block 6.1 holds workers of age 15
#' and above with a fixed place of work 1 km or more away. The factsheet
#' uses all of them, also the workers who did not go to the workplace on the
#' travel day, and so does this package.
#'
#' @param who `"student"` or `"worker"`.
#' @param path Path to the data; see [nhts_read()].
#' @return A data frame, one row per commuter.
#' @export
#' @examples
#' head(commuters("student", nhts_example()))
commuters <- function(who = c("student", "worker"), path = Sys.getenv("NHTS_PATH")) {
  .commuters(match.arg(who), path, by = .person_fields)
}

.commuters <- function(who, path, by) {
  d <- .read_for(if (who == "student") "school_commute" else "work_commute", path, by)
  d$mode_group <- mode_group(d$mode)
  d$return_mode_group <- mode_group(d$return_mode)
  d$cost_both_rs <- d$cost_rs + d$return_cost_rs
  d$time_band <- time_band(d$minutes)
  d$departure_band <- departure_band(d$leave_time, who)
  d
}

#' Band travel times and departure times
#'
#' `time_band()` groups minutes into the factsheet bands (up to 30, 30-60,
#' ..., more than 180), each band closed on the right. `departure_band()`
#' groups clock times (`"hh:mm"`) into the factsheet bands for students or
#' workers, or into hours. Bands are closed on the right, as in the
#' factsheet: "07:00-08:00" holds 07:01 to 08:00, and 07:00 falls in the
#' band before.
#'
#' @param minutes Numeric vector of minutes.
#' @param time Character vector of times as `"hh:mm"`.
#' @param bands `"student"` or `"worker"` for the factsheet bands, or
#'   `"hour"` for one band per hour.
#' @return A factor.
#' @export
#' @examples
#' time_band(c(10, 30, 31, 200))
#' departure_band(c("07:00", "07:01", "09:30"), "student")
time_band <- function(minutes) {
  cut(minutes, c(-Inf, 30, 60, 90, 120, 150, 180, Inf),
    labels = c(
      "up to 30 min", "30-60 min", "60-90 min", "90-120 min",
      "120-150 min", "150-180 min", "more than 180 min"
    )
  )
}

#' @rdname time_band
#' @export
departure_band <- function(time, bands = c("student", "worker", "hour")) {
  bands <- match.arg(bands)
  h <- switch(bands,
    student = c(6, 7, 8, 9, 10, 11, 12, 14, 16),
    worker = c(6, 8, 10, 12, 16, 18, 20, 22),
    hour = 1:23
  )
  hm <- function(x) sprintf("%02d:00", x)
  labels <- c(
    paste("up to", hm(h[1])), paste0(hm(h[-length(h)]), "-", hm(h[-1])),
    paste("after", hm(h[length(h)]))
  )
  ok <- !is.na(.clock_hour(time))
  mins <- rep(NA_real_, length(time))
  mins[ok] <- as.integer(sub(":.*", "", time[ok])) * 60 + as.integer(sub(".*:", "", time[ok]))
  cut(mins, c(-Inf, h * 60, Inf), labels = labels)
}

#' Commute time to school or work
#'
#' Weighted mean minutes to reach the educational institution (students)
#' or the fixed workplace (workers) from the origin, and the share who take
#' 30 minutes or less. Factsheet: 23 minutes for students, 25 for workers;
#' 87.6% and 83.4% within 30 minutes.
#'
#' @param who `"student"` or `"worker"`.
#' @param by Optional grouping variables: `"sector"`, `"state"`,
#'   `"district"`, `"gender"`, `"age_group"`, and any other column of
#'   [commuters()].
#' @param distribution If `TRUE`, return the percentage distribution over
#'   time bands (factsheet figures 1 and 2) instead.
#' @inheritParams commuters
#' @return A data frame with the `by` columns, `mean_minutes`,
#'   `pct_within_30` and `n` (sample commuters); or, with `distribution =
#'   TRUE`, `time_band`, `pct`, `total` and `n`.
#' @export
#' @examples
#' commute_time("worker", by = "sector", path = nhts_example())
commute_time <- function(who = c("student", "worker"), by = NULL, distribution = FALSE,
                         path = Sys.getenv("NHTS_PATH")) {
  d <- .commuters(match.arg(who), path, by)
  if (distribution) {
    return(nhts_estimate(d, "time_band", by))
  }
  d$within_30 <- as.numeric(d$minutes <= 30)
  m <- nhts_estimate(d, "minutes", by)
  w <- nhts_estimate(d, "within_30", by)
  by <- .expand_by(by)
  out <- data.frame(m[by],
    mean_minutes = m$mean,
    pct_within_30 = 100 * .align(w, m, by, "mean"), n = m$n
  )
  if (!length(by)) out <- out[c("mean_minutes", "pct_within_30", "n")]
  out
}

#' Monthly commute cost
#'
#' Weighted mean monthly cost of travel to and from the educational
#' institution or the fixed workplace (onward plus return trip), in rupees.
#' Factsheet: Rs 443 per student and Rs 785 per worker. Students on free
#' passes report zero cost.
#'
#' @inheritParams commute_time
#' @return A data frame with the `by` columns, `mean_rs` and `n`.
#' @export
#' @examples
#' commute_cost("student", by = "sector", path = nhts_example())
commute_cost <- function(who = c("student", "worker"), by = NULL, path = Sys.getenv("NHTS_PATH")) {
  out <- nhts_estimate(.commuters(match.arg(who), path, by), "cost_both_rs", by)
  names(out)[names(out) == "mean"] <- "mean_rs"
  out[setdiff(names(out), "total")]
}

#' Departure-time profile
#'
#' Percentage of commuters by the usual time of leaving the origin for the
#' educational institution or fixed workplace (factsheet figures 3 and 4).
#' This shows when commuters set out. It is not a measure of traffic on the
#' roads.
#'
#' @inheritParams commute_time
#' @param bands `"factsheet"` for the bands of the factsheet figures, or
#'   `"hour"` for one band per hour.
#' @return A data frame with the `by` columns, `departure_band`, `pct`,
#'   `total` and `n`, with bands in time order.
#' @export
#' @examples
#' departure_profile("student", path = nhts_example())
departure_profile <- function(who = c("student", "worker"), by = NULL,
                              bands = c("factsheet", "hour"), path = Sys.getenv("NHTS_PATH")) {
  who <- match.arg(who)
  d <- .commuters(who, path, by)
  if (match.arg(bands) == "hour") d$departure_band <- departure_band(d$leave_time, "hour")
  out <- nhts_estimate(d, "departure_band", by)
  by <- .expand_by(by)
  out <- out[do.call(order, c(unname(as.list(out[by])), list(as.integer(out$departure_band)))), ]
  rownames(out) <- NULL
  out
}

#' Mode shares
#'
#' Percentage of travellers who use each mode of transport, as the
#' factsheet reports them. A traveller who uses two modes counts under both,
#' so shares can add up to more than 100.
#'
#' * `"student"`: students in block 5.1, by the primary mode to or from the
#'   institution (factsheet table 2).
#' * `"worker"`: workers who travel to a fixed workplace (block 6.1, both
#'   directions) or to a non-fixed one (block 7) (factsheet table 4).
#' * `"other"`: persons of age 6 and above with within-travel-day trips for
#'   other purposes (block 8).
#' * `"overnight"`: households with overnight trips in the last 28 travel
#'   days (block 9).
#'
#' With `level = "group"` a traveller counts once per mode group. With
#' `level = "code"` the 29 NHTS mode codes are used. The factsheet's
#' overnight shares (bus 55.8%, rail 17.7%, car 15.1%) are code-level
#' shares added up within each group, which counts a household that used
#' two kinds of bus twice; `level = "group"` gives bus 55.1% instead.
#'
#' @param who `"student"`, `"worker"`, `"other"` or `"overnight"`.
#' @param level `"group"` (see [mode_group()]) or `"code"`.
#' @inheritParams commute_time
#' @return A data frame with the `by` columns, `mode`, `pct`, `total` and
#'   `n`.
#' @export
#' @examples
#' mode_share("worker", by = "sector", path = nhts_example())
mode_share <- function(who = c("student", "worker", "other", "overnight"), by = NULL,
                       level = c("group", "code"), path = Sys.getenv("NHTS_PATH")) {
  who <- match.arg(who)
  level <- match.arg(level)
  person <- c("hh_id", "person_no")
  keep <- if (any(by %in% .person_fields)) .person_cols else setdiff(.person_cols, .person_fields)
  long <- switch(who,
    student = .stack(.commuters("student", path, by), c("mode", "return_mode")),
    worker = rbind(
      .stack(.commuters("worker", path, by), c("mode", "return_mode"), keep),
      .stack(.read_for("work_trips", path, by), "mode", keep)
    ),
    other = .stack(.read_for("other_trips", path, by), "mode"),
    overnight = .stack(nhts_read("overnight_trips", path), "mode")
  )
  unit <- if (who == "overnight") "hh_id" else person
  if (level == "group") long$mode <- mode_group(long$mode)
  nhts_any_share(long, "mode", unit = unit, by = by)
}

# Columns shared by blocks 6.1 and 7, so the two can be stacked.
.person_cols <- c(
  "hh_id", "person_no", "sector", "state", "state_code", "district",
  "nss_region", "weight", "gender", "age", "age_group", "activity_status"
)

# one row per record and mode column
.stack <- function(d, cols, keep = setdiff(names(d), cols)) {
  do.call(rbind, lapply(cols, function(m) {
    out <- d[keep]
    out$mode <- as.character(d[[m]])
    out
  }))
}

#' Trip rate
#'
#' Percentage of persons who make within-travel-day trips of 1 km or more.
#'
#' * `"student"`: students (current weekly status) of age 6 and above who
#'   travel to the educational institution of their basic course
#'   (factsheet table 1, 66.4%).
#' * `"worker"`: workers (current weekly status 1-3) of age 15 and above who
#'   travel to a fixed or non-fixed place of work (factsheet table 3,
#'   57.6%).
#' * `"other"`: persons of age 6 and above who made a trip for any other
#'   purpose on the travel day. Not in the factsheet.
#'
#' @param who `"student"`, `"worker"` or `"other"`.
#' @param by Optional grouping variables from [nhts_read()]`("persons")`.
#' @inheritParams commuters
#' @return A data frame with the `by` columns, `pct`, `total` (estimated
#'   persons who travel), `population` (estimated persons in the
#'   denominator) and `n` (sample persons in the denominator). To combine
#'   groups, divide the sum of `total` by the sum of `population`.
#' @export
#' @examples
#' trip_rate("student", by = "sector", path = nhts_example())
trip_rate <- function(who = c("student", "worker", "other"), by = NULL,
                      path = Sys.getenv("NHTS_PATH")) {
  who <- match.arg(who)
  p <- nhts_read("persons", path)
  key <- function(d) paste(d$hh_id, d$person_no)
  if (who == "student") {
    p <- p[p$activity_status %in% "student" & p$age >= 6, ]
    trav <- key(.read_for("school_commute", path, NULL))
  } else if (who == "worker") {
    p <- p[p$activity_status %in% .workers & p$age >= 15, ]
    trav <- c(key(.read_for("work_commute", path, NULL)), key(.read_for("work_trips", path, NULL)))
  } else {
    p <- p[p$age >= 6, ]
    trav <- key(.read_for("other_trips", path, NULL))
  }
  p$travels <- as.numeric(key(p) %in% trav)
  out <- nhts_estimate(p, "travels", by)
  out$pct <- 100 * out$mean
  p$one <- 1
  out$population <- .align(nhts_estimate(p, "one", by), out, .expand_by(by), "total")
  out[c(.expand_by(by), "pct", "total", "population", "n")]
}

#' Trip purposes
#'
#' Percentage of travellers with at least one trip for each purpose.
#'
#' * `"other"`: persons of age 6 and above with within-travel-day trips
#'   other than to the educational institution or to work (factsheet
#'   table 5). Nearly all of them also have a trip back home, so "return
#'   home from out of home activity" is close to 100%.
#' * `"overnight"`: households with overnight trips in the last 28 travel
#'   days (factsheet: 70.2% for socialising and religious practice).
#'
#' @param who `"other"` or `"overnight"`.
#' @inheritParams commute_time
#' @return A data frame with the `by` columns, `purpose`, `pct`, `total`
#'   and `n`.
#' @export
#' @examples
#' trip_purpose("overnight", path = nhts_example())
trip_purpose <- function(who = c("other", "overnight"), by = NULL, path = Sys.getenv("NHTS_PATH")) {
  who <- match.arg(who)
  if (who == "other") {
    return(nhts_any_share(.read_for("other_trips", path, by), "purpose", c("hh_id", "person_no"), by))
  }
  nhts_any_share(nhts_read("overnight_trips", path), "purpose", "hh_id", by)
}

#' Vehicle ownership
#'
#' Percentage of households that own each type of vehicle on the date of
#' survey, for household use or for commercial use.
#'
#' @param use `"household"` or `"commercial"`.
#' @param by Optional grouping variables from [nhts_read()]`("households")`.
#' @inheritParams commuters
#' @return A data frame with the `by` columns, `vehicle`, `pct`, `total`
#'   (estimated households) and `n`.
#' @export
#' @examples
#' vehicle_ownership(by = "sector", path = nhts_example())
vehicle_ownership <- function(use = c("household", "commercial"), by = NULL,
                              path = Sys.getenv("NHTS_PATH")) {
  prefix <- if (match.arg(use) == "household") "^has_(?!com_)" else "^has_com_"
  hh <- nhts_read("households", path)
  cols <- grep(prefix, names(hh), value = TRUE, perl = TRUE)
  out <- do.call(rbind, lapply(cols, function(v) {
    hh$owns <- as.numeric(hh[[v]] == "yes")
    e <- nhts_estimate(hh, "owns", by)
    data.frame(e[.expand_by(by)],
      vehicle = sub(prefix, "", v, perl = TRUE),
      pct = 100 * e$mean, total = e$total, n = e$n
    )
  }))
  .finish(out, .expand_by(by), "pct")
}

#' Overnight trips per household
#'
#' Weighted mean number of overnight trips per household in the last 28
#' travel days (a return trip counts as a separate trip), and the
#' percentage of households with at least one.
#'
#' @param by Optional grouping variables from [nhts_read()]`("households")`.
#' @inheritParams commuters
#' @return A data frame with the `by` columns, `mean_trips`,
#'   `pct_with_trip` and `n`.
#' @export
#' @examples
#' overnight_trips(by = "sector", path = nhts_example())
overnight_trips <- function(by = NULL, path = Sys.getenv("NHTS_PATH")) {
  hh <- nhts_read("households", path)
  hh$any <- as.numeric(hh$n_overnight_trips_28d > 0)
  m <- nhts_estimate(hh, "n_overnight_trips_28d", by)
  a <- nhts_estimate(hh, "any", by)
  by <- .expand_by(by)
  out <- data.frame(m[by],
    mean_trips = m$mean,
    pct_with_trip = 100 * .align(a, m, by, "mean"), n = m$n
  )
  if (!length(by)) out <- out[c("mean_trips", "pct_with_trip", "n")]
  out
}
