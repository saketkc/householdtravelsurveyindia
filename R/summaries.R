# split `data` by the columns `by`, apply `fun` to each part and stack the
# results after the group columns (in the order of split())
.by_group <- function(data, by, fun) {
  parts <- if (length(by)) split(data, data[by], drop = TRUE) else list(data)
  out <- do.call(rbind, lapply(parts, function(d) {
    res <- fun(d)
    if (length(by)) cbind(d[1, by, drop = FALSE], res, row.names = NULL) else res
  }))
  rownames(out) <- NULL
  out
}

#' Record counts, weighted totals and group summaries
#'
#' `table_inventory()` gives the number of records, FSUs and the weighted
#' total (in millions) of each table in a list. `weighted_total()` gives the
#' number of records `n` and the weighted total `total` (divided by `scale`)
#' for each group. `age_heaping()` gives [whipple_index()] and
#' [myers_index()] for each group.
#'
#' @param tables Named list of NHTS data frames.
#' @param data NHTS data frame with a `weight` column.
#' @param by Character vector of grouping columns, or `NULL` for one row.
#' @param scale Number that divides the weighted totals, for example `1e6`.
#' @param weight Name of the weight column.
#' @return A data frame.
#' @export
#' @examples
#' path <- nhts_example()
#' hh <- nhts_read("households", path)
#' table_inventory(list(households = hh))
#' weighted_total(hh, "sector", scale = 1e6)
#' age_heaping(nhts_read("persons", path), "sector")
table_inventory <- function(tables) {
  data.frame(
    table = names(tables),
    records = vapply(tables, nrow, integer(1)),
    fsus = vapply(tables, function(d) length(unique(d$fsu)), integer(1)),
    weighted_millions = round(vapply(tables, function(d) sum(d$weight) / 1e6, numeric(1)), 2),
    row.names = NULL
  )
}

#' @rdname table_inventory
#' @export
weighted_total <- function(data, by, scale = 1, weight = "weight") {
  .check_cols(data, c(by, weight))
  out <- stats::aggregate(list(total = data[[weight]]), data[by], function(x) sum(x) / scale)
  out$n <- stats::aggregate(list(n = data[[weight]]), data[by], length)$n
  out
}

#' @rdname table_inventory
#' @export
age_heaping <- function(data, by = NULL) {
  .check_cols(data, c(by, "age", "weight"))
  .by_group(data, by, function(d) {
    data.frame(
      whipple = round(whipple_index(d$age, d$weight), 1),
      myers = round(myers_index(d$age, d$weight), 1),
      n = nrow(d)
    )
  })
}

#' Household consumption and commute-cost burden by group
#'
#' `mpce_summary()` gives the median MPCE (unweighted), the weighted mean
#' monthly household consumption, the weighted mean household size and the
#' urban share of households for each group. `commute_burden()` gives, for
#' each group, the share of households that pay for commutes, the commute
#' cost as a percentage of consumption for all households and for paying
#' households, and the mean cost of paying households. The values of
#' `commute_burden()` are not rounded.
#'
#' @param households Data frame from [add_mpce_groups()] (`mpce_summary()`)
#'   or [add_household_commute_cost()] (`commute_burden()`).
#' @param by Character vector of grouping columns.
#' @return A data frame.
#' @export
#' @examples
#' path <- nhts_example()
#' hh <- add_mpce_groups(nhts_read("households", path))
#' mpce_summary(hh)
#' hh <- add_household_commute_cost(hh, commuters("student", path), commuters("worker", path))
#' commute_burden(hh, "sector")
mpce_summary <- function(households, by = "mpce_q") {
  .check_cols(households, c(by, "mpce", "monthly_consumption_rs", "hh_size", "sector", "weight"))
  .by_group(households, by, function(d) {
    data.frame(
      median_mpce_rs = round(stats::median(d$mpce)),
      mean_hh_exp_rs = round(weighted_mean(d$monthly_consumption_rs, d$weight)),
      mean_hh_size = round(weighted_mean(d$hh_size, d$weight), 2),
      urban_pct = round(weighted_share(d$sector == "Urban", d$weight), 1),
      n_hh = nrow(d)
    )
  })
}

#' @rdname mpce_summary
#' @export
commute_burden <- function(households, by) {
  .check_cols(households, c(by, "comm_cost_rs", "monthly_consumption_rs", "weight"))
  .by_group(households, by, function(d) {
    p <- d[d$comm_cost_rs > 0, ]
    data.frame(
      pct_paying = weighted_share(d$comm_cost_rs > 0, d$weight),
      all_hh_share_pct = 100 * sum(d$comm_cost_rs * d$weight) / sum(d$monthly_consumption_rs * d$weight),
      paying_hh_share_pct = 100 * sum(p$comm_cost_rs * p$weight) / sum(p$monthly_consumption_rs * p$weight),
      mean_cost_paying_rs = weighted_mean(p$comm_cost_rs, p$weight),
      n_paying = nrow(p)
    )
  })
}

#' Trip participation, trip and workday summaries by group
#'
#' `has_record()` is `TRUE` for each person of `persons` with at least one
#' record in `table` (match on `hh_id` and `person_no`).
#' `trip_participation()` gives, for each group, the percentage of persons
#' with any daily trip, with work travel, with work travel among workers, and
#' with other daily trips. `trip_summary()` gives the weighted mean distance,
#' duration, speed (trips with duration above 0 and speed below `max_speed`)
#' and cost of trips, and the percentage of trips with more than one
#' household member when the table has `n_members`. `workday_summary()` gives
#' the onward and return minutes, work hours, the length of the workday with
#' the commute, and the percentage of commuters with a secondary mode.
#' `has_secondary_mode()` is `TRUE` where a secondary mode is recorded.
#'
#' @param persons Data frame from [nhts_read()] `("persons")`. For
#'   `trip_participation()` it must have the logical columns `has_any`,
#'   `has_work`, `has_other` and `is_worker`.
#' @param table NHTS table with `hh_id` and `person_no`.
#' @param by Character vector of grouping columns.
#' @param trips Data frame from `nhts_read("work_trips")` or
#'   `nhts_read("other_trips")`.
#' @param max_speed Speeds (km/h) at or above this value are not used.
#' @param work_commute Data frame from `commuters("worker")`.
#' @param mode_secondary Vector of secondary mode labels.
#' @return A logical vector (`has_record()`, `has_secondary_mode()`) or a
#'   data frame.
#' @export
#' @examples
#' path <- nhts_example()
#' wt <- nhts_read("work_trips", path)
#' trip_summary(wt, "sector")
#' workday_summary(commuters("worker", path), "sector")
#' per <- nhts_read("persons", path)
#' table(has_record(per, wt))
trip_participation <- function(persons, by) {
  .check_cols(persons, c(by, "has_any", "has_work", "has_other", "is_worker", "weight"))
  .by_group(persons, by, function(d) {
    w <- d[d$is_worker, ]
    data.frame(
      any_trip_pct = round(weighted_share(d$has_any, d$weight), 1),
      work_travel_all_pct = round(weighted_share(d$has_work, d$weight), 1),
      work_travel_workers_pct = round(weighted_share(w$has_work, w$weight), 1),
      other_trip_pct = round(weighted_share(d$has_other, d$weight), 1),
      n = nrow(d)
    )
  })
}

#' @rdname trip_participation
#' @export
has_record <- function(persons, table) {
  .check_cols(persons, c("hh_id", "person_no"))
  .check_cols(table, c("hh_id", "person_no"))
  paste(persons$hh_id, persons$person_no) %in% paste(table$hh_id, table$person_no)
}

#' @rdname trip_participation
#' @export
trip_summary <- function(trips, by, max_speed = 120) {
  .check_cols(trips, c(by, "distance_km", "minutes", "cost_rs", "weight"))
  .by_group(trips, by, function(d) {
    speed <- ifelse(d$minutes > 0, d$distance_km / (d$minutes / 60), NA_real_)
    ok <- !is.na(speed) & speed < max_speed
    res <- data.frame(
      mean_km = round(weighted_mean(d$distance_km, d$weight), 1),
      mean_min = round(weighted_mean(d$minutes, d$weight), 1),
      speed_kmh = round(weighted_mean(speed[ok], d$weight[ok]), 1),
      mean_cost_rs = round(weighted_mean(d$cost_rs, d$weight), 1),
      n = nrow(d)
    )
    if ("n_members" %in% names(d)) {
      res <- cbind(accompanied_pct = round(weighted_share(d$n_members > 1, d$weight), 1), res)
    }
    res
  })
}

#' @rdname trip_participation
#' @export
workday_summary <- function(work_commute, by) {
  .check_cols(work_commute, c(by, "minutes", "return_minutes", "work_hours",
                              "mode_secondary", "weight"))
  .by_group(work_commute, by, function(d) {
    day <- d$work_hours + (d$minutes + d$return_minutes) / 60
    data.frame(
      onward_min = round(weighted_mean(d$minutes, d$weight), 1),
      return_min = round(weighted_mean(d$return_minutes, d$weight), 1),
      work_hrs = round(weighted_mean(d$work_hours, d$weight), 2),
      total_hrs = round(weighted_mean(day, d$weight), 2),
      multimodal_pct = round(weighted_share(has_secondary_mode(d$mode_secondary), d$weight), 1),
      n = nrow(d)
    )
  })
}

#' @rdname trip_participation
#' @export
has_secondary_mode <- function(mode_secondary) {
  !is.na(mode_secondary) & mode_secondary != "no secondary mode"
}

#' Departure peaks, zero-trip FSUs and overnight recall lag
#'
#' `peak_band()` gives, for each group of a departure profile, the row with
#' the highest `pct`. `zero_fsu_excess()` compares, for each group, the
#' percentage of FSUs where `x` is 0 for all households with the binomial
#' expectation `100 * (1 - p)^h` (`p` = unweighted share of households with
#' `x > 0`, `h` = households per FSU). `overnight_recall_lag()` gives the
#' outward overnight trips of households in FSUs with at least
#' `min_households` travelling households, with the days (`lag_days`, 0 to
#' 27) from the trip start to the latest trip end of the other households of
#' the FSU, and the week of that lag (`lag_wk`).
#'
#' @param profile Data frame from [departure_profile()].
#' @param by Character vector of grouping columns.
#' @param households Data frame from [nhts_read()] `("households")`.
#' @param x Name of a numeric 0/1 column in `households`.
#' @param overnight_trips Data frame from `nhts_read("overnight_trips")`.
#' @param min_households Minimum number of travelling households in an FSU
#'   (2 or more).
#' @return A data frame.
#' @export
#' @examples
#' path <- nhts_example()
#' hh <- nhts_read("households", path)
#' hh$any_ov <- as.numeric(hh$n_overnight_trips_28d > 0)
#' zero_fsu_excess(hh, "any_ov", "sector")
#' peak_band(departure_profile("worker", by = "sector", bands = "hour", path = path), "sector")
#' head(overnight_recall_lag(nhts_read("overnight_trips", path), min_households = 2))
peak_band <- function(profile, by) {
  .check_cols(profile, c(by, "pct"))
  .by_group(profile, by, function(d) d[which.max(d$pct), setdiff(names(d), by), drop = FALSE])
}

#' @rdname peak_band
#' @export
zero_fsu_excess <- function(households, x, by = "state") {
  .check_cols(households, c(by, "fsu", x))
  hh <- households[!is.na(households[[x]]), ]
  .by_group(hh, by, function(d) {
    zero <- tapply(d[[x]] == 0, d$fsu, all)
    p <- mean(d[[x]])
    per_fsu <- nrow(d) / length(zero)
    obs <- 100 * mean(zero)
    expected <- 100 * (1 - p)^per_fsu
    data.frame(n_fsu = length(zero), p = p, hh_per_fsu = per_fsu,
               obs_zero = obs, exp_zero = expected, excess = obs - expected)
  })
}

#' @rdname peak_band
#' @export
overnight_recall_lag <- function(overnight_trips, min_households = 4L) {
  .check_cols(overnight_trips, c("fsu", "hh_id", "purpose", "start_date", "end_date", "weight"))
  stopifnot(min_households >= 2)
  ov <- overnight_trips
  ov$sdate <- as.Date(ov$start_date, format = "%d%m%Y")
  ov$edate <- as.Date(ov$end_date, format = "%d%m%Y")
  out <- ov[ov$purpose != "return home from out of home activity" & !is.na(ov$sdate), ]

  # latest trip end of each household, in FSUs with enough travelling households
  hm <- stats::aggregate(edate ~ fsu + hh_id, data = ov[!is.na(ov$edate), ], FUN = max)
  cnt <- table(hm$fsu)
  hm <- hm[hm$fsu %in% names(cnt)[cnt >= min_households], ]
  hm <- hm[order(hm$fsu, -as.numeric(hm$edate)), ]
  # leave one out: the latest end of the other households is the FSU maximum,
  # or the second value for the household that has the maximum
  first <- !duplicated(hm$fsu)
  m1 <- stats::setNames(hm$edate[first], hm$fsu[first])
  rest <- hm[!first, ]
  second <- !duplicated(rest$fsu)
  m2 <- stats::setNames(rest$edate[second], rest$fsu[second])
  hm$loo_max <- as.Date(ifelse(hm$edate == m1[hm$fsu], m2[hm$fsu], m1[hm$fsu]), origin = "1970-01-01")

  idx <- match(paste(out$fsu, out$hh_id), paste(hm$fsu, hm$hh_id))
  out <- out[!is.na(idx), ]
  out$lag_days <- as.numeric(hm$loo_max[idx[!is.na(idx)]] - out$sdate)
  out <- out[!is.na(out$lag_days) & out$lag_days >= 0 & out$lag_days <= 27, ]
  out$lag_wk <- cut(out$lag_days, c(-1, 6, 13, 20, 27),
                    labels = c("Week 1 (Days 0-6)", "Week 2 (Days 7-13)",
                               "Week 3 (Days 14-20)", "Week 4 (Days 21-27)"))
  out
}
