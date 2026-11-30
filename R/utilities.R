#' Survey-weighted mean and percentage share
#'
#' `weighted_mean()` calculates the survey-weighted mean of a numeric vector.
#' `weighted_share()` calculates the survey-weighted percentage (0 to 100) of
#' observations where a logical condition is `TRUE`. Both follow the NSO ratio
#' of weighted totals and ignore observations where either argument is missing.
#'
#' @param x Numeric vector of values.
#' @param cond Logical vector of conditions.
#' @param weight Numeric vector of survey weights.
#' @return A single numeric value (`NA_real_` if no complete observations exist).
#' @export
#' @examples
#' weighted_mean(c(10, 20, 30), c(1, 2, 1))
#' weighted_share(c(TRUE, FALSE, TRUE), c(2, 3, 5))
weighted_mean <- function(x, weight) {
  ok <- !is.na(x) & !is.na(weight)
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * weight[ok]) / sum(weight[ok])
}

#' @rdname weighted_mean
#' @export
weighted_share <- function(cond, weight) {
  ok <- !is.na(cond) & !is.na(weight)
  if (!any(ok)) return(NA_real_)
  100 * sum(weight[ok & cond]) / sum(weight[ok])
}

#' Estimate an indicator across all marginal combinations of grouping columns
#'
#' Calls `fn(by = by, ...)` for every subset of `dims` (from `NULL` for the
#' overall estimate up to all columns in `dims`) and stacks the results into
#' one data frame. Omitted grouping columns are filled with `"all"` or the
#' matching label in `all_label`.
#'
#' @param fn Function with an argument `by` (character vector or `NULL`)
#'   that returns a data frame of estimates, for example [commute_time()].
#' @param dims Character vector of grouping column names.
#' @param all_label Named character vector of total labels for omitted columns.
#' @param ... Other arguments to `fn`. Give them by name.
#' @return A combined data frame covering all `2^length(dims)` marginals.
#' @export
#' @examples
#' estimate_margins(commute_time, "sector", who = "student", path = nhts_example())
estimate_margins <- function(fn, dims, all_label = c(sector = "Rural+Urban", gender = "person"), ...) {
  sets <- unlist(
    lapply(0:length(dims), function(k) utils::combn(dims, k, simplify = FALSE)),
    recursive = FALSE
  )
  out <- do.call(rbind, lapply(sets, function(by) {
    res <- fn(by = if (length(by)) by else NULL, ...)
    for (d in setdiff(dims, by)) {
      res[[d]] <- if (d %in% names(all_label)) all_label[[d]] else "all"
    }
    for (d in dims) res[[d]] <- as.character(res[[d]])
    res
  }))
  rownames(out) <- NULL
  out
}

#' Demographic age-heaping indices
#'
#' `whipple_index()` measures digit preference on terminal ages 0 and 5 across
#' ages 23 to 62 (`100` = no heaping, `>= 175` = very rough on the UN scale).
#' `myers_index()` calculates Myers' Blended Index across ages 10 to 79 (`0` =
#' uniform terminal digits, `90` = complete heaping on a single digit).
#'
#' @param age Numeric vector of ages in completed years.
#' @param weight Optional numeric vector of survey weights. Defaults to equal
#'   weights (`1` per observation).
#' @return A single numeric index value.
#' @export
#' @examples
#' ages <- rep(20:65, each = 10)
#' whipple_index(ages)
#' myers_index(ages)
whipple_index <- function(age, weight = NULL) {
  if (is.null(weight)) weight <- rep(1, length(age))
  ok <- !is.na(age) & !is.na(weight) & age >= 23 & age <= 62
  100 * 5 * sum(weight[ok & (age %% 5 == 0)]) / sum(weight[ok])
}

#' @rdname whipple_index
#' @export
myers_index <- function(age, weight = NULL) {
  if (is.null(weight)) weight <- rep(1, length(age))
  ok <- !is.na(age) & !is.na(weight)
  age <- age[ok]
  weight <- weight[ok]
  s1 <- vapply(0:9, function(d) {
    sum(weight[age >= (10 + d) & age <= (60 + d) & (age %% 10 == d)])
  }, numeric(1))
  s2 <- vapply(0:9, function(d) {
    sum(weight[age >= (20 + d) & age <= (70 + d) & (age %% 10 == d)])
  }, numeric(1))
  blended <- (1:10) * s1 + (9:0) * s2
  0.5 * sum(abs(100 * blended / sum(blended) - 10))
}

#' Extract minutes from clock time strings
#'
#' Parses `"hh:mm"` strings into either the minute within the hour (`0` to
#' `59`) or total minutes since midnight (`0` to `1439`). Invalid or missing
#' strings return `NA_integer_`.
#'
#' @param time Character vector of times in `"hh:mm"` format.
#' @param part `"minute"` for the minute component (`0` to `59`) or `"total"`
#'   for total minutes since `00:00`.
#' @return An integer vector.
#' @export
#' @examples
#' clock_minutes(c("08:00", "08:30", "10:15"), "minute")
#' clock_minutes(c("08:00", "08:30", "10:15"), "total")
clock_minutes <- function(time, part = c("minute", "total")) {
  part <- match.arg(part)
  x <- as.character(time)
  h <- suppressWarnings(as.integer(sub(":.*", "", x)))
  m <- suppressWarnings(as.integer(sub(".*:", "", x)))
  ok <- grepl("^\\d{1,2}:\\d{2}$", x) & h %in% 0:23 & m %in% 0:59
  if (part == "minute") return(ifelse(ok, m, NA_integer_))
  ifelse(ok, h * 60L + m, NA_integer_)
}

#' Format NHTS state, mode and departure-hour labels for display
#'
#' `clean_state_name()` corrects NSO state label spellings for charts and
#' tables (`"Tamilnadu"` to `"Tamil Nadu"`, `"Puduchery"` to `"Puducherry"`,
#' and compact union-territory names). `format_hour_band()` formats hourly
#' bands (`"07:00-08:00"`) into compact en-dash strings (`"7\u20138"`).
#' `short_mode_label()` shortens the metro/suburban rail group name and
#' optionally capitalises the first letter.
#'
#' @param x Character or factor vector of state names.
#' @param band Character or factor vector of departure-time bands.
#' @param mode Character or factor vector of mode labels.
#' @param title_case If `TRUE`, capitalise the first letter of each mode label.
#' @return A character vector.
#' @export
#' @examples
#' clean_state_name(c("Tamilnadu", "Puduchery", "Kerala"))
#' format_hour_band(c("07:00-08:00", "08:00-09:00"))
#' short_mode_label("metro/suburban rail/monorail/tram", title_case = TRUE)
clean_state_name <- function(x) {
  out <- as.character(x)
  map <- c(
    "Tamilnadu" = "Tamil Nadu",
    "Puduchery" = "Puducherry",
    "D & N. Haveli & Daman & Diu" = "DNH & Daman & Diu",
    "Andaman & N. Island" = "Andaman & Nicobar"
  )
  hit <- out %in% names(map)
  out[hit] <- unname(map[out[hit]])
  out
}

#' @rdname clean_state_name
#' @export
format_hour_band <- function(band) {
  out <- as.character(band)
  ok <- !is.na(out) & grepl("^\\d\\d:00-\\d\\d:00$", out)
  out[ok] <- paste0(as.integer(substr(out[ok], 1, 2)), "\u2013",
                    as.integer(substr(out[ok], 7, 8)))
  out
}

#' @rdname clean_state_name
#' @export
short_mode_label <- function(mode, title_case = FALSE) {
  out <- sub("metro/suburban rail/monorail/tram", "metro & suburban rail", as.character(mode))
  if (title_case) out <- paste0(toupper(substr(out, 1, 1)), substr(out, 2, nchar(out)))
  out
}

#' Add MPCE quintiles, deciles and vehicle flags to households
#'
#' Calculates per-capita monthly consumption expenditure
#' (`mpce = monthly_consumption_rs / hh_size`), person-weighted national
#' quintiles (`mpce_q`) and deciles (`mpce_d`), and motorised/zero-vehicle
#' flags (`has_motor_veh`, `no_vehicle`) on the `households` table.
#'
#' @param households Data frame from `nhts_read("households")`.
#' @return `households` with added columns `mpce`, `mpce_q`, `mpce_d`,
#'   `has_motor_veh` and `no_vehicle`.
#' @export
#' @examples
#' hh <- add_mpce_groups(nhts_read("households", nhts_example()))
#' table(hh$mpce_q)
add_mpce_groups <- function(households) {
  .check_cols(households, c("monthly_consumption_rs", "hh_size", "weight"))
  hh <- households
  hh$mpce <- hh$monthly_consumption_rs / hh$hh_size
  ord <- order(hh$mpce)
  cum_pop <- cumsum(hh$weight[ord] * hh$hh_size[ord]) / sum(hh$weight * hh$hh_size)
  q_lbl <- c("Q1 (Poorest)", "Q2", "Q3", "Q4", "Q5 (Richest)")
  hh$mpce_q <- NA_character_
  hh$mpce_d <- NA_character_
  hh$mpce_q[ord] <- as.character(cut(cum_pop, c(0, 0.2, 0.4, 0.6, 0.8, 1.01),
                                     labels = q_lbl, include.lowest = TRUE))
  hh$mpce_d[ord] <- as.character(cut(cum_pop, c(seq(0, 0.9, 0.1), 1.01),
                                     labels = paste0("D", 1:10), include.lowest = TRUE))
  hh$mpce_q <- factor(hh$mpce_q, levels = q_lbl)
  hh$mpce_d <- factor(hh$mpce_d, levels = paste0("D", 1:10))
  if (all(c("has_two_wheeler", "has_car") %in% names(hh))) {
    hh$has_motor_veh <- hh$has_two_wheeler == "yes" | hh$has_car == "yes"
  }
  veh_cols <- c("has_bicycle", "has_two_wheeler", "has_rickshaw", "has_auto",
                "has_car", "has_tractor", "has_boat", "has_other")
  if (all(veh_cols %in% names(hh))) {
    hh$no_vehicle <- Reduce(`&`, lapply(veh_cols, function(v) hh[[v]] == "no"))
  }
  hh
}

#' Attach household or person attributes onto an NHTS table
#'
#' `match()`-based joins that copy selected columns from `households`
#' (by `hh_id`) or `persons` (by `hh_id` and `person_no`) onto another NHTS
#' table, skipping columns that already exist in `data`.
#'
#' @param data Target NHTS data frame.
#' @param households Data frame from `nhts_read("households")`.
#' @param persons Data frame from `nhts_read("persons")`.
#' @param cols Character vector of columns to copy. Defaults to common
#'   socio-economic, vehicle and individual mobility fields.
#' @return `data` with the requested columns added.
#' @export
#' @examples
#' path <- nhts_example()
#' hh <- add_mpce_groups(nhts_read("households", path))
#' per <- attach_household(nhts_read("persons", path), hh)
#' head(per[c("hh_id", "age", "mpce_q")])
attach_household <- function(data, households,
                             cols = c("sub_round", "hh_size", "hh_type", "religion",
                                      "social_group", "monthly_consumption_rs",
                                      "mpce", "mpce_q", "mpce_d", "has_two_wheeler",
                                      "n_two_wheeler", "has_car", "has_bicycle",
                                      "has_motor_veh", "no_vehicle")) {
  .check_cols(data, "hh_id")
  .check_cols(households, "hh_id")
  cols <- intersect(cols, names(households))
  cols <- setdiff(cols, names(data))
  idx <- match(data$hh_id, households$hh_id)
  for (col in cols) data[[col]] <- households[[col]][idx]
  data
}

#' @rdname attach_household
#' @export
attach_person <- function(data, persons,
                          cols = c("marital_status", "education", "driving_licence",
                                   "season_pass", "pass_type", "work_from_home",
                                   "wfh_internet")) {
  .check_cols(data, c("hh_id", "person_no"))
  .check_cols(persons, c("hh_id", "person_no"))
  cols <- intersect(cols, names(persons))
  cols <- setdiff(cols, names(data))
  idx <- match(paste(data$hh_id, data$person_no), paste(persons$hh_id, persons$person_no))
  for (col in cols) data[[col]] <- persons[[col]][idx]
  data
}

#' Sum monthly school and work commute spending per household
#'
#' Adds a `comm_cost_rs` column to `households` equal to the total monthly
#' onward-plus-return commute expenditure across all school commuters (block
#' 5.1) and fixed-workplace commuters (block 6.1) in each household.
#'
#' @param households Data frame from `nhts_read("households")`.
#' @param school_commute Data frame from `commuters("student")`.
#' @param work_commute Data frame from `commuters("worker")`.
#' @return `households` with numeric column `comm_cost_rs`.
#' @export
#' @examples
#' path <- nhts_example()
#' hh <- add_household_commute_cost(
#'   nhts_read("households", path),
#'   commuters("student", path),
#'   commuters("worker", path)
#' )
#' summary(hh$comm_cost_rs)
add_household_commute_cost <- function(households, school_commute, work_commute) {
  .check_cols(households, "hh_id")
  .check_cols(school_commute, c("hh_id", "cost_both_rs"))
  .check_cols(work_commute, c("hh_id", "cost_both_rs"))
  hh <- households
  hh$comm_cost_rs <- 0
  if (nrow(school_commute)) {
    sc_hh <- rowsum(school_commute$cost_both_rs, school_commute$hh_id)
    i1 <- match(rownames(sc_hh), hh$hh_id)
    ok1 <- !is.na(i1)
    hh$comm_cost_rs[i1[ok1]] <- hh$comm_cost_rs[i1[ok1]] + as.numeric(sc_hh)[ok1]
  }
  if (nrow(work_commute)) {
    wc_hh <- rowsum(work_commute$cost_both_rs, work_commute$hh_id)
    i2 <- match(rownames(wc_hh), hh$hh_id)
    ok2 <- !is.na(i2)
    hh$comm_cost_rs[i2[ok2]] <- hh$comm_cost_rs[i2[ok2]] + as.numeric(wc_hh)[ok2]
  }
  hh
}

#' Complex survey design and tidy summaries for NHTS
#'
#' `nhts_design()` builds the two-stage stratified cluster `survey::svydesign`
#' matching NSO's NSS 80th round sampling architecture (FSU clusters nested
#' within `sector x state_code x stratum x sub_stratum` strata).
#' `tidy_svymean()` formats a `survey::svymean(..., deff = TRUE)` object into
#' a table. `tidy_svyglm_term()` extracts the log-odds,
#' standard error, odds ratio, 95% confidence interval and t-statistic for one
#' coefficient of a `survey::svyglm()` model.
#'
#' @param data NHTS data frame with `fsu`, `sector`, `state_code`, `stratum`,
#'   `sub_stratum` and `weight`.
#' @param weight Name of the survey weight column.
#' @param x Object returned by `survey::svymean(..., deff = TRUE)`.
#' @param labels Optional character vector of indicator labels.
#' @param scale Numeric multiplier(s) applied to estimates and standard errors
#'   (for example `100` to show proportions as percentages).
#' @param model Model returned by `survey::svyglm()`.
#' @param term Character vector of model coefficient name(s) to extract.
#' @param label Display label(s) for the model stage or term.
#' @return A `survey.design2` object (`nhts_design()`) or a data frame
#'   (`tidy_svymean()`, `tidy_svyglm_term()`).
#' @export
#' @examples
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   old <- options(survey.lonely.psu = "adjust")
#'   on.exit(options(old))
#'   hh <- nhts_read("households", nhts_example())
#'   des <- nhts_design(hh)
#'   tidy_svymean(survey::svymean(~monthly_consumption_rs, des, deff = TRUE),
#'                labels = "Mean monthly consumption (Rs)")
#' }
nhts_design <- function(data, weight = "weight") {
  if (!requireNamespace("survey", quietly = TRUE)) {
    stop("Package `survey` is required for nhts_design().", call. = FALSE)
  }
  .check_cols(data, c("fsu", "sector", "state_code", "stratum", "sub_stratum", weight))
  data$.strat_id <- paste(data$sector, data$state_code, data$stratum, data$sub_stratum, sep = "_")
  w_form <- stats::as.formula(paste("~", weight))
  survey::svydesign(ids = ~fsu, strata = ~.strat_id, weights = w_form, data = data, nest = TRUE)
}

#' @rdname nhts_design
#' @export
tidy_svymean <- function(x, labels = NULL, scale = 1) {
  if (!requireNamespace("survey", quietly = TRUE)) {
    stop("Package `survey` is required for tidy_svymean().", call. = FALSE)
  }
  est <- as.numeric(stats::coef(x)) * scale
  se  <- as.numeric(survey::SE(x)) * scale
  df  <- as.numeric(survey::deff(x))
  if (is.null(labels)) labels <- names(stats::coef(x))
  data.frame(
    indicator = labels,
    estimate = round(est, 2),
    se = round(se, 3),
    ci_95 = sprintf("[%.2f, %.2f]", est - 1.96 * se, est + 1.96 * se),
    rse_pct = round(100 * se / est, 2),
    deff = round(df, 2),
    row.names = NULL
  )
}

#' @rdname nhts_design
#' @export
tidy_svyglm_term <- function(model, term, label = term) {
  cf <- summary(model)$coefficients
  b  <- cf[term, 1]
  se <- cf[term, 2]
  tv <- cf[term, 3]
  data.frame(
    stage = label,
    log_odds = round(b, 3),
    se = round(se, 3),
    odds_ratio = round(exp(b), 3),
    lo = round(exp(b - 1.96 * se), 3),
    hi = round(exp(b + 1.96 * se), 3),
    t_stat = round(tv, 1),
    row.names = NULL
  )
}

#' @rdname nhts_design
#' @details `tidy_svy_term()` reports coefficients on their own scale (for
#'   example percentage points in a linear probability model), with a 95%
#'   confidence interval and the p-value.
#' @export
tidy_svy_term <- function(model, term, label = term) {
  cf <- summary(model)$coefficients
  miss <- setdiff(term, rownames(cf))
  if (length(miss)) stop("Terms not in the model: ", paste(miss, collapse = ", "), call. = FALSE)
  b  <- cf[term, 1]
  se <- cf[term, 2]
  data.frame(term = label, estimate = round(b, 2), se = round(se, 2),
             lo = round(b - 1.96 * se, 2), hi = round(b + 1.96 * se, 2),
             p_value = signif(cf[term, 4], 3), row.names = NULL)
}

#' @rdname nhts_design
#' @param by Name of a factor that interacts with `term` in `model` (for
#'   example `married * zone`).
#' @details `tidy_svyglm_by()` gives the effect of `term` in each level of
#'   `by`: the main effect plus the interaction, with a standard error from the
#'   model's covariance matrix.
#' @export
tidy_svyglm_by <- function(model, term, by) {
  cf <- stats::coef(model)
  V  <- stats::vcov(model)
  lv <- model$xlevels[[by]]
  if (is.null(lv)) stop("`", by, "` is not a factor in the model.", call. = FALSE)
  out <- do.call(rbind, lapply(lv, function(l) {
    ia <- intersect(c(paste0(term, ":", by, l), paste0(by, l, ":", term)), names(cf))
    k <- c(term, ia)
    b <- sum(cf[k])
    se <- sqrt(sum(V[k, k]))
    data.frame(level = l, log_odds = round(b, 3), se = round(se, 3),
               odds_ratio = round(exp(b), 3), lo = round(exp(b - 1.96 * se), 3),
               hi = round(exp(b + 1.96 * se), 3))
  }))
  names(out)[1] <- by
  out
}

#' Nested geographic variance decomposition
#'
#' Decomposes the weighted total sum of squares of a numeric variable across
#' the four nested geographic levels of NHTS: state, district within state,
#' village or urban block (FSU) within district, and within-FSU residual.
#'
#' @param data NHTS data frame containing `state_code`, `district`, `fsu`,
#'   `value` and `weight`.
#' @param value Name of the numeric outcome column.
#' @param weight Name of the weight column.
#' @return A named numeric vector of four percentage shares summing to `100`.
#' @export
#' @examples
#' wc <- commuters("worker", nhts_example())
#' round(variance_decomposition(wc, "minutes"), 1)
variance_decomposition <- function(data, value, weight = "weight") {
  .check_cols(data, c("state_code", "district", "fsu", value, weight))
  ok <- !is.na(data[[value]]) & !is.na(data[[weight]])
  df <- data[ok, , drop = FALSE]
  y <- df[[value]]
  w <- df[[weight]]
  mu <- sum(w * y) / sum(w)
  tss <- sum(w * (y - mu)^2)
  ss_lvl <- function(grp) {
    num <- rowsum(w * y, grp, reorder = FALSE)
    den <- rowsum(w, grp, reorder = FALSE)
    sum(den * (num / den - mu)^2)
  }
  ss_st  <- ss_lvl(df$state_code)
  ss_dt  <- ss_lvl(paste(df$state_code, df$district))
  ss_fsu <- ss_lvl(df$fsu)
  c(
    State = 100 * ss_st / tss,
    `District (within state)` = 100 * (ss_dt - ss_st) / tss,
    `Village / urban block (FSU)` = 100 * (ss_fsu - ss_dt) / tss,
    `Within FSU (household / person)` = 100 * (tss - ss_fsu) / tss
  )
}

#' Life-course daily trip curves and hourly departure profiles
#'
#' `daily_trip_curve()` computes weighted participation percentages by single
#' year of age, sector and gender for one or more logical trip indicators on
#' `persons`. `hourly_departures()` aggregates weighted trip departures (in
#' millions) by integer clock hour for a travel stream. `vehicle_profile()`
#' summarises household vehicle-ownership percentages across a grouping column.
#'
#' @param persons Data frame from `nhts_read("persons")` with logical trip
#'   columns.
#' @param cols Character vector of logical column names in `persons`.
#' @param labels Display labels matching `cols`.
#' @param max_age Maximum single year of age to include.
#' @param hours Integer vector of departure clock hours (`0` to `23`).
#' @param weight Numeric vector of survey weights.
#' @param stream Character label for the travel stream.
#' @param range Integer vector of length 2 giving the inclusive hour range.
#' @param households Data frame from `add_mpce_groups(nhts_read("households"))`.
#' @param by Column name in `households` to stratify by.
#' @return A data frame.
#' @export
#' @examples
#' path <- nhts_example()
#' hh <- add_mpce_groups(nhts_read("households", path))
#' vehicle_profile(hh, "sector")
daily_trip_curve <- function(persons, cols, labels = cols, max_age = 80L) {
  .check_cols(persons, c("sector", "gender", "age", "weight", cols))
  d <- persons[persons$age >= 6 & persons$age <= max_age &
               persons$gender %in% c("male", "female"), , drop = FALSE]
  key <- paste(d$sector, d$gender, d$age, sep = "|")
  den <- rowsum(d$weight, key, reorder = FALSE)
  parts <- do.call(rbind, strsplit(rownames(den), "\\|"))
  out <- do.call(rbind, lapply(seq_along(cols), function(i) {
    num <- rowsum(as.numeric(d[[cols[i]]]) * d$weight, key, reorder = FALSE)
    data.frame(
      sector = parts[, 1],
      gender = parts[, 2],
      age = as.integer(parts[, 3]),
      pct = 100 * as.numeric(num) / as.numeric(den),
      stream = labels[i],
      stringsAsFactors = FALSE
    )
  }))
  out$stream <- factor(out$stream, levels = labels)
  out
}

#' @rdname daily_trip_curve
#' @export
hourly_departures <- function(hours, weight, stream, range = c(5L, 22L)) {
  ok <- !is.na(hours) & !is.na(weight) & hours >= range[1] & hours <= range[2]
  agg <- rowsum(weight[ok] / 1e6, hours[ok])
  data.frame(
    hour = as.integer(rownames(agg)),
    trips_m = as.numeric(agg),
    stream = stream,
    stringsAsFactors = FALSE
  )
}

#' @rdname daily_trip_curve
#' @export
vehicle_profile <- function(households, by) {
  .check_cols(households, c(by, "weight", "no_vehicle", "has_bicycle",
                            "has_two_wheeler", "has_car", "has_motor_veh"))
  sp <- split(households, households[[by]], drop = TRUE)
  out <- do.call(rbind, lapply(names(sp), function(k) {
    d <- sp[[k]]
    data.frame(
      group = k,
      no_vehicle_pct = round(weighted_share(d$no_vehicle, d$weight), 1),
      bicycle_pct = round(weighted_share(d$has_bicycle == "yes", d$weight), 1),
      two_wheeler_pct = round(weighted_share(d$has_two_wheeler == "yes", d$weight), 1),
      car_pct = round(weighted_share(d$has_car == "yes", d$weight), 1),
      motor_veh_pct = round(weighted_share(d$has_motor_veh, d$weight), 1),
      n = nrow(d),
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  out
}

#' Major Indian urban districts and metropolitan city profiles
#'
#' `nhts_cities()` returns the district-to-city mapping for 20 major Indian
#' cities (Urban sector) plus 6 metropolitan satellite ring districts (Thane,
#' Gurugram, Noida, Ghaziabad, North 24 Parganas and Howrah). Delhi NCT
#' combines all 11 urban districts of state `07`, and Hyderabad Metro combines
#' Hyderabad (`36/22`), Rangareddy (`36/23`) and Medchal-Malkajgiri (`36/21`).
#' `add_city_label()` tags Urban-sector rows of any NHTS table with a `city`
#' column. `city_profiles()` calculates a multi-dimensional weighted profile
#' table across the tagged cities.
#'
#' @param include_satellites If `TRUE`, include the 6 metropolitan satellite
#'   ring districts in addition to the 20 core cities.
#' @param data NHTS data frame containing `sector`, `state_code` and `district`.
#' @param households Data frame from `add_household_commute_cost()`.
#' @param persons Data frame from `nhts_read("persons")`.
#' @param school_commute Data frame from `commuters("student")`.
#' @param work_commute Data frame from `commuters("worker")`.
#' @param other_trips Data frame from `nhts_read("other_trips")`.
#' @param overnight_trips Data frame from `nhts_read("overnight_trips")`.
#' @param cities Optional character vector of city names to profile. Defaults
#'   to all 26 cities (20 core + 6 satellites).
#' @return A data frame (`nhts_cities()`, `city_profiles()`) or `data` with an
#'   added `city` column (`add_city_label()`).
#' @export
#' @examples
#' head(nhts_cities())
#' hh <- add_city_label(nhts_read("households", nhts_example()))
#' table(hh$city, useNA = "ifany")
nhts_cities <- function(include_satellites = TRUE) {
  core <- data.frame(
    city = c(
      "Delhi NCT", "Mumbai Suburban", "Bengaluru",
      "Hyderabad Metro", "Hyderabad Metro", "Hyderabad Metro",
      "Chennai", "Kolkata", "Pune", "Ahmadabad", "Surat", "Jaipur",
      "Lucknow", "Nagpur", "Indore", "Kochi", "Ludhiana", "Chandigarh",
      "Patna", "Bhopal", "Coimbatore", "Guwahati"
    ),
    state_code = c(
      "07", "27", "29", "36", "36", "36",
      "33", "19", "27", "24", "24", "08",
      "09", "27", "23", "32", "03", "04",
      "10", "23", "33", "18"
    ),
    district = c(
      NA_character_, "22", "18", "22", "23", "21",
      "02", "16", "25", "07", "25", "12",
      "26", "09", "22", "08", "07", "01",
      "28", "27", "31", "23"
    ),
    role = "Core",
    stringsAsFactors = FALSE
  )
  sat <- data.frame(
    city = c("Thane", "Gurugram", "Noida (GB Nagar)", "Ghaziabad",
             "North 24 Parganas", "Howrah"),
    state_code = c("27", "06", "09", "09", "19", "19"),
    district = c("21", "18", "10", "09", "11", "15"),
    role = "Suburb",
    stringsAsFactors = FALSE
  )
  if (include_satellites) rbind(core, sat) else core
}

#' @rdname nhts_cities
#' @export
add_city_label <- function(data, include_satellites = TRUE) {
  .check_cols(data, c("sector", "state_code", "district"))
  ref <- nhts_cities(include_satellites = include_satellites)
  u <- data$sector == "Urban"
  out <- rep(NA_character_, nrow(data))
  # Whole-state urban match (Delhi NCT: all 11 districts of state 07)
  whole <- ref[is.na(ref$district), , drop = FALSE]
  for (i in seq_len(nrow(whole))) {
    out[u & data$state_code == whole$state_code[i]] <- whole$city[i]
  }
  dist_ref <- ref[!is.na(ref$district), , drop = FALSE]
  lu <- stats::setNames(dist_ref$city, paste(dist_ref$state_code, dist_ref$district))
  k <- paste(data$state_code, data$district)
  hit <- u & (k %in% names(lu))
  out[hit] <- unname(lu[k[hit]])
  data$city <- out
  data
}

#' @rdname nhts_cities
#' @export
city_profiles <- function(households, persons, school_commute, work_commute,
                          other_trips, overnight_trips, cities = NULL) {
  hh  <- if ("city" %in% names(households)) households else add_city_label(households)
  per <- if ("city" %in% names(persons)) persons else add_city_label(persons)
  sc  <- if ("city" %in% names(school_commute)) school_commute else add_city_label(school_commute)
  wc  <- if ("city" %in% names(work_commute)) work_commute else add_city_label(work_commute)
  ot  <- if ("city" %in% names(other_trips)) other_trips else add_city_label(other_trips)
  ov  <- if ("city" %in% names(overnight_trips)) overnight_trips else add_city_label(overnight_trips)
  if (!"comm_cost_rs" %in% names(hh)) {
    hh <- add_household_commute_cost(hh, sc, wc)
  }
  if (is.null(cities)) cities <- unique(nhts_cities(include_satellites = TRUE)$city)

  wc_k <- unique(paste(wc$hh_id, wc$person_no))
  per$has_wc <- paste(per$hh_id, per$person_no) %in% wc_k

  out <- do.call(rbind, lapply(cities, function(ct) {
    h <- hh[!is.na(hh$city) & hh$city == ct, ]
    p <- per[!is.na(per$city) & per$city == ct, ]
    w <- wc[!is.na(wc$city) & wc$city == ct, ]
    s <- sc[!is.na(sc$city) & sc$city == ct, ]
    o <- ot[!is.na(ot$city) & ot$city == ct & ot$minutes > 0 &
            ot$purpose != "return home from out of home activity", ]
    v <- ov[!is.na(ov$city) & ov$city == ct, ]

    w$band    <- as.character(departure_band(w$leave_time, "hour"))
    w$has_sec <- !is.na(w$mode_secondary) & w$mode_secondary != "no secondary mode"
    mg        <- as.character(w$mode_group)
    hp        <- h[h$comm_cost_rs > 0, ]
    p18       <- p[p$age >= 18 & !is.na(p$driving_licence), ]
    pf_w      <- p[p$gender == "female" & p$age >= 18 & p$age <= 59, ]
    sp_f      <- p[!is.na(p$season_pass) & p$gender == "female", ]
    ok_spd    <- o$distance_km / (o$minutes / 60)

    data.frame(
      city = ct,
      n_hh = nrow(h),
      n_wc = nrow(w),
      wc_min = round(weighted_mean(w$minutes, w$weight), 1),
      wc_gt45 = round(weighted_share(w$minutes > 45, w$weight), 1),
      sc_min = round(weighted_mean(s$minutes, s$weight), 1),
      wc_rs = round(weighted_mean(w$cost_both_rs, w$weight)),
      work_hrs = round(weighted_mean(w$work_hours, w$weight), 2),
      total_day_hrs = round(weighted_mean(w$work_hours + (w$minutes + w$return_minutes) / 60, w$weight), 2),
      engel_pay = if (nrow(hp)) {
        round(100 * sum(hp$comm_cost_rs * hp$weight) / sum(hp$monthly_consumption_rs * hp$weight), 1)
      } else NA_real_,
      p_rail = round(weighted_share(mg %in% c("metro/suburban rail/monorail/tram", "rail"), w$weight), 1),
      p_bus = round(weighted_share(mg == "bus", w$weight), 1),
      p_2w = round(weighted_share(mg == "two-wheeler", w$weight), 1),
      p_car = round(weighted_share(mg == "car", w$weight), 1),
      p_auto = round(weighted_share(mg == "auto-rickshaw", w$weight), 1),
      p_walk = round(weighted_share(mg == "walk", w$weight), 1),
      p_cyc = round(weighted_share(mg == "bicycle", w$weight), 1),
      p_active = round(weighted_share(mg %in% c("walk", "bicycle"), w$weight), 1),
      multi = round(weighted_share(w$has_sec, w$weight), 1),
      dep_le8 = round(weighted_share(w$band %in% c("before 04:00", "04:00-05:00", "05:00-06:00",
                                                   "06:00-07:00", "07:00-08:00"), w$weight), 1),
      dep_8_9 = round(weighted_share(w$band == "08:00-09:00", w$weight), 1),
      dep_9_10 = round(weighted_share(w$band == "09:00-10:00", w$weight), 1),
      hh_2w = round(weighted_share(h$has_two_wheeler == "yes", h$weight), 1),
      hh_car = round(weighted_share(h$has_car == "yes", h$weight), 1),
      hh_noveh = round(weighted_share(h$has_bicycle == "no" & h$has_two_wheeler == "no" &
                                      h$has_car == "no" & h$has_auto == "no", h$weight), 1),
      dl_m = round(weighted_share(p18$driving_licence[p18$gender == "male"] == "yes",
                                  p18$weight[p18$gender == "male"]), 1),
      dl_f = round(weighted_share(p18$driving_licence[p18$gender == "female"] == "yes",
                                  p18$weight[p18$gender == "female"]), 1),
      f_wc_rate = round(weighted_share(pf_w$has_wc, pf_w$weight), 1),
      f_pass = round(weighted_share(sp_f$season_pass == "yes", sp_f$weight), 1),
      ot_km = round(weighted_mean(o$distance_km, o$weight), 1),
      ot_spd = round(weighted_mean(ok_spd[ok_spd < 100], o$weight[ok_spd < 100]), 1),
      ov_hh = round(weighted_share(h$n_overnight_trips_28d > 0, h$weight), 1),
      ov_air = if (nrow(v) >= 50) round(weighted_share(v$mode == "Aircraft", v$weight), 1) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
  out$p_transit <- out$p_rail + out$p_bus
  rownames(out) <- NULL
  out
}

#' Group states into zones
#'
#' Puts each NSS state code into one of six zones, based on the zonal councils
#' of the Ministry of Home Affairs, with the North-East as its own zone. The
#' Andaman and Nicobar Islands (East) and Lakshadweep (South) are not members
#' of a zonal council and go to the nearest zone.
#'
#' @param state_code NSS state codes (character, factor or numeric).
#' @return A factor with levels `"North"`, `"Central"`, `"East"`,
#'   `"North-East"`, `"West"` and `"South"`. Unknown codes give `NA`.
#' @export
#' @examples
#' state_zone(c("09", "32", 27))
state_zone <- function(state_code) {
  zones <- list(North = c(1:4, 6:8, 37), Central = c(5, 9, 22, 23), East = c(10, 19:21, 35),
                `North-East` = 11:18, West = c(24, 25, 27, 30), South = c(28, 29, 31:34, 36))
  code <- suppressWarnings(as.integer(as.character(state_code)))
  lookup <- rep(names(zones), lengths(zones))
  factor(lookup[match(code, unlist(zones))], levels = names(zones))
}
