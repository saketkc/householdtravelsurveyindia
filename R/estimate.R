#' Weighted estimates from an NHTS table
#'
#' Computes survey-weighted estimates of one variable, optionally within
#' groups. For a categorical variable (factor, character or logical) it
#' returns the percentage distribution across its values. For a numeric
#' variable it returns the weighted mean. Both follow the NSO estimation
#' procedure: a ratio of two weighted totals.
#'
#' Rows with a missing value in `x`, `by` or the weight are dropped. If `by`
#' contains `"district"`, the estimate is also grouped by `state_code` and
#' `state`, because district codes are unique only within a state.
#'
#' @param data A data frame from [nhts_read()].
#' @param x Name of the variable to estimate.
#' @param by Optional character vector of grouping variables.
#' @param weight Name of the weight column.
#' @return A data frame with the `by` columns and either `x` and `pct`
#'   (categorical) or `mean` (numeric), plus `total`, the estimated
#'   population total (the number of units in each category, or the sum of
#'   the variable), and `n`, the number of sample rows behind the estimate.
#' @export
#' @examples
#' df <- data.frame(
#'   mode = c("bus", "walk", "bus", "car"),
#'   minutes = c(20, 10, 35, 15),
#'   sector = c("Rural", "Rural", "Urban", "Urban"),
#'   weight = c(10, 5, 8, 2)
#' )
#' nhts_estimate(df, "mode")
#' nhts_estimate(df, "minutes", by = "sector")
nhts_estimate <- function(data, x, by = NULL, weight = "weight") {
  by <- .expand_by(by)
  .check_cols(data, c(x, by, weight))
  keep <- stats::complete.cases(data[c(x, by, weight)])
  d <- data[keep, c(by, x, weight), drop = FALSE]
  if (!nrow(d)) stop("No rows left after dropping missing values.", call. = FALSE)

  if (is.numeric(d[[x]])) {
    out <- .group_sum(d, by, list(total = d[[x]] * d[[weight]], w = d[[weight]], n = 1L))
    out$mean <- out$total / out$w
    return(.finish(out[c(by, "mean", "total", "n")], by, "mean"))
  }

  out <- .group_sum(d, c(by, x), list(total = d[[weight]], n = 1L))
  all <- if (length(by)) stats::ave(out$total, .group_id(out[by]), FUN = sum) else sum(out$total)
  out$pct <- 100 * out$total / all
  .finish(out[c(by, x, "pct", "total", "n")], by, "pct")
}

#' Share of units with at least one record of each value
#'
#' For tables with several records per unit (several trips per person, or
#' a person counted under both the onward and the return mode), computes
#' the weighted percentage of units that have at least one record with each
#' value of `x`. A unit with records in two categories counts in both, so
#' the percentages can add up to more than 100. This is how the NHTS
#' factsheet reports modes and purposes.
#'
#' @inheritParams nhts_estimate
#' @param unit Character vector of columns that identify a unit, for example
#'   `c("hh_id", "person_no")` for persons or `"hh_id"` for households. The
#'   weight must be constant within a unit.
#' @return A data frame with the `by` columns, `x`, `pct` (percentage of
#'   units), `total` (estimated number of units) and `n` (sample units).
#' @export
#' @examples
#' trips <- data.frame(
#'   person = c(1, 1, 2, 3),
#'   mode = c("bus", "walk", "bus", "car"),
#'   weight = c(10, 10, 5, 5)
#' )
#' nhts_any_share(trips, "mode", unit = "person")
nhts_any_share <- function(data, x, unit, by = NULL, weight = "weight") {
  by <- .expand_by(by)
  .check_cols(data, c(x, unit, by, weight))
  d <- data[stats::complete.cases(data[c(unit, by, weight)]), c(unit, by, x, weight), drop = FALSE]
  units <- d[!duplicated(d[c(unit, by)]), , drop = FALSE]
  if (anyDuplicated(units[unit])) {
    stop("A unit falls in more than one `by` group; group by unit-level variables only.", call. = FALSE)
  }
  d <- d[!is.na(d[[x]]), , drop = FALSE]
  d <- d[!duplicated(d[c(unit, by, x)]), , drop = FALSE]
  if (!nrow(d)) stop("No rows left after dropping missing values.", call. = FALSE)

  out <- .group_sum(d, c(by, x), list(total = d[[weight]], n = 1L))
  den <- .group_sum(units, by, list(w = units[[weight]]))
  all <- if (length(by)) den$w[match(.key(out[by]), .key(den[by]))] else den$w
  out$pct <- 100 * out$total / all
  .finish(out[c(by, x, "pct", "total", "n")], by, "pct")
}

# district codes repeat across states
.expand_by <- function(by) {
  if (!"district" %in% by) {
    return(by)
  }
  unique(c(setdiff(by, c("state_code", "state", "district")), "state_code", "state", "district"))
}

.group_sum <- function(data, groups, values) {
  values <- lapply(values, function(v) if (length(v) == 1L) rep(v, nrow(data)) else v)
  if (!length(groups)) {
    return(as.data.frame(lapply(values, sum)))
  }
  key <- .group_id(data[groups])
  sums <- rowsum(as.data.frame(values), key, reorder = TRUE)
  first <- data[match(rownames(sums), key), groups, drop = FALSE]
  out <- cbind(first, sums)
  rownames(out) <- NULL
  out
}

# integer codes, so values containing the separator cannot merge groups
.group_id <- function(df) {
  do.call(paste, c(lapply(df, function(v) match(v, unique(v))), sep = "_"))
}

.key <- function(df) do.call(paste, c(lapply(df, as.character), sep = "\r"))

.finish <- function(out, by, value) {
  ord <- if (length(by)) do.call(order, c(unname(as.list(out[by])), list(-out[[value]]))) else order(-out[[value]])
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

.check_cols <- function(data, cols) {
  missing <- setdiff(cols, names(data))
  if (length(missing)) {
    hint <- .col_source[missing]
    hint <- ifelse(is.na(hint), missing, sprintf("%s (add it with %s)", missing, hint))
    stop("Column(s) not found: ", paste(hint, collapse = ", "), call. = FALSE)
  }
}

# the function that adds each derived column, for the error of .check_cols()
.mpce_src <- "add_mpce_groups() on households, then attach_household() for other tables"
.col_source <- c(
  mpce = .mpce_src, mpce_q = .mpce_src, mpce_d = .mpce_src,
  has_motor_veh = .mpce_src, no_vehicle = .mpce_src,
  comm_cost_rs = "add_household_commute_cost()",
  city = "add_city_label()",
  social_group = "attach_household()", monthly_consumption_rs = "attach_household()",
  hh_size = "attach_household()", has_two_wheeler = "attach_household()",
  has_car = "attach_household()", has_bicycle = "attach_household()",
  marital_status = "attach_person()", education = "attach_person()",
  driving_licence = "attach_person()", season_pass = "attach_person()",
  work_from_home = "attach_person()",
  has_any = "has_record()", has_work = "has_record()", has_other = "has_record()"
)
