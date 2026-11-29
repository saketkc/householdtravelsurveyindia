#' Married couples and their commutes
#'
#' `nhts_couples()` finds the households that have exactly one currently
#' married man and one currently married woman aged `min_age` or more, and
#' treats these two persons as a couple. The data has no relation-to-head
#' field, so this is a proxy. Households with more married persons (for
#' example, joint families) are left out.
#'
#' `couple_commutes()` keeps the couples in which both persons commute to a
#' fixed workplace (block 6.1) and puts the husband's (`_h`) and the wife's
#' (`_w`) commute on one row. The differences (`d_min`, `d_rs`, `d_hrs`) are
#' wife minus husband, so a mean of a difference is a within-household
#' (household fixed-effects) gap. `joint` is `TRUE` when both use the same
#' mode, leave at the same time and take the same number of minutes (`FALSE`
#' when a value is missing): these couples most likely travel together. `two_wheeler_user` tells who uses a
#' two-wheeler as the primary mode.
#'
#' @param persons The `persons` table from [nhts_read()].
#' @param min_age Minimum age of both persons.
#' @param couples Output of `nhts_couples()`.
#' @param work_commute Output of `commuters("worker")`.
#' @return `nhts_couples()`: one row per couple, with `hh_id`, `person_no_h`,
#'   `person_no_w`, `age_h`, `age_w`, `education_h`, `education_w` and the
#'   design columns (`sector`, `state_code`, `state`, `district`, `stratum`,
#'   `sub_stratum`, `fsu`, `weight`). `couple_commutes()`: one row per couple
#'   in which both commute, with `minutes`, `cost_both_rs`, `work_hours`,
#'   `mode_group` and `leave_time` for each spouse, plus `d_min`, `d_rs`,
#'   `d_hrs`, `joint` and `two_wheeler_user`.
#' @export
#' @examples
#' p <- nhts_example()
#' cp <- nhts_couples(nhts_read("persons", p))
#' head(cp)
#' cc <- couple_commutes(cp, commuters("worker", p))
#' nrow(cc)
nhts_couples <- function(persons, min_age = 18) {
  .check_cols(persons, c("hh_id", "person_no", "gender", "age", "marital_status", "education",
                         "sector", "state_code", "state", "district", "stratum", "sub_stratum",
                         "fsu", "weight"))
  m <- persons[persons$marital_status %in% "Currently Married" & persons$age >= min_age, ]
  n_all <- table(m$hh_id)
  n_man <- table(m$hh_id[m$gender == "male"])
  n_wom <- table(m$hh_id[m$gender == "female"])
  ok <- names(n_all)[n_all == 2]
  ok <- ok[ok %in% names(n_man)[n_man == 1] & ok %in% names(n_wom)[n_wom == 1]]
  h <- m[m$hh_id %in% ok & m$gender == "male", ]
  mw <- m[m$gender == "female", ]
  w <- mw[match(h$hh_id, mw$hh_id), ]
  design <- c("sector", "state_code", "state", "district", "stratum", "sub_stratum", "fsu", "weight")
  out <- data.frame(hh_id = h$hh_id, person_no_h = h$person_no, person_no_w = w$person_no,
                    age_h = h$age, age_w = w$age,
                    education_h = h$education, education_w = w$education)
  out <- cbind(out, h[design])
  rownames(out) <- NULL
  out
}

#' @rdname nhts_couples
#' @export
couple_commutes <- function(couples, work_commute) {
  .check_cols(couples, c("hh_id", "person_no_h", "person_no_w"))
  .check_cols(work_commute, c("hh_id", "person_no", "minutes", "cost_both_rs", "work_hours",
                              "mode_group", "leave_time"))
  key <- paste(work_commute$hh_id, work_commute$person_no)
  ih <- match(paste(couples$hh_id, couples$person_no_h), key)
  iw <- match(paste(couples$hh_id, couples$person_no_w), key)
  both <- !is.na(ih) & !is.na(iw)
  out <- couples[both, ]
  h <- work_commute[ih[both], ]
  w <- work_commute[iw[both], ]
  for (v in c("minutes", "cost_both_rs", "work_hours", "leave_time")) {
    out[[paste0(v, "_h")]] <- h[[v]]
    out[[paste0(v, "_w")]] <- w[[v]]
  }
  out$mode_group_h <- as.character(h$mode_group)
  out$mode_group_w <- as.character(w$mode_group)
  out$d_min <- out$minutes_w - out$minutes_h
  out$d_rs  <- out$cost_both_rs_w - out$cost_both_rs_h
  out$d_hrs <- out$work_hours_w - out$work_hours_h
  out$joint <- (out$mode_group_h == out$mode_group_w & out$leave_time_h == out$leave_time_w &
    out$minutes_h == out$minutes_w) %in% TRUE
  tw_h <- out$mode_group_h == "two-wheeler"
  tw_w <- out$mode_group_w == "two-wheeler"
  out$two_wheeler_user <- ifelse(tw_h & tw_w, "Both", ifelse(tw_h, "Husband only",
                          ifelse(tw_w, "Wife only", "Neither")))
  rownames(out) <- NULL
  out
}
