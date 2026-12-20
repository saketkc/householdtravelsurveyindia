.tables <- c(
  "households", "persons", "school_commute", "work_commute",
  "work_trips", "other_trips", "overnight_trips"
)

# Fields whose codes are listed under another name in nhts_codes.csv.
.code_alias <- c(return_mode = "mode", return_mode_secondary = "mode_secondary")

# Fields kept only for record linkage or survey bookkeeping.
.drop_fields <- c("schedule", "survey_year", "round", "multiplier")

# Person fields copied onto the person-level travel tables.
.person_fields <- c("gender", "age", "age_group", "activity_status", "fixed_workplace")

.extdata <- function(file) {
  utils::read.csv(system.file("extdata", file, package = "householdtravelsurveyindia"),
    colClasses = "character"
  )
}

#' Read an NHTS table
#'
#' Reads one table of the National Household Travel Survey (NSS 80th round,
#' July 2025 - June 2026) from the unit-level data released by NSO, and
#' returns a data frame with readable column names, labelled codes and a
#' survey `weight` column.
#'
#' The unit-level data is not bundled with the package. Get
#' `Data_NHTS_2025_2026.zip` with [nhts_download()] or from the [MoSPI
#' microdata portal](https://microdata.gov.in/NADA/index.php/catalog/310),
#' and pass its path, or the folder it was unzipped into. Set the `NHTS_PATH`
#' environment variable to avoid passing `path` every time.
#'
#' @section Tables:
#' * `households`: one row per household (blocks 1, 2, 4 and 9 item 1):
#'   size, type, religion, social group, vehicles owned, last month's
#'   consumption expenditure and the number of overnight trips in the last
#'   28 travel days.
#' * `persons`: one row per household member (block 3), with the current
#'   weekly activity status (`activity_status`).
#' * `school_commute`: block 5.1, one row per member of age 6 or more who
#'   attends a basic course in person: usual time of leaving, minutes to
#'   reach, monthly cost and modes, to and from the institution.
#'   `travelled` tells if the member made the trip on at least one travel
#'   day of the reference period.
#' * `work_commute`: block 6.1, one row per member of age 15 or more with a
#'   fixed place of work: the same fields, plus `work_hours`. `travelled`
#'   tells if the member went to the fixed workplace on the travel day.
#' * `work_trips`: block 7, within-travel-day trips to a place of work that
#'   is not fixed, one row per member per trip.
#' * `other_trips`: blocks 8 and 8.1, within-travel-day trips for other
#'   purposes (not work, not the educational institution), one row per
#'   member per trip.
#' * `overnight_trips`: blocks 9 and 9.1, overnight trips of the household
#'   in the last 28 travel days, one row per trip.
#'
#' @section Columns:
#' Every table has the household key `hh_id`, `sector`, `state`,
#' `state_code`, `district` (two-digit code, unique only within a state),
#' `nss_region`, `stratum`, `sub_stratum`, `fsu` and `weight`. `weight` is
#' the final weight, `Multiplier / 100` (README_NHTS_202526, note 6). It is
#' an annual weight: do not divide it by the number of sub-rounds.
#'
#' Person-level travel tables also get `gender`, `age`, `age_group`,
#' `activity_status` and `fixed_workplace` of the member, from `persons`.
#' Times of leaving get a companion `*_hour` column, the clock hour (0-23).
#'
#' The tables stay in memory for the session. A second call for the same
#' `table` and `path` returns the stored table, and the file is read again
#' only when its size or modification time changes.
#'
#' @param table One of `"households"`, `"persons"`, `"school_commute"`,
#'   `"work_commute"`, `"work_trips"`, `"other_trips"` or
#'   `"overnight_trips"`.
#' @param path Path to `Data_NHTS_2025_2026.zip` or to the folder that holds
#'   the `NHTS80*.TXT` files. Defaults to the `NHTS_PATH` environment
#'   variable.
#' @return A data frame.
#' @export
#' @examples
#' path <- nhts_example()
#' work <- nhts_read("work_commute", path)
#' head(work[c("state", "sector", "minutes", "mode")])
nhts_read <- function(table = .tables, path = Sys.getenv("NHTS_PATH")) {
  .read_cached(match.arg(table), path)
}

# person = FALSE skips the read of persons; the columns can still be there from the cache
.read_cached <- function(table, path, person = TRUE) {
  if (!is.character(path) || length(path) != 1 || is.na(path) || !nzchar(path)) {
    stop("Pass `path` or set the NHTS_PATH environment variable to the location of Data_NHTS_2025_2026.zip.", call. = FALSE)
  }
  if (!file.exists(path)) stop("Not found: ", path, call. = FALSE)

  # session cache: one entry per file and table, read again when the file changes
  key <- paste(normalizePath(path), table)
  files <- if (dir.exists(path)) list.files(path, full.names = TRUE) else path
  stamp <- unname(unlist(file.info(files)[c("size", "mtime")]))
  hit <- .cache[[key]]
  if (is.null(hit) || !identical(hit$stamp, stamp)) {
    hit <- list(stamp = stamp, data = .read_labelled(table, path))
    hit$person <- table == "persons" || !"person_no" %in% names(hit$data)
    .cache[[key]] <- hit
  }
  if (person && !hit$person) {
    hit$data <- .add_person_fields(hit$data, table, path)
    hit$person <- TRUE
    .cache[[key]] <- hit
  }
  hit$data
}

# reads persons only if a grouping variable needs it
.read_for <- function(table, path, by) {
  .read_cached(table, path, person = any(by %in% .person_fields))
}

.cache <- new.env(parent = emptyenv())

.read_labelled <- function(table, path) {
  out <- .read_table(path, table)
  if (table == "households") out$hh_type <- .label_hh_type(out$hh_type, out$sector)
  if (table == "persons") out$age_group <- age_group(out$age)
  for (col in grep("leave_time$", names(out), value = TRUE)) {
    out[[sub("time$", "hour", col)]] <- .clock_hour(out[[col]])
  }
  rownames(out) <- NULL
  out
}

.add_person_fields <- function(out, table, path) {
  persons <- nhts_read("persons", path)
  idx <- match(paste(out$hh_id, out$person_no), paste(persons$hh_id, persons$person_no))
  if (anyNA(idx)) stop(sum(is.na(idx)), " records in ", table, " have no matching person.", call. = FALSE)
  for (col in .person_fields) out[[col]] <- persons[[col]][idx]
  hours <- grep("leave_hour$", names(out), value = TRUE)
  out[c(setdiff(names(out), hours), hours)]
}

#' Group ages into bands
#'
#' @param age Numeric vector of ages in years.
#' @return A factor with levels `0-5`, `6-14`, `15-29`, `30-44`, `45-59`,
#'   `60+`. The cut points follow the NHTS factsheet (6-14 and 15-29).
#' @export
#' @examples
#' age_group(c(5, 12, 22, 71))
age_group <- function(age) {
  cut(age, c(-Inf, 5, 14, 29, 44, 59, Inf),
    labels = c("0-5", "6-14", "15-29", "30-44", "45-59", "60+")
  )
}

# "hh:mm" to the clock hour, NA when blank or not a valid time.
.clock_hour <- function(x) {
  h <- suppressWarnings(as.integer(sub(":.*", "", x)))
  m <- suppressWarnings(as.integer(sub(".*:", "", x)))
  ok <- grepl("^\\d{1,2}:\\d{2}$", x) & h %in% 0:23 & m %in% 0:59
  ifelse(ok, h, NA_integer_)
}

.read_table <- function(path, table) {
  lay <- .extdata("nhts_layout.csv")
  lay <- lay[lay$table == table, ]
  lines <- .read_lines(path, lay$file[1])
  width <- max(as.integer(lay$end))
  bad <- nchar(lines) != width
  if (any(bad)) {
    stop(sprintf("%d records in %s are not %d characters long.", sum(bad), lay$file[1], width), call. = FALSE)
  }

  cols <- lapply(seq_len(nrow(lay)), function(i) {
    v <- trimws(substring(lines, as.integer(lay$start[i]), as.integer(lay$end[i])))
    v[v == ""] <- NA
    if (lay$type[i] == "num") as.numeric(v) else v
  })
  names(cols) <- lay$name
  out <- list2DF(cols)

  out$hh_id <- paste0(out$fsu, out$hh_no)
  out$weight <- out$multiplier / 100
  out$state_code <- substr(out$nss_region, 1, 2) # README note 7
  out$state <- out$state_code
  out <- .label_codes(out)
  out[setdiff(names(out), .drop_fields)]
}

# name and size in bytes of each file in the folder or zip
.data_files <- function(path) {
  if (!dir.exists(path)) {
    return(utils::unzip(path, list = TRUE)[c("Name", "Length")])
  }
  files <- list.files(path, full.names = TRUE, recursive = TRUE)
  data.frame(Name = files, Length = file.size(files))
}

.read_lines <- function(path, file) {
  files <- .data_files(path)$Name
  hit <- files[tolower(basename(files)) == tolower(file)]
  if (length(hit) != 1) stop(file, " not found in ", path, call. = FALSE)
  con <- if (dir.exists(path)) file(hit) else unz(path, hit)
  on.exit(close(con))
  sub("\r$", "", readLines(con))
}

# the variable whose code list labels col
.code_var <- function(col) if (col %in% names(.code_alias)) .code_alias[[col]] else col

.label_codes <- function(df) {
  codes <- .extdata("nhts_codes.csv")
  for (col in names(df)) {
    lab <- codes[codes$var == .code_var(col), ]
    if (!nrow(lab)) next
    labelled <- lab$label[match(as.integer(df[[col]]), as.integer(lab$code))]
    unknown <- unique(df[[col]][!is.na(df[[col]]) & is.na(labelled)])
    if (length(unknown)) {
      warning(sprintf(
        "`%s` has codes not in the NSO code list, set to NA: %s",
        col, paste(utils::head(sort(unknown), 10), collapse = ", ")
      ), call. = FALSE)
    }
    df[[col]] <- factor(labelled, levels = lab$label)
  }
  df
}

.label_hh_type <- function(code, sector) {
  codes <- .extdata("nhts_codes.csv")
  rural <- codes[codes$var == "hh_type_rural", ]
  urban <- codes[codes$var == "hh_type_urban", ]
  code <- as.integer(code)
  out <- ifelse(sector == "Rural",
    rural$label[match(code, as.integer(rural$code))],
    urban$label[match(code, as.integer(urban$code))]
  )
  factor(out, levels = unique(c(rural$label, urban$label)))
}
