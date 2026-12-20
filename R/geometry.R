BHARATVIZ_GEO <- "https://geo.bharatviz.org/geojsons/districts"

#' Attach map boundaries to estimates
#'
#' Joins state or district estimates to boundary polygons from
#' [bharatviz](https://bharatviz.org) (LGD boundaries served from
#' `geo.bharatviz.org`) and returns an `sf` object ready for
#' `ggplot2::geom_sf()`. Boundaries are downloaded once per session into a
#' temporary folder, or into `cache_dir` if you give one.
#'
#' For `level = "state"`, `data` needs a `state` column with the state
#' names from [nhts_read()]. For `level = "district"`, it needs `state_code`
#' and `district` (the NSS codes, as returned when you estimate with
#' `by = "district"`). District names come from [nhts_districts()]. Three
#' districts created in 2023 (Pandhurna, Mauganj and Maihar in Madhya
#' Pradesh) have no boundary on bharatviz and are not mapped; unmatched
#' areas are listed in a message.
#'
#' @param data A data frame of estimates, for example from
#'   [nhts_estimate()] or [commute_time()].
#' @param level `"state"` or `"district"`.
#' @param cache_dir Folder to keep the downloaded boundaries in. Defaults
#'   to a temporary folder, so nothing is written to your home folder.
#' @return An `sf` object with one row per boundary and estimate, or `NULL`
#'   with a message if the boundaries cannot be downloaded. Boundaries with
#'   no estimate are kept, with `NA` values, so the map has no holes.
#' @export
#' @examples
#' \donttest{
#' est <- commute_time("worker", by = "state", path = nhts_example())
#' map <- attach_geometry(est)
#' }
attach_geometry <- function(data, level = c("state", "district"), cache_dir = tempdir()) {
  level <- match.arg(level)
  geo <- .bharatviz_boundaries(level, cache_dir)
  if (is.null(geo)) {
    return(NULL)
  }

  if (level == "state") {
    .check_cols(data, "state")
    data$state_name <- .bharatviz_state_name(as.character(data$state))
    .report_unmatched(unique(as.character(data$state)[!data$state_name %in% geo$state_name]), "state")
    geo$state_code <- NULL # LGD codes; NSS codes come with `data`
    return(merge(geo, data, by = "state_name", all.x = TRUE))
  }

  .check_cols(data, c("state_code", "district"))
  data$state_code <- sprintf("%02d", as.integer(as.character(data$state_code)))
  data$district <- sprintf("%02d", as.integer(as.character(data$district)))
  lookup <- nhts_districts()
  idx <- match(paste(data$state_code, data$district), paste(lookup$state_code, lookup$district))
  nm <- .state_names()[data$state_code]
  data$.key <- paste(.bharatviz_state_name(nm), .norm_name(lookup$lgd_name[idx]))
  geo$.key <- paste(geo$state_name, .norm_name(geo$district_name))
  miss <- is.na(lookup$lgd_name[idx]) | !data$.key %in% geo$.key
  label <- paste0(nm, ": ", ifelse(is.na(idx), paste("district", data$district), lookup$district_name[idx]))
  .report_unmatched(unique(label[miss]), "district")
  data$district_name <- NULL # the boundary file has its own
  out <- merge(geo, data[!miss, , drop = FALSE], by = ".key", all.x = TRUE)
  out$.key <- NULL
  out
}

#' NSS district codes and names
#'
#' Lists the NSS 80th round districts, with codes and names from Appendix I
#' (List of NSS regions) of the NHTS instructions manual. District codes are
#' unique only within a state.
#'
#' `lgd_name` is the name of the same district in the LGD boundaries used by
#' [attach_geometry()]: the NSS name or a checked respelling (for example
#' Dharashiv is Osmanabad in LGD). It is `NA` for the three districts with no
#' boundary.
#'
#' @return A data frame with `state_code`, `district`, `district_name` and
#'   `lgd_name`.
#' @export
#' @examples
#' head(nhts_districts())
nhts_districts <- function() {
  out <- .extdata("nhts_districts.csv")
  out[out == ""] <- NA
  out
}

#' Add district names to estimates
#'
#' @param data A data frame with `state_code` and `district` columns.
#' @return `data` with a `district_name` column after `district`.
#' @export
#' @examples
#' add_district_names(data.frame(state_code = "27", district = "23"))
add_district_names <- function(data) {
  .check_cols(data, c("state_code", "district"))
  lookup <- nhts_districts()
  key <- paste(
    sprintf("%02d", as.integer(as.character(data$state_code))),
    sprintf("%02d", as.integer(as.character(data$district)))
  )
  data$district_name <- lookup$district_name[match(key, paste(lookup$state_code, lookup$district))]
  pos <- match("district", names(data))
  data[c(names(data)[seq_len(pos)], "district_name", setdiff(names(data)[-seq_len(pos)], "district_name"))]
}

.state_names <- function() {
  codes <- .extdata("nhts_codes.csv")
  codes <- codes[codes$var == "state", ]
  stats::setNames(codes$label, sprintf("%02d", as.integer(codes$code)))
}

# NSS state labels that differ from the bharatviz LGD state names.
.bharatviz_state_name <- function(x) {
  map <- c(
    "D & N. Haveli & Daman & Diu" = "DNHDD", "Andaman & N. Island" = "A & N Islands",
    "Puduchery" = "Puducherry", "Tamilnadu" = "Tamil Nadu"
  )
  ifelse(x %in% names(map), map[x], x)
}

.norm_name <- function(x) gsub("[^a-z]", "", gsub("&", "and", tolower(x)))

.report_unmatched <- function(x, what) {
  x <- x[!is.na(x)]
  if (length(x)) {
    message(sprintf(
      "%d %s(s) without a matching boundary: %s%s", length(x), what,
      paste(utils::head(sort(x), 20), collapse = "; "),
      if (length(x) > 20) " ..." else ""
    ))
  }
}

.bharatviz_boundaries <- function(level, cache_dir) {
  file <- sprintf("India_LGD_%ss.geojson", level)
  path <- file.path(cache_dir, file)
  if (!file.exists(path)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    # download to a temporary name, so an interrupted download never looks complete
    tmp <- tempfile(fileext = ".geojson", tmpdir = cache_dir)
    ok <- tryCatch(
      {
        utils::download.file(file.path(BHARATVIZ_GEO, file), tmp, mode = "wb", quiet = TRUE)
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
    if (!ok || !file.rename(tmp, path)) {
      unlink(tmp)
      message("Could not download ", file, " from geo.bharatviz.org.")
      return(NULL)
    }
  }
  # parse each boundary file once per session (the district file is large)
  if (is.null(.cache[[path]])) .cache[[path]] <- sf::st_read(path, quiet = TRUE)
  .cache[[path]]
}
